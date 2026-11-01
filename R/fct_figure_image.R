#' The image part of the figure
#'
#' Cuts the crop area out of the uploaded image, shrinks it to at most
#' `width_px` pixels across (it is never enlarged), and applies invert and
#' grayscale. This is done once and the result is stored: the screen
#' (step 4) makes it when the crop or the screen size changes, the export
#' (step 6) when it writes a file, and [make_figure()] only places it.
#' Opacity is not applied here: on screen the browser applies it, and
#' [make_figure()] applies it to the pixels.
#'
#' @param dataset A dataset from [build_dataset()].
#' @param settings Settings from [figure_settings()]; the crop and the
#'   invert and grayscale settings are used.
#' @param width_px Width of the result, in pixels, at most.
#' @param smooth How to shrink: `FALSE` keeps every n-th pixel (fast, for
#'   the screen); `TRUE` averages the pixels each new pixel covers (for
#'   exported files: fine detail is kept as a softer color, without the
#'   speckles and jagged edges that skipping pixels gives).
#'
#' @return A list: `image` (nativeRaster), `area` (the crop area it shows,
#'   in image pixels, from `crop_area()`), `invert`, `grayscale`, and
#'   `interpolate` (`FALSE`: pixels are drawn as sharp squares).
#' @noRd
figure_image <- function(dataset, settings = figure_settings(), width_px = Inf, smooth = FALSE) {
  settings <- check_figure_settings(settings)
  area <- crop_area(dataset, settings$view$crop)
  image <- if (smooth) shrink_image(dataset$image$image, area, width_px) else cut_image(dataset$image$image, area, width_px)
  list(
    image = adjust_image(image, settings$style$invert, settings$style$grayscale),
    area = area,
    invert = settings$style$invert,
    grayscale = settings$style$grayscale,
    interpolate = FALSE
  )
}

#' The area the figure shows
#'
#' The whole image, or the crop widened to whole pixels and kept inside
#' the image.
#'
#' @param dataset A dataset from [build_dataset()].
#' @param crop `NULL`, or `list(x_min, x_max, y_min, y_max)` in image
#'   pixels (y counted from the bottom).
#' @return `list(x_min, x_max, y_min, y_max)`, whole numbers.
#' @noRd
crop_area <- function(dataset, crop) {
  width <- dataset$image$width
  height <- dataset$image$height
  if (is.null(crop)) return(lapply(list(x_min = 0, x_max = width, y_min = 0, y_max = height), as.numeric))
  area <- list(
    x_min = max(0, floor(crop$x_min)), x_max = min(width, ceiling(crop$x_max)),
    y_min = max(0, floor(crop$y_min)), y_max = min(height, ceiling(crop$y_max))
  )
  if (area$x_min >= area$x_max || area$y_min >= area$y_max) stop_problem(text_crop_outside())
  lapply(area, as.numeric)
}

#' Cut an area out of an image and shrink it
#'
#' One step, so a large image is never copied whole: only the pixels that
#' are kept are read. Each kept pixel is the one under the centre of its
#' new, larger pixel.
#'
#' @param image A nativeRaster (rows from the top).
#' @param area From `crop_area()`.
#' @param width_px Width of the result, at most.
#' @return A nativeRaster.
#' @noRd
cut_image <- function(image, area, width_px = Inf) {
  height <- dim(image)[1]
  width <- dim(image)[2]
  crop_width <- area$x_max - area$x_min
  crop_height <- area$y_max - area$y_min
  out_width <- min(crop_width, max(1, round(width_px)))
  if (out_width == width && crop_height == height) return(image)
  out_height <- if (out_width == crop_width) crop_height else max(1, round(out_width * crop_height / crop_width))

  # the pixel under each new pixel's centre (the second one if the centre
  # is on the border between two)
  cols <- area$x_min + floor((seq_len(out_width) - 0.5) * crop_width / out_width) + 1
  # rows are counted from the top of the image, y from the bottom
  rows <- height - area$y_max + floor((seq_len(out_height) - 0.5) * crop_height / out_height) + 1
  # nativeRaster pixels are stored row by row
  index <- rep((rows - 1) * width, each = out_width) + rep(cols, times = out_height)
  structure(image[index], dim = c(out_height, out_width), class = "nativeRaster", channels = attr(image, "channels"))
}

#' Cut an area out of an image and shrink it, averaging pixels
#'
#' Like `cut_image()`, but each new pixel gets the average color of the
#' pixels it covers (weighted by their alpha, so see-through pixels do not
#' darken it). For speed, the average is taken over up to 4 x 4 pixels
#' spread evenly over the new pixel (all of them when it covers fewer).
#' The image is worked through in stripes, so memory use stays small.
#'
#' @inheritParams cut_image
#' @return A nativeRaster of the same size as `cut_image()` gives.
#' @noRd
shrink_image <- function(image, area, width_px = Inf) {
  height <- dim(image)[1]
  width <- dim(image)[2]
  crop_width <- area$x_max - area$x_min
  crop_height <- area$y_max - area$y_min
  out_width <- min(crop_width, max(1, round(width_px)))
  if (out_width == crop_width) return(cut_image(image, area))
  out_height <- max(1, round(out_width * crop_height / crop_width))

  # k spots per new pixel and direction, at the middle of k equal parts
  k <- min(ceiling(crop_width / out_width), 4)
  spots <- function(n_out, n_in) {
    floor((rep(seq_len(n_out) - 1, each = k) + (rep(seq_len(k), n_out) - 0.5) / k) * n_in / n_out)
  }
  cols <- area$x_min + spots(out_width, crop_width) + 1
  # rows are counted from the top of the image, y from the bottom
  rows <- height - area$y_max + spots(out_height, crop_height) + 1

  # the sum of each new pixel's k x k values, row by row
  block_sums <- function(v) {
    across <- matrix(colSums(matrix(v, nrow = k)), nrow = out_width * k)
    total <- 0
    for (s in seq_len(k)) total <- total + across[(s - 1) * out_width + seq_len(out_width), , drop = FALSE]
    as.vector(total)
  }
  out <- integer(out_width * out_height)
  stripe <- max(1, floor(4e6 / (out_width * k * k))) # new rows at a time
  for (first in seq(1, out_height, by = stripe)) {
    new_rows <- first:min(out_height, first + stripe - 1)
    spot_rows <- rows[rep((new_rows - 1) * k, each = k) + rep(seq_len(k), length(new_rows))]
    index <- rep((spot_rows - 1) * width, each = out_width * k) + rep(cols, times = length(spot_rows))
    pixels <- pixel_parts(image[index])
    alpha <- block_sums(pixels$alpha)
    weight <- pmax(alpha, 1)
    channel <- function(shift) {
      sums <- block_sums(bitwAnd(bitwShiftR(pixels$color, shift), 255L) * pixels$alpha)
      as.integer(round(sums / weight))
    }
    color <- channel(0L) + bitwShiftL(channel(8L), 8L) + bitwShiftL(channel(16L), 16L)
    packed <- pack_pixels(integer(length(alpha)), as.integer(round(alpha / k^2)), color)
    out[(first - 1) * out_width + seq_along(packed)] <- packed
  }
  structure(out, dim = c(out_height, out_width), class = "nativeRaster", channels = attr(image, "channels"))
}

# A nativeRaster pixel is one integer: alpha, blue, green and red, one byte
# each (red in the lowest byte). The functions below change these bytes.

#' Invert and grayscale
#'
#' Invert turns each color into its opposite (like a photo negative).
#' Grayscale takes the plain average of red, green and blue, as ImageJ
#' does by default, so every fluorescence channel counts the same (a blue
#' nuclear stain stays visible). Transparency is kept.
#'
#' @param image A nativeRaster.
#' @param invert,grayscale `TRUE` or `FALSE`.
#' @return A nativeRaster.
#' @noRd
adjust_image <- function(image, invert, grayscale) {
  if (!invert && !grayscale) return(image)
  pixels <- pixel_parts(image)
  color <- pixels$color
  if (invert) color <- bitwXor(color, 16777215L) # flip red, green and blue
  if (grayscale) {
    red <- bitwAnd(color, 255L)
    green <- bitwAnd(bitwShiftR(color, 8L), 255L)
    blue <- bitwAnd(bitwShiftR(color, 16L), 255L)
    gray <- (red + green + blue + 1L) %/% 3L # rounded to the nearest whole number
    color <- gray * 65793L # the same value in red, green and blue
  }
  pack_pixels(image, pixels$alpha, color)
}

#' Make the image see-through
#'
#' @param image A nativeRaster.
#' @param opacity 0 (invisible) to 1 (as it is).
#' @return A nativeRaster with each pixel's alpha multiplied by `opacity`.
#' @noRd
set_image_opacity <- function(image, opacity) {
  if (opacity >= 1) return(image)
  pixels <- pixel_parts(image)
  pack_pixels(image, as.integer(round(pixels$alpha * opacity)), pixels$color)
}

#' Split pixels into alpha and color
#'
#' R's integers have a sign, so a pixel with alpha from 128 is a negative
#' number, and the pixel "black with alpha 128" has the same bits as R's
#' `NA`. R's bit functions give `NA` for it, so it is handled on its own.
#'
#' @param image A nativeRaster.
#' @return A list: `alpha` (0 to 255) and `color` (blue, green and red, the
#'   lower three bytes), integers.
#' @noRd
pixel_parts <- function(image) {
  x <- as.integer(image)
  black_128 <- is.na(x)
  x[black_128] <- 0L
  alpha <- bitwShiftR(x, 24L)
  alpha[black_128] <- 128L
  list(alpha = alpha, color = bitwAnd(x, 16777215L))
}

#' Put alpha and color back together into pixels
#'
#' @param image The nativeRaster the pixels came from (for its size).
#' @param alpha,color As from `pixel_parts()`.
#' @return A nativeRaster.
#' @noRd
pack_pixels <- function(image, alpha, color) {
  x <- bitwOr(bitwShiftL(bitwAnd(alpha, 127L), 24L), color) # the top bit is added below
  top_bit <- alpha >= 128L
  # adding the top bit = subtracting 2^31; the smallest result, -2^31, is
  # R's NA, which has exactly the right bits (R warns about it, needlessly)
  x[top_bit] <- suppressWarnings(x[top_bit] - 2147483647L - 1L)
  attributes(x) <- attributes(image)
  x
}
