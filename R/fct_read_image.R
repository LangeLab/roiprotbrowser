#' Read the image
#'
#' Reads a PNG, JPEG or TIFF image (e.g. exported from QuPath with
#' File > Export images > Rendered RGB) into R's compact image format
#' (a nativeRaster, 4 bytes per pixel). The file size and the pixel count
#' are checked first; the pixel count comes from the file header, so an
#' image over the limit is never loaded.
#'
#' PNG is read with [png::readPNG()]; JPEG and TIFF with magick, then turned
#' into the same format. For a TIFF with several pages, only the first page
#' is read.
#'
#' @param path Image file.
#' @param limits Upload limits; see `upload_limits()`.
#'
#' @return A list with `image` (nativeRaster, `height` rows by `width`
#'   columns), `width` and `height` (pixels), `format` ("png", "jpeg" or
#'   "tiff") and `messages` (a data frame with columns `level` and `text`).
#'   If the file cannot be used, the function stops with a plain-language
#'   message.
#' @export
read_image <- function(path, limits = upload_limits()) {
  messages <- new_messages()
  check_file_size(
    path, limits$image_mb, "This image",
    "Please export it from QuPath as PNG, or with a larger downscale factor."
  )

  header <- image_header(path)
  if (is.null(header)) {
    stop_problem(paste(
      "This file is not a PNG, JPEG or TIFF image.",
      "Please export the image from QuPath as PNG (recommended) or TIFF."
    ))
  }
  if (anyNA(c(header$width, header$height))) {
    stop_problem(damaged_image_text)
  }

  pixels <- header$width * header$height
  if (pixels > limits$image_pixels) {
    stop_problem(sprintf(
      paste(
        "This image is %s \u00d7 %s pixels (%s million); the limit is %s million.",
        "Please export it again from QuPath with a downscale factor about %s\u00d7",
        "larger than the one you used, so the image is about %s\u00d7 smaller."
      ),
      format_count(header$width), format_count(header$height),
      format_count(round(pixels / 1e6, 1)), format_count(limits$image_pixels / 1e6),
      ceiling(sqrt(pixels / limits$image_pixels)), ceiling(sqrt(pixels / limits$image_pixels))
    ))
  }

  image <- tryCatch(
    if (header$format == "png") png::readPNG(path, native = TRUE) else magick_native(path),
    error = function(e) stop_problem(damaged_image_text)
  )

  if (header$format == "jpeg") {
    messages <- add_message(messages, "note", paste(
      "JPEG images work, but they can look blurred or blocky.",
      "For sharper figures, export the image from QuPath as PNG."
    ))
  }

  list(
    image = image,
    width = dim(image)[2],
    height = dim(image)[1],
    format = header$format,
    messages = messages
  )
}

damaged_image_text <- paste(
  "This image could not be read; the file may be damaged or incomplete.",
  "Please export it again from QuPath."
)

#' Read a JPEG or TIFF with magick into a nativeRaster
#'
#' magick gives the pixels as bytes (red, green, blue, alpha, pixel by pixel,
#' row by row). A nativeRaster stores each pixel as one 4-byte number in the
#' same order, so the bytes can be read as numbers directly.
#'
#' @param path Image file.
#' @noRd
magick_native <- function(path) {
  # "[0]" reads only the first page of a TIFF with several pages.
  bitmap <- magick::image_data(magick::image_read(paste0(path, "[0]")), channels = "rgba")
  width <- dim(bitmap)[2]
  height <- dim(bitmap)[3]
  structure(
    readBin(bitmap, "integer", n = width * height, size = 4, endian = "little"),
    dim = c(height, width),
    class = "nativeRaster",
    channels = 4L
  )
}
