#' Work out the image scale
#'
#' QuPath saves ROI coordinates in pixels of the full-resolution image. The
#' uploaded image is usually smaller, so the ROIs must be shrunk by the
#' same factor to line up with it. The factor is full-resolution size
#' divided by image size, worked out separately for width and height; the
#' pixel size of the image is the original pixel size times the factor.
#'
#' The sizes come from the QuPath project file. If it has several images,
#' the one to use is given by name. Without a project file (or without
#' sizes in it), the downsample factor used in QuPath's export dialog is
#' typed instead, with an optional pixel size. Typed values win over the
#' project file.
#'
#' @param image_width,image_height Size of the uploaded image, in pixels.
#' @param project_images Images from `read_qupath_project()`, or `NULL`.
#' @param image_name Name of the project image to use, if there are several.
#' @param downscale Typed downsample factor, or `NULL`.
#' @param pixel_size_um Typed pixel size of the full-size image, in
#'   \eqn{\mu}m, or `NULL`.
#'
#' @return A list with `status` ("ok"; "choose image" when the project has
#'   several images and none is given; "type factor" when the factor is
#'   not known; "does not fit" when width and height give different
#'   factors), `source` ("project file", "typed" or `NA`), `image_name`,
#'   `full_width`, `full_height`, `factor_x`, `factor_y`, `pixel_width_um`
#'   and `pixel_height_um` (pixel size of the uploaded image; `NA` if not
#'   known), and `messages`.
#' @noRd
image_scale <- function(image_width, image_height, project_images = NULL, image_name = NULL,
                        downscale = NULL, pixel_size_um = NULL) {
  check_typed_number(downscale, "downsample factor")
  check_typed_number(pixel_size_um, "pixel size")
  typed_pixel_um <- if (is.null(pixel_size_um)) NA_real_ else pixel_size_um

  if (!is.null(downscale)) {
    pixel_um <- typed_pixel_um * downscale
    return(scale_info(
      "ok", "typed", NA_character_, image_width * downscale, image_height * downscale,
      downscale, downscale, pixel_um, pixel_um,
      new_messages("note", text_scale_typed(downscale, pixel_um))
    ))
  }

  if (is.null(project_images)) {
    return(scale_info(
      "type factor",
      messages = new_messages("warning", text_scale_no_project())
    ))
  }
  if (nrow(project_images) == 0) {
    # read_qupath_project() has already said that the sizes are missing
    return(scale_info("type factor"))
  }

  if (!is.null(image_name)) {
    picked <- which(project_images$name == image_name)
    if (length(picked) == 0) {
      return(scale_info(
        "choose image",
        messages = new_messages("warning", text_scale_image_not_in_project(image_name))
      ))
    }
    picked <- picked[1]
  } else if (nrow(project_images) == 1) {
    picked <- 1
  } else {
    # read_qupath_project() has already said that there are several images
    return(scale_info("choose image"))
  }

  image <- project_images[picked, ]
  if (is.na(image$width) || is.na(image$height)) {
    # read_qupath_project() has already said that this size is missing
    return(scale_info("type factor", image_name = image$name))
  }
  factor_x <- image$width / image_width
  factor_y <- image$height / image_height
  original_um <- c(image$pixel_width_um, image$pixel_height_um)
  if (!is.na(typed_pixel_um)) original_um <- c(typed_pixel_um, typed_pixel_um)

  fits <- factor_x >= 0.99 && factor_y >= 0.99 &&
    factors_agree(factor_x, factor_y, image_width, image_height)
  messages <- if (fits) {
    new_messages("note", text_scale_from_project(factor_x, original_um[1] * factor_x))
  } else if (factor_x < 0.99 || factor_y < 0.99) {
    new_messages("warning", text_scale_larger())
  } else {
    new_messages("warning", text_scale_does_not_fit(factor_x, factor_y))
  }
  scale_info(
    if (fits) "ok" else "does not fit", "project file", image$name, image$width, image$height,
    factor_x, factor_y, original_um[1] * factor_x, original_um[2] * factor_y, messages
  )
}

#' The result of `image_scale()`
#' @noRd
scale_info <- function(status, source = NA_character_, image_name = NA_character_,
                       full_width = NA_real_, full_height = NA_real_,
                       factor_x = NA_real_, factor_y = NA_real_,
                       pixel_width_um = NA_real_, pixel_height_um = NA_real_,
                       messages = new_messages()) {
  list(
    status = status, source = source, image_name = image_name,
    full_width = full_width, full_height = full_height,
    factor_x = factor_x, factor_y = factor_y,
    pixel_width_um = pixel_width_um, pixel_height_um = pixel_height_um,
    messages = messages
  )
}

#' TRUE if the width and height factors are the same, apart from rounding
#'
#' QuPath rounds the exported image to whole pixels, which can change each
#' factor by up to about factor / image size. Differences up to twice that,
#' or 1%, count as the same.
#' @noRd
factors_agree <- function(factor_x, factor_y, image_width, image_height) {
  allowed <- max(0.01 * max(factor_x, factor_y), factor_x / image_width + factor_y / image_height)
  abs(factor_x - factor_y) <= allowed
}

#' Stop unless a typed value is NULL or one number above 0
#' @noRd
check_typed_number <- function(x, what) {
  if (is.null(x)) return(invisible())
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || !is.finite(x) || x <= 0) {
    stop_problem(text_scale_bad_number(what))
  }
  invisible()
}

#' Line the ROIs up with the image
#'
#' Divides the coordinates by the downsample factor and flips y: QuPath
#' counts y from the top of the image, the figure counts from the bottom.
#' Afterwards the image covers x from 0 to its width and y from 0 to its
#' height.
#'
#' @param rois ROI shapes (sf) in full-resolution pixels.
#' @param scale The result of `image_scale()`, with status "ok".
#' @param image_height Height of the uploaded image, in pixels.
#' @return `rois` with the new coordinates.
#' @noRd
align_rois <- function(rois, scale, image_height) {
  stopifnot(scale$status == "ok")
  shrink_and_flip <- matrix(c(1 / scale$factor_x, 0, 0, -1 / scale$factor_y), 2, 2)
  sf::st_geometry(rois) <- sf::st_geometry(rois) * shrink_and_flip + c(0, image_height)
  rois
}

#' ROIs that reach outside the image
#'
#' @param rois Aligned ROI shapes.
#' @param width,height Image size, in pixels. One pixel of leeway is
#'   allowed, for ROIs drawn up to the edge.
#' @return The IDs (or names, or classes) of the ROIs outside.
#' @noRd
rois_outside <- function(rois, width, height) {
  boxes <- vapply(sf::st_geometry(rois), sf::st_bbox, numeric(4))
  outside <- boxes[1, ] < -1 | boxes[2, ] < -1 | boxes[3, ] > width + 1 | boxes[4, ] > height + 1
  label <- if ("id" %in% names(rois)) rois$id else rep(NA_character_, nrow(rois))
  first_present(label, rois$name, rois$class, "no name")[outside]
}
