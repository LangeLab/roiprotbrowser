#' Read the QuPath project file
#'
#' Reads, for each image in a QuPath project file (`project.qpproj`), its
#' name, full-resolution width and height, and pixel size in
#' \eqn{\mu}m. Nothing else is kept: the folder paths stored in the file are
#' never read into the result.
#'
#' Fields are found by name, wherever they are in an image's entry, so small
#' format changes in future QuPath versions do not break the reader.
#'
#' @param path QuPath project file.
#' @inheritParams read_image
#'
#' @return A list with `images` (a data frame with one row per image:
#'   `name`, `width`, `height`, `pixel_width_um`, `pixel_height_um`; `NA`
#'   where the file has no value) and `messages` (a data frame with columns
#'   `level` and `text`). If the file cannot be used, the function stops
#'   with a plain-language message.
#' @export
read_qupath_project <- function(path, limits = upload_limits()) {
  messages <- new_messages()
  check_file_size(
    path, limits$qpproj_mb, "This QuPath project file",
    "Please check that it is project.qpproj from the QuPath project folder."
  )

  json <- tryCatch(
    jsonlite::read_json(path, simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (!is.list(json)) {
    stop_problem(paste(
      "This file could not be read as a QuPath project file. Please upload",
      "project.qpproj from the QuPath project folder, as it is."
    ))
  }

  entries <- find_field(json, "images")
  if (!is.list(entries)) entries <- list()
  images <- do.call(rbind, c(
    list(data.frame(
      name = character(), width = numeric(), height = numeric(),
      pixel_width_um = numeric(), pixel_height_um = numeric()
    )),
    lapply(entries, project_image_info)
  ))

  if (nrow(images) == 0) {
    return(list(images = images, messages = add_message(messages, "warning", paste(
      "The QuPath project file has no image sizes, so the image scale cannot be",
      "worked out from it. You can type the downscale factor instead."
    ))))
  }
  if (nrow(images) > 1) {
    messages <- add_message(messages, "note", sprintf(
      "The QuPath project has %s images. You will pick the one that belongs to your image.",
      format_count(nrow(images))
    ))
  }
  label <- images$name %|NA|% "(no name)"
  no_size <- is.na(images$width) | is.na(images$height)
  for (i in which(no_size)) {
    messages <- add_message(messages, "warning", sprintf(
      paste(
        "The QuPath project file has no size for image \"%s\".",
        "If you use this image, you can type the downscale factor instead."
      ),
      label[i]
    ))
  }
  for (i in which(!no_size & is.na(images$pixel_width_um))) {
    messages <- add_message(messages, "warning", sprintf(
      paste(
        "The QuPath project file has no pixel size for image \"%s\" (it may not be",
        "calibrated in QuPath). Without it there is no scale bar; you can type it later."
      ),
      label[i]
    ))
  }

  list(images = images, messages = messages)
}

#' Name, size and pixel size of one image entry of a project file
#'
#' @param entry One element of the project file's `images`.
#' @return A one-row data frame.
#' @noRd
project_image_info <- function(entry) {
  name <- as_text(find_field(entry, "imageName")) %|NA|% as_text(find_field(entry, "name"))
  # An image name is a file name; drop any folder part, to be safe.
  name <- sub(".*[/\\\\]", "", name)
  calibration <- find_field(entry, "pixelCalibration")
  data.frame(
    name = name,
    width = as_number(find_field(entry, "width")),
    height = as_number(find_field(entry, "height")),
    pixel_width_um = length_um(calibration$pixelWidth),
    pixel_height_um = length_um(calibration$pixelHeight)
  )
}

#' Find a field by name, nearest to the top first
#'
#' Looks at all fields on one level before going one level deeper, so e.g.
#' an image's `width` is found before the `width` of its resolution levels.
#'
#' @param x Parsed JSON (lists).
#' @param name Field name.
#' @return The field's value, or `NULL`.
#' @noRd
find_field <- function(x, name) {
  level <- list(x)
  while (length(level) > 0) {
    for (node in level) {
      if (is.list(node) && !is.null(names(node)) && name %in% names(node)) {
        return(node[[name]])
      }
    }
    level <- unlist(Filter(is.list, level), recursive = FALSE)
    level <- Filter(is.list, level)
  }
  NULL
}

#' A pixel length from QuPath (`{value, unit}`) in micrometres
#'
#' @param x A list with `value` and `unit`.
#' @return A number, or `NA` if the unit is not a length (e.g. "px", which
#'   QuPath writes for images without a pixel size).
#' @noRd
length_um <- function(x) {
  value <- as_number(x$value)
  unit <- tolower(as_text(x$unit) %|NA|% "")
  factor <- switch(unit,
    "\u00b5m" = , "\u03bcm" = , "um" = , "micron" = , "microns" = , "micrometer" = 1,
    "nm" = 1e-3,
    "mm" = 1e3,
    NA_real_
  )
  value * factor
}

#' A single positive number, or NA
#' @noRd
as_number <- function(x) {
  if (length(x) != 1 || !is.numeric(x) || is.na(x) || x <= 0) return(NA_real_)
  as.numeric(x)
}
