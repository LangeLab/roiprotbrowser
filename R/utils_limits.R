#' Upload limits
#'
#' All upload limits, in one place. Sizes are in MB (1 MB = 1024 x 1024
#' bytes); the image also has a pixel limit, because pixels decide memory use.
#' `export_pixels` limits the pixels of an exported PNG or TIFF file, for
#' the same reason. `metadata_mb` is for a feature metadata table (one row
#' per feature, see `read_feature_metadata()`). `spatialdata_mb` is for a SpatialData `.zarr` folder,
#' zipped (only the parts needed are unzipped); `saved_mb` leaves room for
#' it in saved work. `saved_mb` is for saved work ("Everything", a zip with
#' the files); `settings_mb` for a settings or style file (JSON), also
#' inside such a zip.
#'
#' @return A named list.
#' @noRd
upload_limits <- function() {
  list(
    image_pixels = 100e6,
    image_mb = 300,
    geojson_mb = 50,
    qpproj_mb = 10,
    table_mb = 200,
    metadata_mb = 50,
    spatialdata_mb = 1024,
    export_pixels = 100e6,
    saved_mb = 1100,
    settings_mb = 10
  )
}

#' The kinds of upload
#'
#' For each kind: the name of its size limit in `upload_limits()`, what it
#' is called in messages, and what to do when it is too large. The readers
#' and the app's upload check (which stops a file before it is sent) use
#' the same texts.
#'
#' @return A named list: `image`, `rois`, `project`, `table` (the four
#'   files), `metadata` (a feature metadata table, see
#'   `read_feature_metadata()`), `spatialdata` (a SpatialData file, see `read_spatialdata()`)
#'   and `saved` (saved work, see `read_saved_work()`).
#' @noRd
upload_kinds <- function() {
  list(
    image = list(
      limit = "image_mb", what = "This image",
      advice = "Please export it from QuPath as PNG, or with a larger downsample factor."
    ),
    rois = list(
      limit = "geojson_mb", what = "This ROI file",
      advice = "In QuPath, please export annotations only (not detections or cells)."
    ),
    project = list(
      limit = "qpproj_mb", what = "This QuPath project file",
      advice = "Please check that it is project.qpproj from the QuPath project folder."
    ),
    table = list(
      limit = "table_mb", what = "This table",
      advice = "Please remove the columns you do not need and try again."
    ),
    metadata = list(
      limit = "metadata_mb", what = "This feature metadata table",
      advice = "Please remove the columns you do not need and try again."
    ),
    spatialdata = list(
      limit = "spatialdata_mb", what = "This SpatialData file",
      advice = "Please make a smaller .zarr with only the image, the ROI shapes and the table, without the largest image levels."
    ),
    saved = list(
      limit = "saved_mb", what = "This saved work",
      advice = "Please open the settings-only file instead, and upload your files with it."
    )
  )
}

#' Stop if an upload is over its size limit
#'
#' @param path File to check.
#' @param kind "image", "rois", "project", "table", "metadata", "spatialdata" or "saved" (see
#'   `upload_kinds()`).
#' @param limits From `upload_limits()`.
#' @noRd
check_upload_size <- function(path, kind, limits) {
  k <- upload_kinds()[[kind]]
  check_file_size(path, limits[[k$limit]], k$what, k$advice)
}

#' The message for a file over its size limit
#'
#' @param what,advice As in `check_file_size()`.
#' @param size_mb,limit_mb The file size and the limit, in MB.
#' @noRd
text_too_large <- function(what, size_mb, limit_mb, advice) {
  sprintf(
    "%s is %s MB; the limit is %s MB. %s",
    what, format_count(ceiling(size_mb)), format_count(limit_mb), advice
  )
}

#' Stop if a file is over its size limit
#'
#' @param path File to check.
#' @param limit_mb The limit, in MB.
#' @param what What the file is, for the message (e.g. "This image").
#' @param advice What to do instead, one sentence.
#' @noRd
check_file_size <- function(path, limit_mb, what, advice) {
  if (!file.exists(path)) {
    stop_problem(paste0(what, " could not be found. Please upload it again."))
  }
  size_mb <- file.size(path) / 1024^2
  if (size_mb == 0) {
    stop_problem(paste0(what, " is empty. Please export it again and upload the new file."))
  }
  if (size_mb > limit_mb) stop_problem(text_too_large(what, size_mb, limit_mb, advice))
  invisible(size_mb)
}
