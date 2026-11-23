#' Message texts for reading a SpatialData file
#'
#' All texts that `read_spatialdata()` and its helpers show, in one place,
#' so the wording can be checked and changed together. The tone: calm and
#' plain; say what happened and what (if anything) to do.
#'
#' @name spatialdata_texts
#' @noRd
NULL

# ---- the file -----------------------------------------------------------------

text_sd_not_zip <- function() {
  paste(
    "This file could not be opened as a .zip.",
    "Please zip the .zarr folder (the whole folder) and upload the .zip."
  )
}

text_sd_no_zarr <- function() {
  paste(
    "This .zip has no SpatialData folder (a .zarr folder with images, shapes and tables).",
    "Please zip the whole .zarr folder and upload the .zip."
  )
}

text_sd_damaged <- function() {
  paste(
    "Part of this SpatialData file could not be read; the file may be damaged or incomplete.",
    "Please save it again and zip the whole .zarr folder."
  )
}

text_sd_unzipped_too_large <- function(mb) {
  sprintf(
    paste(
      "The parts of this SpatialData file the app needs are %s MB unzipped, which is too large.",
      "Please make a smaller .zarr with only the image, the ROI shapes and the table."
    ),
    format_count(ceiling(mb))
  )
}

text_sd_missing_parts <- function(missing) {
  words <- c(images = "image", shapes = "ROI shapes", tables = "table")[missing]
  sprintf(
    paste(
      "This SpatialData file has no %s. The app needs all three: an image, ROI shapes,",
      "and a table with one row per ROI."
    ),
    paste(words, collapse = " and no ")
  )
}

# ---- the table and the shapes -------------------------------------------------------

text_sd_no_table_on_shapes <- function(tables, shapes) {
  sprintf(
    paste(
      "None of this file's tables (%s) is linked to its ROI shapes (%s).",
      "The app needs a table with one row per ROI, linked to the shapes",
      "(in SpatialData, the table's region is the shapes' name)."
    ),
    format_examples(tables), format_examples(shapes)
  )
}

text_sd_no_instance_key <- function(key) {
  sprintf(
    "The table says its ROI IDs are in the column \"%s\", but it has no such column. Please check the table.",
    key
  )
}

text_sd_no_features <- function() {
  "The table has ROI IDs but no values to show. Please check that the table has values for each ROI."
}

text_sd_column_unknown <- function(name, type) {
  sprintf(
    "The table's column \"%s\" is stored in a way the app cannot read yet (%s). Please let us know.",
    name, if (nzchar(type)) type else "unknown"
  )
}

text_sd_shapes_layout <- function() {
  paste(
    "The ROI shapes are stored in a way the app cannot read (an older SpatialData layout).",
    "Please save the file again with a recent version of spatialdata."
  )
}

text_sd_no_areas <- function() {
  "The ROI shapes have no areas (only lines or points without a radius). The app needs polygons or circles."
}

text_sd_circles <- function(n) {
  sprintf("%s drawn as circles, from their center and radius.", if (n == 1) "1 ROI is" else paste(format_count(n), "ROIs are"))
}

# ---- the image ---------------------------------------------------------------------------

text_sd_several_images <- function(images, used) {
  sprintf(
    "This file has %s images (%s). Showing \"%s\"; another can be chosen.",
    format_count(length(images)), format_examples(images, 5), used
  )
}

text_sd_image_not_found <- function(name, used) {
  sprintf("This file has no image \"%s\", so \"%s\" is shown.", name, used)
}

text_sd_image_axes <- function(axes) {
  sprintf(
    "The image has the axes %s; the app reads images with the axes c, y, x (or y, x). Please check the image.",
    paste(axes, collapse = ", ")
  )
}

text_sd_image_too_large <- function(width, height, limit) {
  sprintf(
    paste(
      "Even the smallest level of this image is %s × %s pixels; the limit is %s million.",
      "Please save the image with smaller levels (e.g. with spatialdata's scale factors)."
    ),
    format_count(width), format_count(height), format_count(limit / 1e6)
  )
}

text_sd_first_channel <- function(n, label) {
  sprintf(
    "The image has %s channels; the first (%s) is shown in grey.",
    format_count(n), label
  )
}

text_sd_stretched <- function(low, high) {
  sprintf(
    "The image's values go from %s to %s; they are shown from black to white.",
    format_count(signif(low, 4)), format_count(signif(high, 4))
  )
}

# ---- transforms -------------------------------------------------------------------------------

text_sd_no_shared_system <- function(image, shapes) {
  sprintf(
    paste(
      "The image \"%s\" and the ROI shapes \"%s\" are not placed in the same coordinate system,",
      "so the app cannot line them up. Please give both a transform to the same coordinate system (e.g. \"global\")."
    ),
    image, shapes
  )
}

text_sd_transform_unknown <- function() {
  paste(
    "A transform in this file could not be read; the app reads scale, translation and",
    "sequences of these. Please check the file's transforms."
  )
}

text_sd_transform_rotated <- function() {
  "The image or the ROI shapes are rotated, which the app cannot show yet. Please save them without rotation."
}
