#' Texts for saving and reopening work
#'
#' All texts of saving and reopening (step 7) in one place: messages when a
#' saved file is written, opened and put back on the files, and the short
#' help next to the controls. Each function returns one text. The tone:
#' calm and plain; say what happened and what (if anything) to do.
#'
#' @name saved_work_texts
#' @noRd
NULL

# ---- saving -------------------------------------------------------------------

text_save_needs_files <- function() {
  "To save everything, please upload the image and the ROI file (or the SpatialData file) first."
}

text_saved_too_large <- function(size_mb, limit_mb) {
  sprintf(paste(
    "Everything together would be %s MB; saved work can be opened again up to %s MB.",
    "Please save settings only, and keep your files to upload them with it."
  ), format_count(ceiling(size_mb)), format_count(limit_mb))
}

text_save_failed <- function(details) {
  sprintf("Your work could not be saved. (Details: %s)", details)
}

# ---- opening -------------------------------------------------------------------

text_saved_not_ours <- function() {
  paste(
    "This file is not saved work from the ROI Protein Browser.",
    "Please choose a file made with \"Save your work\" (.json or .zip)."
  )
}

text_saved_newer <- function(app_version) {
  sprintf(paste(
    "This work was saved with a newer version of the app (%s).",
    "Please update the app to open it."
  ), app_version)
}

text_saved_bad <- function(problems) {
  paste(
    "This saved work could not be opened, because some of it is not as the app expects:",
    paste(problems, collapse = " ")
  )
}

text_saved_zip_bad <- function() {
  paste(
    "This zip file is not saved work from the ROI Protein Browser, or it was changed.",
    "Please choose a file made with \"Save your work\", as it was downloaded."
  )
}

text_saved_zip_missing <- function(what) {
  sprintf("This saved work should hold %s, but it is not in the zip file. Please save your work again.", what)
}

text_saved_settings_large <- function() {
  "Please choose a file made with \"Save your work\"; this one is too large for saved settings."
}

# ---- putting saved work back -------------------------------------------------

#' What a kind of file is called in messages
#' @noRd
saved_file_words <- function() {
  c(
    image = "the image", rois = "the ROI file", project = "the QuPath project file", table = "the feature data",
    spatialdata = "the SpatialData file", metadata = "the feature metadata"
  )
}

text_saved_waiting <- function(files) {
  sprintf(paste(
    "Saved work opened. Please upload the files it was saved with: %s.",
    "The settings are put back as soon as they are all in."
  ), paste(sprintf("%s \"%s\"", saved_file_words()[names(files)], vapply(files, `[[`, "", "name")), collapse = ", "))
}

text_opening_saved_work <- function() {
  "Opening your saved work. The figure shows once everything is back."
}

text_saved_back <- function(saved) {
  sprintf("Your saved work is back (saved %s).", saved_time_text(saved))
}

text_saved_files_changed <- function(changes) {
  sprintf(paste(
    "Some files are not the same as when the work was saved: %s.",
    "Everything that still fits them was put back."
  ), paste(changes, collapse = "; "))
}

text_file_changed <- function(kind, saved, now) {
  what <- saved_file_words()[[kind]]
  if (is.null(now)) return(sprintf("no %s now (saved with \"%s\")", sub("^the ", "", what), saved$name))
  if (is.null(saved)) return(sprintf("%s \"%s\" was not used when saving", what, now$name))
  if (identical(saved$name, now$name)) return(sprintf("%s \"%s\" has changed", what, now$name))
  sprintf("%s is now \"%s\" (saved with \"%s\")", what, now$name, saved$name)
}

text_saved_left_out <- function(items) {
  sprintf("Not put back, because it does not fit the files now: %s.", paste(items, collapse = "; "))
}

quoted_examples <- function(x) {
  format_examples(paste0("\"", x, "\""), 5)
}

text_left_out_feature <- function(feature) {
  sprintf("the feature shown (\"%s\")", feature)
}

text_left_out_marker <- function(feature) {
  sprintf("the second feature (\"%s\")", feature)
}

text_left_out_types <- function(features) {
  paste("number or category for", quoted_examples(features))
}

text_left_out_ranges <- function(features) {
  paste("the color range for", quoted_examples(features))
}

text_left_out_titles <- function(features) {
  paste("the legend title for", quoted_examples(features))
}

text_left_out_italic <- function(features) {
  paste("the legend title in italics for", quoted_examples(features))
}

text_left_out_labels <- function(ids) {
  paste("the label text for ROI", quoted_examples(ids))
}

text_left_out_batch <- function(features) {
  paste("the features for several figures", quoted_examples(features))
}

text_left_out_id_column <- function(column) {
  sprintf("the feature data column for the ROI ID (\"%s\")", column)
}

text_left_out_metadata_column <- function(column) {
  sprintf("the feature metadata column with the feature names (\"%s\")", column)
}

text_left_out_filter <- function(conditions) {
  paste("the filter conditions", paste(sprintf("\"%s\"", vapply(conditions, condition_text, "")), collapse = ", "))
}

text_left_out_image_name <- function(name) {
  sprintf("the image in the QuPath project (\"%s\")", name)
}

text_left_out_crop <- function() {
  "the crop (it does not fit inside the image)"
}

text_style_applied <- function() {
  "The style is applied: colors, fonts, sizes and the like. Nothing else was changed."
}

text_from_saved_work <- function(name) {
  sprintf("From your saved work: \"%s\".", name)
}

#' "2026-11-01T21:05:00Z" as "2026-11-01 21:05 UTC"
#' @noRd
saved_time_text <- function(saved) {
  time <- as.POSIXct(saved, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  if (is.na(time)) return(saved)
  format(time, "%Y-%m-%d %H:%M UTC")
}

# ---- help next to the controls ----------------------------------------------------

text_save_help <- function(limit_mb) {
  sprintf(paste(
    "Settings only: a small file; to continue, open it under \"Your files\" and upload the same files.",
    "Everything: one zip with your files too (up to %s MB). Style only: the look, for other data.",
    "Nothing is kept on the server."
  ), format_count(limit_mb))
}

text_download_busy_save <- function() {
  "Making your file. It downloads when it is ready, no need to click again."
}

text_open_help <- function() {
  "A file saved with \"Save your work\". Open it before or after uploading your files."
}
