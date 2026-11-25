#' Message texts for the figure
#'
#' All texts that `figure_settings()`, `make_figure()` and their helpers
#' show, in one place, so the wording can be checked and changed together.
#' Each function returns one text. The tone: calm and plain; say what
#' happened and what (if anything) to do.
#'
#' @name figure_texts
#' @noRd
NULL

# ---- settings -------------------------------------------------------------------

text_settings_not_list <- function() {
  "The figure settings must be a list, as made by figure_settings()."
}

text_setting_group_bad <- function(group) {
  sprintf("The settings in \"%s\" must be a list.", group)
}

text_setting_unknown <- function(path) {
  sprintf("There is no figure setting called \"%s\". Please check the spelling.", path)
}

text_setting_bad <- function(label, path, rule) {
  sprintf("The %s (%s) must be %s.", label, path, rule)
}

text_color_range_bad <- function() {
  "The color range must be a list with one entry per feature, e.g. list(Gls = list(min = 0, max = 10))."
}

text_color_range_feature_bad <- function(feature) {
  sprintf(paste(
    "The color range for \"%s\" must be list(min, max) with numbers (or NA for",
    "automatic), and min smaller than max."
  ), feature)
}

# ---- the figure -------------------------------------------------------------------

text_feature_unknown <- function(feature) {
  sprintf("There is no feature called \"%s\" in the data. Please pick another one.", feature)
}

text_crop_outside <- function() {
  "The crop area lies outside the image. Please choose an area on the image."
}

text_image_does_not_fit <- function() {
  # a bug, not a user mistake: the image was made for other settings
  "The image given to make_figure() was made for another crop or other image settings."
}

text_colors_repeat <- function(feature, n_categories, palette, n_colors) {
  sprintf(paste(
    "The feature \"%s\" has %s, but the palette \"%s\" has only %s, so some",
    "colors are used twice. The palette \"Hues\" has a color for each category."
  ), feature, paste(format_count(n_categories), "categories"), palette, count_text(n_colors, "color"))
}

text_feature_no_values <- function(feature, hidden = FALSE) {
  if (hidden) {
    return(sprintf(paste(
      "The feature \"%s\" has no values for these ROIs, so all of them are hidden.",
      "Untick \"Hide ROIs without a value\" to see them."
    ), feature))
  }
  sprintf("The feature \"%s\" has no values for these ROIs, so all of them are drawn in the missing-value color.", feature)
}

text_marker_no_values <- function(feature) {
  sprintf("The marker feature \"%s\" has no values for these ROIs, so no marker is shown.", feature)
}

text_rois_not_drawn <- function() {
  "The ROIs are not drawn until the image scale is known."
}

#' Scale bar text, e.g. "100 um" (with the micro sign) or "1 mm"
#' @noRd
scale_bar_text <- function(um) {
  if (um >= 1000 && um %% 1000 == 0) return(paste(format_count(um / 1000), "mm"))
  paste(format(um, big.mark = ",", trim = TRUE, scientific = FALSE), "\u00b5m")
}
