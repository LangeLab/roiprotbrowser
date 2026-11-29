#' Texts for the figure controls
#'
#' All texts of the controls (step 5) in one place: the messages shown
#' when a control cannot be used, and the short help next to the
#' controls. Each function returns one text. The tone: calm and plain; say
#' what happened and what (if anything) to do.
#'
#' @name controls_texts
#' @noRd
NULL

# ---- messages -------------------------------------------------------------------

text_control_not_used <- function(label, rule) {
  sprintf("The %s must be %s. The figure uses the default for now.", label, rule)
}

text_color_range_not_used <- function(feature) {
  sprintf(
    "The color range for \"%s\" needs a min below the max. The figure uses the range of its values for now.",
    feature
  )
}

text_crop_not_used <- function(width, height) {
  sprintf(paste(
    "The crop needs left below right and bottom below top, inside the image",
    "(0 to %s pixels across, 0 to %s up). The crop was not changed."
  ), format_count(width), format_count(height))
}

text_no_scale_bar <- function() {
  "No scale bar: the pixel size is not known. Type the pixel size of the original image to add one."
}

# ---- help next to the controls ----------------------------------------------------

text_color_range_help <- function(range) {
  if (length(range) == 0 || all(is.na(range))) return("Leave empty to use the range of the values.")
  sprintf(
    "Leave empty to use the range of the values (%s to %s). Values outside get the end colors.",
    format_value(range[1]), format_value(range[2])
  )
}

text_image_opacity_help <- function() {
  "Moving this is instant: the image is not sent again."
}

text_scale_bar_help <- function() {
  "Length: leave empty for a round length that fits. Shown only when the pixel size is known."
}

text_size_help <- function() {
  paste(
    "The size of the exported file. Fonts and lines are in points at this size; the screen shows a scaled copy.",
    "With the ratio locked, the size you type stays and the other one follows, so the image fills the figure.",
    "Unlocked, both are yours; the image keeps its shape, with empty space around it."
  )
}

text_ratio_lock_label <- function() {
  "Lock the ratio to the image"
}

text_marker_help <- function() {
  paste(
    "A shape inside each ROI with a value for this feature, colored by that value, e.g. a phosphosite",
    "normalized to its protein next to the protein coloring the ROIs. No value, no shape.",
    "Its color range and legend title are the feature's own, as when it colors the ROIs."
  )
}

text_legend_title_help <- function() {
  "Kept for each feature. Leave empty to use the feature's name."
}

#' The unit fields (#42)
#' @noRd
text_unit_placeholder <- function() {
  "e.g. log2 intensity"
}

text_unit_help <- function() {
  paste(
    "Optional, for whichever feature colors the ROIs: shown under the legend title in smaller text,",
    "and after the value on hover and in an ROI's details."
  )
}

#' The legend's sizes (#44)
#' @noRd
text_legend_size_help <- function() {
  paste(
    "Leave empty for the usual size: the title and text then follow \"Font size (pt)\" under Text.",
    "The length runs along the color bar, the thickness across it; a category legend's keys are",
    "squares as wide as the thickness. Both legends, with a second feature, get these sizes."
  )
}

text_marker_unit_help <- function() {
  "Optional, for the second feature: shown under its legend title in smaller text, and after its value."
}

text_label_text_help <- function() {
  "Type a new text for this label; leave it empty to hide the label."
}

text_seed_help <- function() {
  paste(
    "Only labels that crowd each other are moved apart, by chance: a new number gives them another",
    "arrangement, and the same number always the same one. Labels with room around them stay above their ROI."
  )
}

text_crop_help <- function() {
  paste(
    "In image pixels, counted from the bottom left corner. Or zoom in on the figure",
    "(turn on zoom with the magnifier button above it) and click \"Crop to this view\".",
    "The cropped area is drawn again from the full image, so it stays sharp."
  )
}
