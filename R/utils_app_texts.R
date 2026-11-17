#' Message texts for the app screen
#'
#' All texts that the app's modules show or write to the log, in one place,
#' so the wording can be checked and changed together. Each function
#' returns one text. The tone: calm and plain; say what happened and what
#' (if anything) to do.
#'
#' @name app_texts
#' @noRd
NULL

# ---- uploads -------------------------------------------------------------------

text_guide_link <- function() {
  "How to use the app in 2 min"
}

text_help_link <- function() {
  "How to prepare your files"
}

# the back link at the top right; the tab's name follows (back_link.js)
text_back_to_tab <- function() {
  "\u2190 Back to "
}

text_upload_needed <- function() {
  "Upload the image and the ROI file (GeoJSON) to see the figure."
}

text_reading <- function(kind) {
  c(
    image = "Reading the image", rois = "Reading the ROI file",
    project = "Reading the QuPath project file", table = "Reading the table"
  )[[kind]]
}

text_choice_not_used <- function(problem) {
  paste(problem, "The figure is shown without this choice for now.")
}

# ---- the figure -------------------------------------------------------------------

text_no_figure_yet <- function() {
  "The figure appears here once the image and the ROI file are uploaded."
}

text_zoom_note <- function() {
  paste(
    "Hover over an ROI to see its ID and value; click it for its details. To zoom, turn on zoom with the magnifier",
    "button at the top right of the figure, then scroll to zoom and drag to move.",
    "Zooming here is for looking only: the exported figure shows the whole image",
    "(or the crop), not this zoom. For a sharp close-up, use \"Crop to this view\" under Crop."
  )
}

text_screen_size_help <- function() {
  paste(
    "Bigger is sharper when you zoom in, but slower: from 6,000 px, a large image can take several",
    "seconds to appear. This changes only the screen, not the export."
  )
}

text_log2_help <- function() {
  paste(
    "Spectronaut report: the values are shown as in the report. Log2 spreads them more",
    "evenly over the colors, so a few very high values do not hide the others. It changes",
    "only what is shown, not your file."
  )
}

# ---- the login (when the app has a password) ------------------------------------

text_login_title <- function() {
  "ROI Protein Browser"
}

# ---- the log (for the person running the app) ------------------------------------

text_link_check_passed <- function(version) {
  sprintf(
    "roiprotbrowser: startup check passed (ggiraph %s): the image is sent to the browser once, by link.",
    version
  )
}

text_link_check_failed <- function(version) {
  sprintf(paste(
    "roiprotbrowser: startup check failed (ggiraph %s): the drawing with the image by link",
    "differs from the drawing with the image inside. The image is put inside the figure instead,",
    "which is slower. Please report this; it may come from a ggiraph update."
  ), version)
}

text_link_not_found <- function() {
  "roiprotbrowser: the image stand-in was not found in the drawing, so the image is put inside the figure."
}
