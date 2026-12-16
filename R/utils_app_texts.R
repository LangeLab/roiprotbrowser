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

# the links at the top right of the top bar
text_github_link <- function() {
  "Code and issues on GitHub"
}

text_lab_link <- function() {
  "Lange Lab"
}

# the back link at the top right; the tab's name follows (back_link.js)
text_back_to_tab <- function() {
  "\u2190 Back to "
}

text_upload_needed <- function(source = "qupath") {
  if (identical(source, "spatialdata")) {
    "Upload the SpatialData file (the .zarr folder, zipped) to see the figure."
  } else {
    "Upload the image and the ROI file (GeoJSON) to see the figure."
  }
}

text_source_label <- function() "Your files are"

text_reading <- function(kind) {
  c(
    image = "Reading the image", rois = "Reading the ROI file",
    project = "Reading the QuPath project file", table = "Reading the feature data",
    spatialdata = "Reading the SpatialData file", metadata = "Reading the feature metadata"
  )[[kind]]
}

text_choice_not_used <- function(problem) {
  paste(problem, "The figure is shown without this choice for now.")
}

# ---- the demo data (#32) --------------------------------------------------------

text_demo_button <- function() {
  "Try it with demo data"
}

text_demo_saved_link <- function() {
  "See a finished figure"
}

text_from_demo <- function(name) {
  sprintf("Demo data: \"%s\".", name)
}

# next to the figure while the demo image is in use; the note is the one
# in the demo folder's demo.txt
text_demo_note <- function(note) {
  paste("Demo data.", note)
}

text_demo_replace_title <- function() {
  "Load the demo data?"
}

text_demo_replace <- function() {
  "This replaces the files you have loaded. Save your work first if you want to keep it."
}

text_demo_replace_ok <- function() {
  "Load the demo data"
}

# ---- the figure -------------------------------------------------------------------

text_no_figure_yet <- function() {
  "The figure appears here once the image and the ROI file are uploaded."
}

text_zoom_note <- function() {
  paste(
    "Hover over an ROI to see its ID and value; click it for its details. To zoom, turn on zoom with the magnifier",
    "button at the top right of the figure, then scroll to zoom and drag to move. While zoom is on, the",
    "magnifier is crossed out: click it again to turn zoom off.",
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
    "evenly over the colors."
  )
}

text_log2_help_spatialdata <- function() {
  paste(
    "SpatialData file: the values of the table's matrix are shown as they are. Log2 spreads them",
    "more evenly over the colors."
  )
}

text_pseudo_count_label <- function() {
  "Pseudo count"
}

text_pseudo_count_help <- function() {
  "Added to each value before its log2 is taken, so 0 has a value too (the log2 of 1 is 0)."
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

text_zoom_check_passed <- function(version) {
  sprintf(
    "roiprotbrowser: zoom check passed (ggiraph %s): the zoom moves only the image, not the legend.",
    version
  )
}

text_zoom_check_failed <- function(version) {
  sprintf(paste(
    "roiprotbrowser: zoom check failed (ggiraph %s): the image's part of the figure is not where",
    "the browser looks for it. The whole figure zooms instead, legend included.",
    "Please report this; it may come from a ggiraph update."
  ), version)
}

# the demo folder, checked when the app starts (read_demo_folder())

text_demo_no_folder <- function(folder) {
  sprintf("roiprotbrowser: the demo data folder \"%s\" was not found. Check `demo_data` in run_app().", paste(folder, collapse = " "))
}

text_demo_no_list <- function(folder) {
  sprintf(paste(
    "roiprotbrowser: the demo data folder \"%s\" has no demo.txt. It needs one that names the files,",
    "one per line: image, rois, project and table (and optionally saved and note), e.g. \"image: demo_image.png\"."
  ), folder)
}

text_demo_bad_line <- function(line) {
  sprintf("roiprotbrowser: this line of the demo data's demo.txt is not \"kind: file name\": \"%s\".", line)
}

text_demo_unknown_key <- function(key) {
  sprintf(paste(
    "roiprotbrowser: the demo data's demo.txt has \"%s\", which the app does not know.",
    "It knows image, rois, project, table, saved and note."
  ), key)
}

text_demo_key_twice <- function(key) {
  sprintf("roiprotbrowser: the demo data's demo.txt has \"%s\" twice.", key)
}

text_demo_missing_keys <- function(keys) {
  sprintf("roiprotbrowser: the demo data's demo.txt does not name the %s.", paste(keys, collapse = ", "))
}

text_demo_no_file <- function(kind, name) {
  sprintf("roiprotbrowser: the demo data's file for \"%s\", \"%s\", is not in its folder.", kind, name)
}

text_link_not_found <- function() {
  "roiprotbrowser: the image stand-in was not found in the drawing, so the image is put inside the figure."
}
