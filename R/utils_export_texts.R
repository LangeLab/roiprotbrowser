#' Texts for the export
#'
#' All texts of the export (step 6) in one place: messages from
#' [export_figure()] and [export_figures()], and the short help next to the
#' export controls. Each function returns one text. The tone: calm and
#' plain; say what happened and what (if anything) to do.
#'
#' @name export_texts
#' @noRd
NULL

# ---- messages -------------------------------------------------------------------

text_export_format_unknown <- function(format) {
  sprintf("The file format must be png, tiff, pdf or svg, not \"%s\".", format)
}

text_export_too_large <- function(size, limit) {
  sprintf(
    "This figure would be %s x %s pixels; the limit is %s million. Please choose a lower dpi or a smaller size.",
    format_count(size[1]), format_count(size[2]), format_count(limit / 1e6)
  )
}

text_export_few_pixels <- function(has) {
  sprintf(paste(
    "Good to know: the image (or the crop) has %s pixels across, fewer than this size and dpi could show.",
    "All available pixels are used."
  ), format_count(has))
}

text_pdf_other_fonts <- function(fonts) {
  sprintf(paste(
    "The PDF uses %s instead of the app's fonts (same letter widths, so the layout is the same).",
    "This happens when R drew another PDF or plot with cairo before the app's package was loaded.",
    "To get the app's fonts, restart R and load the package first, or export as SVG."
  ), paste(fonts, collapse = ", "))
}

text_pdf_look_alikes <- function() {
  paste(
    "Good to know: on this computer, PDFs use Arial and Times New Roman instead of the app's fonts.",
    "They have the same letter widths, so the layout is the same; only the letters look slightly different.",
    "For the app's fonts, export as SVG."
  )
}

text_batch_unknown <- function(features) {
  sprintf(
    "%s not in the data, so no file was made for %s: %s.",
    count_text(length(features), "feature"), if (length(features) == 1) "it" else "them",
    format_examples(paste0("\"", features, "\""), 5)
  )
}

text_batch_no_features <- function() {
  "Please choose at least one feature for the figures."
}

text_export_failed <- function(details) {
  sprintf("The file could not be made. (Details: %s)", details)
}

# ---- help next to the controls ----------------------------------------------------

text_export_size <- function(style) {
  size <- export_size_px(style)
  mm <- sprintf("%s x %s mm", format(style$width_mm), format(style$height_mm))
  if (style$export_format %in% c("png", "tiff")) {
    sprintf("%s at %s dpi: %s x %s pixels.", mm, format(style$dpi), format_count(size[1]), format_count(size[2]))
  } else {
    sprintf(
      "%s. Text and shapes stay sharp at any zoom; the image inside has the pixels of %s dpi.",
      mm, format(style$dpi)
    )
  }
}

text_export_help <- function() {
  paste(
    "The file shows the whole image, or the crop, at the size above,",
    "drawn again from the full uploaded image."
  )
}

text_file_name_label <- function(format) {
  sprintf("File name (.%s is added)", export_formats()[[format]])
}

text_zip_name_label <- function() {
  "Zip file name (.zip is added)"
}

text_download_busy_figure <- function() {
  "Making the figure. It downloads when it is ready, no need to click again."
}

text_download_busy_zip <- function() {
  "Making the figures. The zip downloads when it is ready, no need to click again."
}

text_batch_help <- function() {
  paste(
    "One file per feature, with the same style, as one zip file. Each number feature uses its own",
    "color range (as set under \"Colors\", or the range of its values)."
  )
}
