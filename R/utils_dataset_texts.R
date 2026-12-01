#' Message texts for building the dataset
#'
#' All texts that `build_dataset()` and its helpers show, in one place, so
#' the wording can be checked and changed together. Each function returns
#' one text. The tone: calm and plain; say what happened and what (if
#' anything) to do.
#'
#' @name dataset_texts
#' @noRd
NULL

#' "annotation name" or "annotation class"
#' @noRd
id_source_label <- function(source) {
  c(name = "annotation name", class = "annotation class")[[source]]
}

# ---- ROI ID ------------------------------------------------------------------

text_id_chosen <- function(source, column, n_matched, n_rois, by_hand, class_same) {
  sprintf(
    "ROI ID %s from %s%s: %s of %s matched the feature data column \"%s\".",
    if (by_hand) "set by hand: taken" else "taken",
    id_source_label(source),
    if (class_same) " (the class is the same)" else "",
    format_count(n_matched), count_text(n_rois, "ROI"), column
  )
}

text_id_spatialdata <- function(key, n_matched, n_rois) {
  sprintf(
    "ROI ID from the SpatialData file: %s of %s have a row in the table (column \"%s\").",
    format_count(n_matched), count_text(n_rois, "ROI"), key
  )
}

text_id_spatialdata_none <- function(key) {
  sprintf(
    paste(
      "None of the ROI shapes' IDs are in the table's column \"%s\".",
      "Please check that the table belongs to these ROI shapes."
    ),
    key
  )
}

text_id_none_matched <- function(column) {
  sprintf(paste(
    "None of the ROI IDs match the feature data column \"%s\". Please check the choice,",
    "or that the feature data belongs to this ROI file."
  ), column)
}

#' A choice made by hand that matches only some of the ROIs: the app
#' takes it and says so, instead of asking again (none matched has its own
#' text above)
#' @noRd
text_id_few_matched <- function(column, n_matched, n_rois) {
  sprintf(paste(
    "Only %s of %s have a row in the feature data column \"%s\". Please check the column,",
    "and whether the ROI ID is the annotation name or the annotation class."
  ), format_count(n_matched), count_text(n_rois, "ROI"), column)
}

text_id_in_samples <- function(source, n_matched, n_rois, by_hand, class_same) {
  sprintf(
    "ROI ID %s from %s%s: %s of %s found in the sample names of the Spectronaut report.",
    if (by_hand) "set by hand: taken" else "taken",
    id_source_label(source),
    if (class_same) " (the class is the same)" else "",
    format_count(n_matched), count_text(n_rois, "ROI")
  )
}

text_id_none_in_samples <- function(source) {
  sprintf(paste(
    "None of the ROIs' %ss are part of the sample names in the Spectronaut report.",
    "Please check the choice, or that the report belongs to this ROI file."
  ), id_source_label(source))
}

#' A choice made by hand, for a Spectronaut report (see
#' `text_id_few_matched()`)
#' @noRd
text_id_few_in_samples <- function(source, n_matched, n_rois) {
  sprintf(paste(
    "Only %s of %s have their %s in the sample names of the Spectronaut report.",
    "Please check the choice, or that the report belongs to this ROI file."
  ), format_count(n_matched), count_text(n_rois, "ROI"), id_source_label(source))
}

text_id_no_table <- function(source, by_hand) {
  sprintf(
    "ROI ID %s from %s (there is no feature data to match it with).",
    if (by_hand) "set by hand: taken" else "taken", id_source_label(source)
  )
}

text_id_tie <- function(n_matched, n_rois) {
  sprintf(paste(
    "The ROI ID could be the annotation name or the annotation class: both match",
    "the feature data equally well (%s of %s). Please choose which one to use."
  ), format_count(n_matched), count_text(n_rois, "ROI"))
}

text_id_poor <- function(n_matched, n_rois) {
  sprintf(paste(
    "The ROI IDs do not match the feature data well: at best %s of %s have a row in it.",
    "Please choose where the ROI ID is, or check that the feature data belongs to",
    "this ROI file."
  ), format_count(n_matched), count_text(n_rois, "ROI"))
}

text_id_bad_source <- function() {
  "The ROI ID can only come from the annotation name or the annotation class."
}

text_id_bad_column <- function(column) {
  sprintf("The feature data has no column \"%s\". Please choose another column for the ROI ID.", column)
}

# ---- matching ROIs and table rows ---------------------------------------------

text_no_id <- function(n, source) {
  sprintf(
    "%s no %s, so %s no ROI ID (e.g. a tissue outline). %s drawn without values, and can be hidden.",
    if (n == 1) "1 annotation has" else paste(format_count(n), "annotations have"),
    id_source_label(source), if (n == 1) "it has" else "they have",
    if (n == 1) "It is" else "They are"
  )
}

text_rois_without_row <- function(ids) {
  n <- length(ids)
  sprintf(
    "%s no row in the table (%s). %s drawn without values.",
    if (n == 1) "1 ROI has" else paste(format_count(n), "ROIs have"),
    format_examples(ids), if (n == 1) "It is" else "They are"
  )
}

text_rows_without_roi <- function(ids) {
  n <- length(ids)
  sprintf(
    "%s no ROI (%s). %s left out of the figure.",
    if (n == 1) "1 table row has" else paste(format_count(n), "table rows have"),
    format_examples(ids), if (n == 1) "It is" else "They are"
  )
}

text_case_ignored <- function(roi_ids, table_ids) {
  n <- length(roi_ids)
  sprintf(paste(
    "%s the table only when upper and lower case are ignored (e.g. %s and %s).",
    "Please check that they are the same ROIs."
  ),
  if (n == 1) "1 ROI ID matches" else paste(format_count(n), "ROI IDs match"),
  roi_ids[1], table_ids[1]
  )
}

text_duplicate_roi_ids <- function(ids) {
  sprintf(paste(
    "Some ROIs share the same ID (%s; upper and lower case are ignored).",
    "Each ROI should have its own ID: please rename them in QuPath."
  ), format_examples(ids))
}

text_duplicate_table_ids <- function(ids) {
  sprintf(paste(
    "The table has more than one row for some ROI IDs (%s; upper and lower case",
    "are ignored). The first row is used; please check the table."
  ), format_examples(ids))
}

text_measurements_renamed <- function(old, new) {
  sprintf(paste(
    "A feature data column has the same name as a QuPath measurement (%s), so a number",
    "was added to the measurement's name (e.g. %s)."
  ), format_examples(old), new[1])
}

text_part_missing <- function(field) {
  what <- c(
    image = "the image", rois = "the ROI file", images = "the QuPath project file",
    table = "the feature data", spatialdata = "the SpatialData file"
  )[[field]]
  sprintf("Something went wrong with %s. Please upload it again.", what)
}

text_no_features <- function() {
  paste(
    "There are no features to show yet. Please add feature data, or export",
    "the ROIs from QuPath with their measurements."
  )
}

# ---- Spectronaut report ---------------------------------------------------------

#' What was read from a Spectronaut report, e.g. "Spectronaut precursor
#' report: 4,521 proteins (PG.Quantity) in 24 samples. ..."
#'
#' @param report_level What the report is of: "protein", "peptide",
#'   "precursor" or "PTM".
#' @param n_features,level The features shown, and their level.
#' @param quantity The quantity shown, said only when the report has more
#'   than one (otherwise `NULL`).
#' @noRd
text_spectronaut_read <- function(report_level, n_features, level, n_samples, unused, quantity = NULL) {
  sprintf(
    "Spectronaut %s report: %s%s in %s. Each sample is linked to the ROI whose name is part of the sample's name.%s",
    report_level, count_text(n_features, level), if (is.null(quantity)) "" else sprintf(" (%s)", quantity),
    count_text(n_samples, "sample"),
    if (length(unused) == 0) "" else sprintf(
      " %s not used (%s).",
      if (length(unused) == 1) "1 column is" else paste(format_count(length(unused)), "columns are"),
      format_examples(unused)
    )
  )
}

#' "a", "a and b", "a, b and c"
#' @noRd
and_list <- function(x) {
  if (length(x) <= 1) return(paste(x, collapse = ""))
  paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
}

text_spectronaut_unreadable <- function() {
  paste(
    "This Spectronaut report could not be read. Please export it again as a",
    "tab-separated text file."
  )
}

text_spectronaut_not_report <- function() {
  paste(
    "This is not a Spectronaut report the app can read: it needs a PG.ProteinGroups column",
    "(or PTM.ProteinId, in a PTM report) and quantity columns, either one per sample",
    "(e.g. \"[1] run_1.d.PG.Quantity\") or an R.FileName column with e.g. PG.Quantity,",
    "EG.TotalQuantity or PTM.Quantity."
  )
}

#' The modifications of a PTM report's sites, most sites first, e.g.
#' "Sites in the report: 2,582 Phospho (STY) and 63 Oxidation (M)."
#' @param modification Each site's `PTM.ModificationTitle`.
#' @noRd
text_spectronaut_modifications <- function(modification) {
  counts <- sort(table(modification), decreasing = TRUE)
  sprintf("Sites in the report: %s.", and_list(paste(format_count(as.integer(counts)), names(counts))))
}

#' The quantities of a report, when it has several
#' @param choices From `spectronaut_quantity_choices()`.
#' @noRd
text_spectronaut_quantities <- function(choices) {
  levels <- tolower(sub(":.*$", "", names(choices)))
  sprintf(
    "The report has %s: %s. Choose the one that colors the ROIs with Quantity, below your files.",
    paste(format_count(length(choices)), if (length(choices) == 1) "quantity" else "quantities"),
    and_list(sprintf("%s for %s", unname(choices), levels))
  )
}

text_spectronaut_no_proteins <- function() {
  "The Spectronaut report has column names but no proteins. Please export it again."
}

text_spectronaut_not_number <- function(n, quantities = "PG.Quantity") {
  sprintf(
    "%s in the %s columns %s not a number, so %s read as missing.",
    count_text(n, "value"), and_list(quantities), if (n == 1) "is" else "are", if (n == 1) "it is" else "they are"
  )
}

text_spectronaut_no_group <- function(n) {
  sprintf(
    "%s no protein group ID, so %s left out.",
    if (n == 1) "1 row of the report has" else paste(format_count(n), "rows of the report have"),
    if (n == 1) "it is" else "they are"
  )
}

text_sample_several_rois <- function(samples) {
  n <- length(samples)
  sprintf(paste(
    "%s the names of more than one ROI (%s), so %s not linked to an ROI.",
    "Please check the ROI names in QuPath."
  ),
  if (n == 1) "1 sample name has" else paste(format_count(n), "sample names have"),
  format_examples(samples), if (n == 1) "it is" else "they are"
  )
}

#' @param pseudo_count The number added before the log2; with one, the
#'   values that have no log2 are those of minus it or less.
#' @noRd
text_log2_not_positive <- function(n, pseudo_count = 0) {
  if (pseudo_count > 0) {
    return(sprintf(
      "%s %s or less, so with the pseudo count of %s %s no log2 value and %s shown as missing.",
      if (n == 1) "1 value is" else paste(format_count(n), "values are"), format(-pseudo_count),
      format(pseudo_count), if (n == 1) "it has" else "they have", if (n == 1) "is" else "are"
    ))
  }
  sprintf(
    "%s 0 or less, so %s no log2 value and %s shown as missing.",
    if (n == 1) "1 value is" else paste(format_count(n), "values are"),
    if (n == 1) "it has" else "they have", if (n == 1) "is" else "are"
  )
}

text_pseudo_count_bad <- function() {
  "The pseudo count needs to be a number of 0 or more."
}

# ---- number or category -------------------------------------------------------

text_type_bad <- function() {
  "A column can only be set to \"number\" or \"category\"."
}

text_type_unknown_column <- function(columns) {
  sprintf(
    "%s not in the data, so %s type was not changed (%s).",
    if (length(columns) == 1) "1 column is" else paste(length(columns), "columns are"),
    if (length(columns) == 1) "its" else "their",
    format_examples(columns)
  )
}

text_type_not_number <- function(column, examples) {
  sprintf(
    "The column \"%s\" has values that are not numbers (e.g. %s), so it stays a category.",
    column, format_examples(examples, 2, more = FALSE)
  )
}

# ---- image scale ---------------------------------------------------------------

text_scale_from_project <- function(factor, pixel_um) {
  sprintf(
    "Image scale from the QuPath project file: the image is %s\u00d7 smaller than the full-size image%s.",
    format_factor(factor),
    if (is.na(pixel_um)) "" else sprintf(", so one image pixel is %s \u00b5m", format_um(pixel_um))
  )
}

text_scale_typed <- function(factor, pixel_um) {
  sprintf(
    "Image scale typed by hand: the image is %s\u00d7 smaller than the full-size image%s.",
    format_factor(factor),
    if (is.na(pixel_um)) {
      ". Without the pixel size there is no scale bar"
    } else {
      sprintf(", so one image pixel is %s \u00b5m", format_um(pixel_um))
    }
  )
}

text_scale_spatialdata <- function(factor, pixel_um, typed, unit) {
  size <- if (factor == 1) {
    "the image is shown at its full size"
  } else {
    sprintf("the image is %s\u00d7 smaller than the full-size image", format_factor(factor))
  }
  pixel <- if (is.na(pixel_um)) {
    sprintf(
      paste(
        ". The file does not give the pixel size (its unit is \"%s\"), so there is no scale bar;",
        "type the pixel size to show one"
      ),
      if (is.na(unit)) "not set" else unit
    )
  } else if (typed) {
    sprintf("; pixel size typed by hand, so one image pixel is %s \u00b5m", format_um(pixel_um))
  } else {
    sprintf(", so one image pixel is %s \u00b5m", format_um(pixel_um))
  }
  paste0("Image scale from the SpatialData file: ", size, pixel, ".")
}

text_scale_no_project <- function() {
  paste(
    "Without a QuPath project file the image scale is not known. Please type the",
    "downsample factor you used in QuPath's export: click \"Type the downsample factor",
    "and pixel size\", under the QuPath project file."
  )
}

#' The link that opens and closes the scale fields, with a thin chevron
#' like the style sections' (drawn in CSS): right when closed, down when open
#' @noRd
text_scale_link <- function(open, spatialdata = FALSE) {
  tagList(
    tags$span(class = paste("roiprot-scale-arrow", if (open) "is-open"), `aria-hidden` = "true"),
    if (spatialdata) "Type the pixel size" else "Type the downsample factor and pixel size"
  )
}

text_image_name_label <- function(spatialdata = FALSE) {
  if (spatialdata) "Image in the SpatialData file" else "Image in the QuPath project"
}

text_downscale_label <- function() "Downsample factor used in QuPath's export"

text_pixel_size_label <- function() "Pixel size of the full-size image (\u00b5m, optional, for the scale bar)"

text_scale_fields_help <- function() {
  "Needed when there is no QuPath project file, or when it does not give the image scale."
}

text_scale_image_not_in_project <- function(image_name) {
  sprintf(
    "The QuPath project file has no image called \"%s\". Please pick one from the list.",
    image_name
  )
}

text_scale_does_not_fit <- function(factor_x, factor_y) {
  sprintf(paste(
    "The image does not have the same shape as the full-size image in the QuPath",
    "project: it is %s\u00d7 smaller in width but %s\u00d7 in height. The image may be",
    "cropped (e.g. only a selected region was exported), or it may belong to another",
    "project image. The ROIs are not drawn, so they are never shown in the wrong place.",
    "Please export the whole image again, or pick the right project image."
  ), format_factor(factor_x), format_factor(factor_y))
}

text_scale_larger <- function() {
  paste(
    "The image is larger than the full-size image in the QuPath project, so it",
    "probably belongs to another project image. Please pick the right one."
  )
}

text_scale_bad_number <- function(what) {
  sprintf("The %s must be a number greater than 0.", what)
}

text_rois_outside <- function(ids, spatialdata = FALSE) {
  n <- length(ids)
  sprintf(paste(
    "%s partly outside the image (%s). The image may be cropped, or the",
    if (spatialdata) "file's transforms may be wrong." else "downsample factor may be wrong."
  ),
  if (n == 1) "1 ROI lies" else paste(format_count(n), "ROIs lie"),
  format_examples(ids)
  )
}

#' A downsample factor for messages: "4", "3.5"
#' @noRd
format_factor <- function(x) {
  format(round(x, 2), nsmall = 0, trim = TRUE)
}

#' A length in micrometres for messages: "0.9", "4.5", "0.225"
#' @noRd
format_um <- function(x) {
  format(signif(x, 3), trim = TRUE, scientific = FALSE)
}
