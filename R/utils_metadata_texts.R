#' Message texts for the feature metadata table
#'
#' All texts that `read_feature_metadata()` and `match_feature_metadata()`
#' show, in one place. The tone: calm and plain; say what happened and
#' what (if anything) to do.
#'
#' @name metadata_texts
#' @noRd
NULL

#' What the features were matched by, in words
#' @noRd
metadata_by_label <- function(by) {
  c(
    name = "feature name", genes = "gene (PG.Genes)", groups = "protein group (PG.ProteinGroups)",
    names = "protein name (PG.ProteinNames)"
  )[[by]]
}

# ---- in the app -----------------------------------------------------------------

text_metadata_label <- function() {
  "Feature metadata (optional: CSV or TSV, one row per feature, e.g. p-values)"
}

text_metadata_column_label <- function() {
  "Metadata column with the feature names"
}

text_feature_table_title <- function() {
  "Filter features"
}

text_feature_table_empty <- function() {
  paste(
    "To see your features here, upload a feature metadata table under \"Your files\": one row",
    "per feature, with results of your own analysis (e.g. p-values). Then sort and search the",
    "features, and click one to show it on the map."
  )
}

text_filter_label <- function() {
  "Filter by"
}

text_filter_needs_number <- function() {
  "Please type a number for this condition."
}

text_filter_needs_values <- function() {
  "Please pick at least one value to keep."
}

text_filter_count <- function(n, n_features) {
  sprintf("%s of %s pass the filter.", format_count(n), count_text(n_features, "feature"))
}

text_filter_shown_outside <- function(feature) {
  sprintf(
    "The feature on the map, %s, does not pass the filter. It stays shown until you pick another.",
    feature
  )
}

text_add_to_batch_label <- function() {
  "Add the filtered features to the batch export"
}

text_added_to_batch <- function(n) {
  paste0(
    sprintf(
      "%s in the batch export, under Export (\"Download as zip\" makes one figure each).",
      if (n == 1) "The filtered feature is" else sprintf("The %s filtered features are", format_count(n))
    ),
    if (n > 50) " With this many figures, the zip can take several minutes." else ""
  )
}

text_download_table_label <- function() {
  "Download table (CSV, the rows as shown, all columns)"
}

# ---- reading and matching ----------------------------------------------------------

text_metadata_unreadable <- function() {
  paste(
    "This feature metadata table could not be read. Please save it as CSV or as a",
    "tab-separated text file, with one row per feature."
  )
}

text_metadata_too_few_columns <- function() {
  paste(
    "The feature metadata table needs one column with the feature names (e.g. genes or",
    "protein groups) and at least one more column (e.g. p-values). Please check that it",
    "is a CSV or tab-separated file with one row per feature."
  )
}

text_metadata_no_rows <- function() {
  "The feature metadata table has column names but no rows. Please check that it has one row per feature."
}

text_metadata_same_names <- function(repeated) {
  sprintf(
    paste(
      "Some columns of the feature metadata table have exactly the same name (%s), so a",
      "number was added to tell them apart (e.g. %s)."
    ),
    format_examples(repeated), paste0(repeated[1], ".1")
  )
}

text_metadata_chosen <- function(column, by, n_matched, n_features, by_hand, level = "protein") {
  sprintf(
    "Feature metadata: %s\"%s\" matched %s of %s, by %s.%s",
    if (by_hand) "the column set by hand, " else "the column ",
    column, format_count(n_matched), count_text(n_features, "feature"), metadata_by_label(by),
    if (by != "name" && level %in% c("peptide", "precursor", "site")) {
      sprintf(" Each %s gets the row of its %s.", level, if (level == "site") "protein" else "protein group")
    } else {
      ""
    }
  )
}

text_metadata_none_matched <- function(column) {
  sprintf(
    paste(
      "None of the feature metadata table's rows match a feature (column \"%s\").",
      "Please choose another column with the feature names, or check that the table",
      "belongs to this feature table."
    ),
    column
  )
}

text_metadata_no_column <- function() {
  paste(
    "The feature metadata table has no text column that could hold the feature names",
    "(e.g. genes or protein groups), so it is not linked to the features. Please check",
    "that it has one."
  )
}

text_metadata_bad_column <- function(column) {
  sprintf(
    "The feature metadata table has no column \"%s\". Please choose another column with the feature names.",
    column
  )
}

text_metadata_duplicate_ids <- function(ids) {
  n <- length(ids)
  sprintf(
    "%s in the feature metadata table more than once (%s). The first row is used.",
    if (n == 1) "1 ID is" else paste(format_count(n), "IDs are"), format_examples(ids)
  )
}

text_metadata_case_ignored <- function(n, table_id, feature_id) {
  sprintf(
    "%s only when upper and lower case are ignored (e.g. %s and %s).",
    if (n == 1) "1 feature matches the feature metadata table" else
      paste(format_count(n), "features match the feature metadata table"),
    table_id, feature_id
  )
}

text_metadata_rows_without_feature <- function(ids) {
  n <- length(ids)
  sprintf(
    "%s no feature (%s). %s left out.",
    if (n == 1) "1 feature metadata row matches" else paste(format_count(n), "feature metadata rows match"),
    format_examples(ids), if (n == 1) "It is" else "They are"
  )
}

text_metadata_features_without_row <- function(n, n_features) {
  sprintf(
    "%s of %s %s no row in the feature metadata table, so %s metadata is empty.",
    format_count(n), count_text(n_features, "feature"), if (n == 1) "has" else "have",
    if (n == 1) "its" else "their"
  )
}
