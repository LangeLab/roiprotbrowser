#' The Filter features table: one row per feature, with its metadata
#'
#' What the Filter features table in the app's right sidebar shows (#21): one row
#' per feature, with its name ("Feature"), the columns of the feature
#' metadata, as uploaded, and for a Spectronaut report its gene and
#' protein group as in the report (last, so the uploaded results are seen
#' first in the narrow sidebar). QuPath measurements are left out, unless
#' all features are measurements. Nothing is computed.
#'
#' An uploaded column with the name of one of the table's own columns
#' (e.g. "Gene") gets " (feature metadata)" added. Shown at first: every column
#' but the feature metadata's ID column and those renamed, since they repeat
#' what the table's own columns show.
#'
#' @param dataset A dataset from [build_dataset()].
#' @return `NULL` without feature metadata; otherwise a list: `table` (a
#'   data frame, its rows in the features' order), `features` (the feature
#'   of each row), `types` ("number" or "text" per column), `own` (the
#'   table's own columns; "Feature" is always shown, first) and `shown`
#'   (the columns shown at first).
#' @noRd
feature_table <- function(dataset) {
  m <- dataset$metadata
  if (is.null(m)) return(NULL)
  all <- rownames(m$values)
  features <- if (all(all %in% dataset$measurements)) all else setdiff(all, dataset$measurements)
  rows <- match(features, all)

  own <- data.frame(Feature = features, check.names = FALSE)
  if (!is.null(m$proteins)) {
    own$Gene <- m$proteins$genes[rows]
    own$`Protein group` <- m$proteins$groups[rows]
  }
  values <- m$values[rows, , drop = FALSE]
  uploaded <- names(values)
  clash <- uploaded %in% names(own)
  names(values)[clash] <- paste(uploaded[clash], "(feature metadata)")
  table <- cbind(own["Feature"], values, own[setdiff(names(own), "Feature")])
  rownames(table) <- NULL

  types <- c(
    stats::setNames(rep("text", ncol(own)), names(own)),
    stats::setNames(unname(m$column_types[uploaded]), names(values))
  )[names(table)]
  hidden <- names(values)[clash | uploaded %in% m$id_column]
  list(
    table = table, features = features, types = types, own = names(own),
    shown = setdiff(names(table), hidden)
  )
}

#' The Filter features table's rows that pass the filter
#'
#' @param ft From `feature_table()`, or `NULL`.
#' @param pass From `filter_features()` (named by feature), or `NULL` for
#'   no filter.
#' @return `ft` with only the rows (and `features`) that pass.
#' @noRd
feature_table_filter <- function(ft, pass) {
  if (is.null(ft) || is.null(pass)) return(ft)
  keep <- unname(pass[ft$features])
  keep[is.na(keep)] <- FALSE
  ft$table <- ft$table[keep, , drop = FALSE]
  rownames(ft$table) <- NULL
  ft$features <- ft$features[keep]
  ft
}

#' The columns to show, in the table's order, with the table's own first
#'
#' @param ft From `feature_table()`.
#' @param picked The columns picked, or `NULL` for those shown at first.
#' @noRd
feature_table_columns <- function(ft, picked = NULL) {
  picked <- picked %||% ft$shown
  names(ft$table)[names(ft$table) %in% c("Feature", picked)]
}

#' Write the Filter features table as a CSV file (#21, "Download the filtered features")
#'
#' All columns, also those not shown, for the rows given, in that order
#' (the rows as shown on screen: filtered, searched and sorted). UTF-8 with
#' a byte order mark, so spreadsheet programs read letters such as "\u00b5";
#' empty cells for missing values; numbers with all their digits.
#'
#' @param ft From `feature_table()` (after `feature_table_filter()`).
#' @param rows The rows to write, in order (DT's `rows_all`); `NULL` for
#'   all, in the table's order.
#' @param file The file to write.
#' @noRd
write_feature_table <- function(ft, rows, file) {
  rows <- if (is.null(rows)) seq_len(nrow(ft$table)) else as.integer(rows)
  rows <- rows[!is.na(rows) & rows >= 1 & rows <= nrow(ft$table)]
  data.table::fwrite(ft$table[rows, , drop = FALSE], file, bom = TRUE, na = "")
  invisible(file)
}

#' The downloaded Filter features table's name, e.g. "roiprot-features-2026-11-23.csv"
#' @noRd
feature_table_file_name <- function(date = Sys.Date()) {
  sprintf("roiprot-features-%s.csv", format(date, "%Y-%m-%d"))
}

#' The kinds of filter condition: for a number column, below, above or
#' further from 0 than a value; for a text column, one of the values picked
#' @noRd
filter_ops <- function() {
  c("below" = "below", "above" = "above", "further from 0 than" = "further")
}

#' A filter condition on a metadata column
#'
#' @param column An uploaded column of the feature metadata.
#' @param op "below", "above" or "further" (a number column), or "is" (a
#'   text column).
#' @param value A number, or for "is" the values to keep.
#' @noRd
filter_condition <- function(column, op, value) {
  list(column = column, op = op, value = value)
}

#' The conditions that can be used with this feature metadata
#'
#' A condition is used when its column is in the table, its kind fits the
#' column (a number for "below", "above" and "further"; text for "is") and
#' it has a value (a number, or at least one value to keep).
#'
#' @param metadata The dataset's `metadata`, or `NULL`.
#' @param conditions A list of conditions (see `filter_condition()`).
#' @return The conditions that can be used.
#' @noRd
usable_conditions <- function(metadata, conditions) {
  if (is.null(metadata) || length(conditions) == 0) return(list())
  Filter(function(cond) {
    type <- metadata$column_types[cond$column %||% ""]
    if (length(type) != 1 || is.na(type)) return(FALSE)
    if (identical(cond$op, "is")) {
      return(type == "text" && is.character(cond$value) && length(cond$value) > 0)
    }
    type == "number" && isTRUE(cond$op %in% filter_ops()) &&
      is.numeric(cond$value) && length(cond$value) == 1 && is.finite(cond$value)
  }, conditions)
}

#' Which features pass the filter (#21)
#'
#' Every condition must hold. "below" and "above" are strict (< and >);
#' "further from 0 than" keeps both directions, e.g. a fold change above 1
#' or below -1. A feature without a value in a condition's column, and so a
#' feature without a row in the feature metadata, does not pass. Conditions
#' that cannot be used (see `usable_conditions()`) are left out. Nothing is
#' computed but these comparisons.
#'
#' @param metadata The dataset's `metadata`.
#' @param conditions A list of conditions (see `filter_condition()`).
#' @return A logical vector, one per row of `metadata$values` (per
#'   feature), named by feature; all `TRUE` without conditions.
#' @noRd
filter_features <- function(metadata, conditions) {
  values <- metadata$values
  pass <- stats::setNames(rep(TRUE, nrow(values)), rownames(values))
  for (cond in usable_conditions(metadata, conditions)) {
    v <- values[[cond$column]]
    ok <- switch(cond$op,
      below = v < cond$value,
      above = v > cond$value,
      further = abs(v) > abs(cond$value),
      is = !is.na(v) & v %in% cond$value
    )
    pass <- pass & !is.na(ok) & ok
  }
  pass
}

#' A filter condition in words, e.g. "p-value below 0.05", "Pathway is
#' Immune or Proteasome"
#' @noRd
condition_text <- function(cond) {
  if (identical(cond$op, "is")) {
    values <- cond$value
    shown <- if (length(values) > 3) c(values[1:3], sprintf("%s more", format_count(length(values) - 3))) else values
    words <- if (length(shown) == 1) shown else paste(paste(shown[-length(shown)], collapse = ", "), "or", shown[length(shown)])
    return(sprintf("%s is %s", cond$column, words))
  }
  op <- names(filter_ops())[filter_ops() == cond$op]
  sprintf("%s %s %s", cond$column, op, format(cond$value, scientific = FALSE, drop0trailing = TRUE, trim = TRUE))
}
