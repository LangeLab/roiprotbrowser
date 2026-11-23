#' The feature table: one row per feature, with its metadata
#'
#' What the feature table in the app's right sidebar shows (#21): one row
#' per feature, with its name ("Feature"), the columns of the feature
#' metadata table, as uploaded, and for a Spectronaut report its gene and
#' protein group as in the report (last, so the uploaded results are seen
#' first in the narrow sidebar). QuPath measurements are left out, unless
#' all features are measurements. Nothing is computed.
#'
#' An uploaded column with the name of one of the table's own columns
#' (e.g. "Gene") gets " (your table)" added. Shown at first: every column
#' but the metadata table's ID column and those renamed, since they repeat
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
  names(values)[clash] <- paste(uploaded[clash], "(your table)")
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

#' The columns to show, in the table's order, with the table's own first
#'
#' @param ft From `feature_table()`.
#' @param picked The columns picked, or `NULL` for those shown at first.
#' @noRd
feature_table_columns <- function(ft, picked = NULL) {
  picked <- picked %||% ft$shown
  names(ft$table)[names(ft$table) %in% c("Feature", picked)]
}
