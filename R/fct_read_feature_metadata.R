#' Read a feature metadata table
#'
#' Reads a table of results from the user's own analysis, one row per
#' feature (e.g. a protein's p-value, fold change or pathway), to filter
#' the features by. Commas, semicolons (also with decimal commas) and tabs
#' are found on their own; empty cells and `NA` are missing values. Each
#' column is a number or a text column. Nothing is computed: the values are
#' kept as they are.
#'
#' The table is linked to the features in [build_dataset()] (its
#' `metadata` argument): the column with the feature IDs is found there,
#' as the one that matches the most features (see
#' `match_feature_metadata()`).
#'
#' @param path Table file (CSV or TSV).
#' @inheritParams read_image
#'
#' @return A list with `table` (a data frame; number columns are numeric,
#'   text columns are text), `column_types` (a named character vector,
#'   "number" or "text" for each column) and `messages` (a data frame with
#'   columns `level` and `text`). If the file cannot be used, the function
#'   stops with a plain-language message.
#' @export
read_feature_metadata <- function(path, limits = upload_limits()) {
  check_upload_size(path, "metadata", limits)
  messages <- new_messages()
  table <- tryCatch(
    withCallingHandlers(
      data.table::fread(
        path,
        header = TRUE, na.strings = c("", "NA"), encoding = "UTF-8",
        integer64 = "double", data.table = FALSE, showProgress = FALSE
      ),
      warning = function(w) {
        messages <<- add_message(messages, "warning", fread_warning_text(conditionMessage(w)))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) stop_problem(text_metadata_unreadable())
  )
  if (ncol(table) < 2) stop_problem(text_metadata_too_few_columns())
  if (nrow(table) == 0) stop_problem(text_metadata_no_rows())

  repeated <- unique(names(table)[duplicated(names(table))])
  if (length(repeated) > 0) {
    names(table) <- make.unique(names(table))
    messages <- add_message(messages, "note", text_metadata_same_names(repeated))
  }

  is_number <- vapply(table, is.numeric, logical(1))
  table[!is_number] <- lapply(table[!is_number], as.character)
  column_types <- stats::setNames(ifelse(is_number, "number", "text"), names(table))
  list(table = table, column_types = column_types, messages = messages)
}

#' What the features can be matched by, in the order preferred on a tie
#' @noRd
metadata_match_kinds <- c("name", "groups", "genes", "names")

#' Link a feature metadata table to the features
#'
#' The table's ID column is found on its own: the column, and what it is
#' matched by, that matches the most different rows (then the most
#' features). Features are matched by their name, or, for a Spectronaut
#' report, also by their gene (`PG.Genes`), protein group
#' (`PG.ProteinGroups`) or protein name (`PG.ProteinNames`), each as in
#' the report or its first entry (e.g. "Vim" for "Vim;Vim2"). So a table
#' keyed by gene works whichever names the features have, and a peptide or
#' precursor gets the row of its protein group. Spaces at the start or end
#' and upper and lower case are ignored. A row whose ID is in the table
#' more than once is used once, the first.
#'
#' @param metadata The result of [read_feature_metadata()].
#' @param features The dataset's feature names.
#' @param table The feature table part (after
#'   `name_spectronaut_features()`), or `NULL`.
#' @param measurements The features that are QuPath measurements.
#' @param id_column The metadata table's ID column, chosen by hand; `NULL`
#'   finds it.
#'
#' @return A list with
#'   * `values`: a data frame, one row per feature (in the order of
#'     `features`, which are its row names), with the table's columns;
#'     empty for a feature without a row;
#'   * `column_types`: "number" or "text" for each column;
#'   * `id_column`: the ID column (`NA` if the table has none that can
#'     hold IDs);
#'   * `by`: what it is matched by: "name", "genes", "groups" or "names";
#'   * `status`: "found", "set by hand" or "no column";
#'   * `options`: one row per column tried: `column`, `by`, `rows_matched`
#'     (different rows), `features_matched`;
#'   * `rows_without_feature`, `duplicate_ids`: IDs from the table;
#'     `case_ignored`: the features matched only when case is ignored;
#'     `features_without_row`: features without a row (QuPath measurements
#'     left out, unless all features are);
#'   * `proteins`: for a Spectronaut report, each feature's `genes` and
#'     `groups` as in the report (`NA` for a QuPath measurement), one row
#'     per feature; otherwise `NULL`;
#'   * `messages`.
#' @noRd
match_feature_metadata <- function(metadata, features, table = NULL, measurements = character(), id_column = NULL) {
  tab <- metadata$table
  if (!is.null(id_column) && !(length(id_column) == 1 && id_column %in% names(tab))) {
    stop_problem(text_metadata_bad_column(id_column[1]))
  }
  n <- length(features)
  alternatives <- metadata_feature_ids(features, table)
  columns <- if (is.null(id_column)) metadata_candidate_columns(tab, features) else id_column

  options <- do.call(rbind, c(
    list(data.frame(column = character(), by = character(), rows_matched = integer(), features_matched = integer())),
    lapply(columns, function(column) {
      scores <- do.call(rbind, lapply(names(alternatives), function(by) {
        m <- metadata_rows(tab[[column]], alternatives[[by]])
        data.frame(
          column = column, by = by,
          rows_matched = length(unique(m$row[!is.na(m$row)])), features_matched = sum(!is.na(m$row))
        )
      }))
      scores[order(-scores$rows_matched, -scores$features_matched, match(scores$by, metadata_match_kinds))[1], ]
    })
  ))
  rownames(options) <- NULL

  messages <- new_messages()
  result <- list(
    values = NULL, column_types = metadata$column_types, id_column = NA_character_, by = NA_character_,
    status = "no column", options = options, rows_without_feature = character(), duplicate_ids = character(),
    case_ignored = character(), features_without_row = character(),
    proteins = metadata_proteins(features, table)
  )
  if (nrow(options) == 0) {
    result$values <- metadata_values(tab, rep(NA_integer_, n), features)
    result$features_without_row <- features
    result$messages <- new_messages("warning", text_metadata_no_column())
    return(result)
  }

  best <- options[order(-options$rows_matched, -options$features_matched, seq_len(nrow(options)))[1], ]
  by_hand <- !is.null(id_column)
  m <- metadata_rows(tab[[best$column]], alternatives[[best$by]])
  row <- m$row
  ids <- trim_id(tab[[best$column]])
  keys <- tolower(ids)

  # QuPath measurements are left out of the counts, unless all features are
  counted <- if (all(features %in% measurements)) features else setdiff(features, measurements)
  level <- if (identical(table$format, "spectronaut")) table$quantities[[table$quantity]]$level
  messages <- add_message(messages, "note", text_metadata_chosen(
    best$column, best$by, sum(!is.na(row) & features %in% counted), length(counted), by_hand, level %||% "protein"
  ))
  if (best$rows_matched == 0) messages <- add_message(messages, "warning", text_metadata_none_matched(best$column))

  matched_keys <- unique(keys[row[!is.na(row)]])
  duplicate <- !is.na(keys) & duplicated(keys) & keys %in% matched_keys
  result$duplicate_ids <- unique(ids[duplicate])
  if (length(result$duplicate_ids) > 0) {
    messages <- add_message(messages, "note", text_metadata_duplicate_ids(result$duplicate_ids))
  }
  case_ignored <- !is.na(row) & ids[row] != m$text
  case_ignored[is.na(case_ignored)] <- FALSE
  result$case_ignored <- features[case_ignored]
  if (any(case_ignored)) {
    messages <- add_message(messages, "note", text_metadata_case_ignored(
      sum(case_ignored), ids[row[case_ignored]][1], m$text[case_ignored][1]
    ))
  }
  unused <- !seq_along(ids) %in% row & !duplicate
  result$rows_without_feature <- as.character(ids[unused] %|NA|% "no ID")
  if (any(unused)) {
    messages <- add_message(messages, "note", text_metadata_rows_without_feature(result$rows_without_feature))
  }
  result$features_without_row <- intersect(features[is.na(row)], counted)
  if (length(result$features_without_row) > 0 && best$rows_matched > 0) {
    messages <- add_message(messages, "note", text_metadata_features_without_row(
      length(result$features_without_row), length(counted)
    ))
  }

  result$values <- metadata_values(tab, row, features)
  result$id_column <- best$column
  result$by <- best$by
  result$status <- if (by_hand) "set by hand" else "found"
  result$messages <- messages
  result
}

#' The IDs each feature can be matched by
#'
#' @return A named list, by what the features are matched by (see
#'   `metadata_match_kinds`): for each, a list of alternatives, each one ID
#'   per feature (`NA` for none), tried in turn. Kinds no feature has are
#'   left out.
#' @noRd
metadata_feature_ids <- function(features, table = NULL) {
  ids <- list(name = list(features))
  if (identical(table$format, "spectronaut")) {
    at <- match(features, setdiff(names(table$table), table$id_column))
    first <- function(x) trim_id(sub(";.*$", "", x))
    for (by in c("groups", "genes", "names")) {
      full <- trim_id(table$proteins[[by]])[at]
      if (all(is.na(full))) next
      ids[[by]] <- list(full, first(full))
    }
  }
  ids
}

#' Each feature's gene and protein group, as in a Spectronaut report
#' @noRd
metadata_proteins <- function(features, table = NULL) {
  if (!identical(table$format, "spectronaut")) return(NULL)
  at <- match(features, setdiff(names(table$table), table$id_column))
  data.frame(
    genes = trim_id(table$proteins$genes)[at], groups = trim_id(table$proteins$groups)[at], row.names = features
  )
}

#' Metadata columns that can hold feature IDs: text columns, and number
#' columns only when some feature names look like numbers
#' @noRd
metadata_candidate_columns <- function(tab, features) {
  is_text <- vapply(tab, is.character, logical(1))
  if (any(grepl("^[-+]?[0-9.]+([eE][-+]?[0-9]+)?$", features))) {
    is_text <- is_text | vapply(tab, is.numeric, logical(1))
  }
  names(tab)[is_text]
}

#' The metadata row of each feature
#'
#' @param table_ids The ID column's values.
#' @param alternatives IDs per feature, tried in turn (see
#'   `metadata_feature_ids()`).
#' @return A list: `row` (the first row with the feature's ID, `NA` for
#'   none) and `text` (the feature's ID that matched, as written).
#' @noRd
metadata_rows <- function(table_ids, alternatives) {
  keys <- id_key(table_ids)
  n <- length(alternatives[[1]])
  row <- rep(NA_integer_, n)
  text <- rep(NA_character_, n)
  for (alt in alternatives) {
    missing <- is.na(row)
    found <- match(tolower(alt[missing]), keys, incomparables = NA)
    row[missing] <- found
    text[missing] <- ifelse(is.na(found), NA_character_, alt[missing])
  }
  list(row = row, text = text)
}

#' The metadata table's rows, one per feature (empty for none)
#' @noRd
metadata_values <- function(tab, row, features) {
  values <- tab[row, , drop = FALSE]
  rownames(values) <- features
  values
}
