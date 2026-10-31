#' Find the ROI ID
#'
#' The ROI ID links each ROI to its row in the feature table. In QuPath it
#' can be the annotation name or the annotation class. This function tries
#' both, finds the table column that matches each one best, and takes the
#' option that matches the most different IDs. Spaces at the start or end
#' and upper and lower case are ignored when matching.
#'
#' It does not guess: when name and class match equally well, or neither
#' matches at least half of the ROIs, the status is "needs a choice". When
#' name and class are the same for every ROI, the name is taken. With no
#' table, the name is taken if names are unique, otherwise the class.
#'
#' @param rois ROI shapes from `read_rois()` (columns `name` and `class`).
#' @param table Feature table from `read_feature_table()`, or `NULL`.
#' @param id_source,id_column Choices made by hand: "name" or "class", and
#'   the table column with the ROI IDs. `NULL` lets the function find them.
#'
#' @return A list with `source` ("name", "class" or `NA`), `column` (the
#'   table column, or `NA`), `status` ("found", "set by hand", "no table" or
#'   "needs a choice"), `options` (one row per source: the best column and
#'   how many ROIs have an ID, how many different IDs and how many ROIs
#'   matched it; `NULL` with no table) and `messages`.
#' @noRd
find_roi_id <- function(rois, table = NULL, id_source = NULL, id_column = NULL) {
  sources <- c("name", "class")
  if (!is.null(id_source) && !(length(id_source) == 1 && id_source %in% sources)) {
    stop_problem(text_id_bad_source())
  }
  if (!is.null(id_column) &&
    !(length(id_column) == 1 && !is.null(table) && id_column %in% names(table))) {
    stop_problem(text_id_bad_column(id_column[1]))
  }
  by_hand <- !is.null(id_source) || !is.null(id_column)
  n_rois <- nrow(rois)

  if (is.null(table)) {
    source <- if (!is.null(id_source)) {
      id_source
    } else if (ids_unique(rois$name)) {
      "name"
    } else {
      "class"
    }
    return(roi_id_choice(
      source, NA_character_, if (by_hand) "set by hand" else "no table", NULL,
      new_messages("note", text_id_no_table(source, by_hand))
    ))
  }

  options <- do.call(rbind, lapply(sources, function(s) {
    id_option(s, rois[[s]], table, id_column)
  }))
  class_same <- is.null(id_source) && identical(id_key(rois$name), id_key(rois$class))
  candidates <- if (!is.null(id_source)) {
    options[options$source == id_source, ]
  } else if (class_same) {
    options[options$source == "name", ]
  } else {
    options
  }
  best <- candidates[which.max(candidates$ids_matched), ]

  if (is.null(id_source)) {
    if (best$rois_matched < id_match_share * n_rois) {
      return(roi_id_choice(
        NA_character_, NA_character_, "needs a choice", options,
        new_messages("warning", text_id_poor(best$rois_matched, n_rois))
      ))
    }
    if (nrow(candidates) == 2 && candidates$ids_matched[1] == candidates$ids_matched[2]) {
      return(roi_id_choice(
        NA_character_, NA_character_, "needs a choice", options,
        new_messages("warning", text_id_tie(best$rois_matched, n_rois))
      ))
    }
  }

  if (is.na(best$column)) stop_problem(text_id_bad_column(""))
  messages <- new_messages("note", text_id_chosen(
    best$source, best$column, best$rois_matched, n_rois, by_hand, class_same
  ))
  if (best$rois_matched == 0) {
    messages <- add_message(messages, "warning", text_id_none_matched(best$column))
  }
  roi_id_choice(
    best$source, best$column, if (by_hand) "set by hand" else "found", options, messages
  )
}

#' Share of ROIs that must match the table before an ID is taken on its own
#' @noRd
id_match_share <- 0.5

#' The result of `find_roi_id()`
#' @noRd
roi_id_choice <- function(source, column, status, options, messages) {
  list(source = source, column = column, status = status, options = options, messages = messages)
}

#' How well one source of IDs (name or class) matches the table
#'
#' @param source "name" or "class".
#' @param ids The IDs from that source, one per ROI.
#' @param table Feature table.
#' @param id_column Column set by hand, or `NULL` to try all columns.
#' @return A one-row data frame: `source`, `column` (the best one, `NA` if
#'   no column can hold IDs), `rois_with_id`, `ids_matched`, `rois_matched`.
#' @noRd
id_option <- function(source, ids, table, id_column = NULL) {
  roi_keys <- id_key(ids)
  keys <- unique(roi_keys[!is.na(roi_keys)])
  columns <- if (is.null(id_column)) id_candidate_columns(table, keys) else id_column
  scores <- vapply(columns, function(col) {
    table_keys <- id_key(table[[col]])
    table_keys <- table_keys[!is.na(table_keys)]
    c(sum(keys %in% table_keys), sum(roi_keys %in% table_keys))
  }, integer(2))
  if (length(columns) == 0) {
    best <- NA_character_
    score <- c(0L, 0L)
  } else {
    pick <- order(-scores[1, ], -scores[2, ])[1]
    best <- columns[pick]
    score <- scores[, pick]
  }
  data.frame(
    source = source, column = best, rois_with_id = sum(!is.na(roi_keys)),
    ids_matched = score[1], rois_matched = score[2]
  )
}

#' Table columns that can hold ROI IDs
#'
#' Category columns can; number columns only when some ROI IDs look like
#' numbers (e.g. 1, 2, 3), so a table with thousands of number features is
#' not searched in vain.
#' @noRd
id_candidate_columns <- function(table, keys) {
  is_text <- vapply(table, is.character, logical(1))
  if (any(grepl("^[-+]?[0-9.]+([eE][-+]?[0-9]+)?$", keys))) {
    is_text <- is_text | vapply(table, is.numeric, logical(1))
  }
  names(table)[is_text]
}

#' IDs without spaces at the start or end; empty IDs become NA
#' @noRd
trim_id <- function(x) {
  x <- trimws(as.character(x))
  x[!is.na(x) & x == ""] <- NA_character_
  x
}

#' IDs as compared: trimmed and in lower case
#' @noRd
id_key <- function(x) {
  tolower(trim_id(x))
}

#' TRUE if at least one ID is set and no two IDs are the same
#' (upper and lower case ignored)
#' @noRd
ids_unique <- function(ids) {
  keys <- id_key(ids)
  keys <- keys[!is.na(keys)]
  length(keys) > 0 && !anyDuplicated(keys)
}

#' Link ROIs to their table rows
#'
#' Gives each ROI its ID and its features: the table row with the same ID
#' (spaces and case ignored; for repeated IDs the first row) and the QuPath
#' measurements. Reports ROIs with no row, rows with no ROI, IDs that match
#' only when case is ignored, repeated IDs and annotations without an ID.
#'
#' @param rois ROI shapes from `read_rois()`.
#' @param measurements QuPath measurements from `read_rois()`, one row per
#'   ROI.
#' @param table,column_types From `read_feature_table()`, or `NULL`.
#' @param id The ROI ID choice from `find_roi_id()`.
#'
#' @return A list with
#'   * `rois`: `rois` with a first column `id` (`NA` if the ROI has no ID
#'     or the ID is not chosen yet);
#'   * `features`: a data frame with one row per ROI (same order as
#'     `rois`): the table columns (without the ID column), then the QuPath
#'     measurements;
#'   * `column_types`: "number" or "category" for each feature;
#'   * `matching`: what did not match (`no_id`: positions of ROIs without
#'     an ID; `rois_without_row`, `rows_without_roi`, `case_ignored`,
#'     `duplicate_roi_ids`, `duplicate_table_ids`: IDs);
#'   * `messages`.
#' @noRd
link_rois <- function(rois, measurements, table = NULL, column_types = NULL, id) {
  messages <- new_messages()
  n <- nrow(rois)
  ids <- if (is.na(id$source)) rep(NA_character_, n) else trim_id(rois[[id$source]])
  keys <- tolower(ids)
  rois$id <- ids
  rois <- rois[c("id", setdiff(names(rois), "id"))]
  matching <- list(
    no_id = integer(), rois_without_row = character(), rows_without_roi = character(),
    case_ignored = character(), duplicate_roi_ids = character(), duplicate_table_ids = character()
  )
  features <- data.frame(row.names = seq_len(n))
  types <- character()

  if (!is.na(id$source)) {
    matching$no_id <- which(is.na(ids))
    if (length(matching$no_id) > 0) {
      messages <- add_message(messages, "note", text_no_id(length(matching$no_id), id$source))
    }
    matching$duplicate_roi_ids <- unique(ids[!is.na(keys) & duplicated(keys)])
    if (length(matching$duplicate_roi_ids) > 0) {
      messages <- add_message(messages, "warning", text_duplicate_roi_ids(matching$duplicate_roi_ids))
    }
  }

  if (!is.null(table) && !is.na(id$column)) {
    table_ids <- trim_id(table[[id$column]])
    table_keys <- tolower(table_ids)
    matching$duplicate_table_ids <- unique(table_ids[!is.na(table_keys) & duplicated(table_keys)])
    if (length(matching$duplicate_table_ids) > 0) {
      messages <- add_message(messages, "warning", text_duplicate_table_ids(matching$duplicate_table_ids))
    }

    row <- match(keys, table_keys, incomparables = NA)
    case_ignored <- !is.na(row) & ids != table_ids[row]
    if (any(case_ignored)) {
      matching$case_ignored <- ids[case_ignored]
      messages <- add_message(messages, "warning", text_case_ignored(
        ids[case_ignored], table_ids[row[case_ignored]]
      ))
    }
    matching$rois_without_row <- ids[!is.na(ids) & is.na(row)]
    if (length(matching$rois_without_row) > 0) {
      messages <- add_message(messages, "note", text_rois_without_row(matching$rois_without_row))
    }
    unused <- is.na(table_keys) | !table_keys %in% keys
    matching$rows_without_roi <- table_ids[unused] %|NA|% "no ID"
    if (any(unused)) {
      messages <- add_message(messages, "note", text_rows_without_roi(matching$rows_without_roi))
    }

    feature_columns <- setdiff(names(table), id$column)
    features <- table[row, feature_columns, drop = FALSE]
    rownames(features) <- NULL
    types <- column_types[feature_columns]
  }

  if (ncol(measurements) > 0) {
    all_names <- make.unique(c(names(features), names(measurements)))
    new_names <- all_names[ncol(features) + seq_along(measurements)]
    renamed <- new_names != names(measurements)
    if (any(renamed)) {
      messages <- add_message(messages, "note", text_measurements_renamed(
        names(measurements)[renamed], new_names[renamed]
      ))
    }
    names(measurements) <- new_names
    rownames(measurements) <- NULL
    features <- cbind(features, measurements)
    new_types <- rep("number", length(new_names))
    names(new_types) <- new_names
    types <- c(types, new_types)
  }

  list(rois = rois, features = features, column_types = types, matching = matching, messages = messages)
}
