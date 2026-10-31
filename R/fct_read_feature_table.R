#' Read the feature table
#'
#' Reads a table of per-ROI values ("features"). In v1 the table has one
#' row per ROI and one column per feature, plus a column with the ROI ID
#' (found in a later step). Commas, semicolons (also with decimal commas)
#' and tabs are found on their own; empty cells and `NA` are missing
#' values. Each column is detected as number or category. Column names are
#' kept as they are; only exactly repeated names get a number added, so
#' every feature has its own name.
#'
#' The reading itself is done by one small function per table format (see
#' `table_readers`), so a new format (e.g. a Spectronaut export) only
#' needs one more reader.
#'
#' @param path Table file (e.g. CSV or TSV).
#' @param format Table format. v1 has only "wide" (ROIs as rows).
#' @inheritParams read_image
#'
#' @return A list with `table` (a data frame; number columns are numeric,
#'   category columns are text), `column_types` (a named character vector,
#'   "number" or "category" for each column) and `messages` (a data frame
#'   with columns `level` and `text`). If the file cannot be used, the
#'   function stops with a plain-language message.
#' @export
read_feature_table <- function(path, format = "wide", limits = upload_limits()) {
  format <- match.arg(format, names(table_readers))
  check_file_size(
    path, limits$table_mb, "This table",
    "Please remove the columns you do not need and try again."
  )
  read <- table_readers[[format]](path)
  finish_feature_table(read$table, read$messages)
}

#' One reader per table format
#'
#' Each reader takes a file path and returns a list with `table` (a data
#' frame with ROIs as rows and features as columns) and `messages`.
#' @noRd
table_readers <- list(
  wide = function(path) read_wide_table(path)
)

#' Read a table with ROIs as rows (data.table::fread)
#' @noRd
read_wide_table <- function(path) {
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
    error = function(e) {
      stop_problem(paste(
        "This table could not be read. Please save it as CSV or as a",
        "tab-separated text file, with one row per ROI."
      ))
    }
  )
  list(table = table, messages = messages)
}

#' Turn a warning from fread into plain words
#' @noRd
fread_warning_text <- function(text) {
  line <- regmatches(text, regexpr("(?<=Stopped early on line )[0-9]+", text, perl = TRUE))
  if (length(line) == 1) {
    return(sprintf(paste(
      "The table was read only up to line %s, because that line has a different",
      "number of cells than the first line. Please check line %s of the file."
    ), line, line))
  }
  paste("Part of the table may not have been read correctly. (Details:", text, ")")
}

#' Checks and column types shared by all table formats
#'
#' @param table Data frame from a table reader.
#' @param messages Messages from the table reader.
#' @noRd
finish_feature_table <- function(table, messages) {
  if (ncol(table) < 2) {
    stop_problem(paste(
      "The table needs one column with the ROI IDs and at least one feature column.",
      "Please check that it is a CSV or tab-separated file with one row per ROI."
    ))
  }
  if (nrow(table) == 0) {
    stop_problem("The table has column names but no rows. Please check that it has one row per ROI.")
  }

  # Columns with no name: fread calls them V1, V2, ... by position.
  unnamed <- names(table) == paste0("V", seq_along(table))
  if (any(unnamed)) {
    messages <- add_message(messages, "note", sprintf(
      "%s no name; %s called %s.",
      if (sum(unnamed) == 1) "1 column has" else paste(sum(unnamed), "columns have"),
      if (sum(unnamed) == 1) "it is" else "they are",
      format_examples(names(table)[unnamed])
    ))
  }

  repeated <- unique(names(table)[duplicated(names(table))])
  if (length(repeated) > 0) {
    names(table) <- make.unique(names(table))
    messages <- add_message(messages, "note", sprintf(
      paste(
        "Some columns have exactly the same name (%s), so a number was added to",
        "tell them apart (e.g. %s)."
      ),
      format_examples(repeated), paste0(repeated[1], ".1")
    ))
  }

  # Names like "Gls" and "Gls.1" are made when two columns share a name.
  base <- sub("\\.[0-9]+$", "", names(table))
  shares_name <- base != names(table) & base %in% names(table)
  if (any(shares_name)) {
    sharing <- names(table) %in% base[shares_name] | shares_name
    pairs <- paste(base[shares_name], "and", names(table)[shares_name])
    messages <- add_message(messages, "note", sprintf(
      "Good to know: %s features may share a name (e.g. %s). They are kept as separate features.",
      format_count(sum(sharing)), format_examples(pairs, 2)
    ))
  }

  is_number <- vapply(table, is.numeric, logical(1))
  table[!is_number] <- lapply(table[!is_number], as.character)
  column_types <- ifelse(is_number, "number", "category")
  names(column_types) <- names(table)

  list(table = table, column_types = column_types, messages = messages)
}
