#' Read the feature table
#'
#' Reads a table of per-ROI values ("features"). Two formats are read:
#'
#' * **wide**: one row per ROI and one column per feature, plus a column
#'   with the ROI ID (found in a later step). Commas, semicolons (also with
#'   decimal commas) and tabs are found on their own; empty cells and `NA`
#'   are missing values. Each column is detected as number or category.
#'   Column names are kept as they are; only exactly repeated names get a
#'   number added, so every feature has its own name.
#' * **spectronaut**: Spectronaut's protein report (one row per protein,
#'   one `PG.Quantity` column per sample). It is turned around into one row
#'   per sample, with the sample's name in a column "Spectronaut sample"
#'   (without the `[1] ` at the start and the `.PG.Quantity` at the end).
#'   Each sample is linked to the QuPath ROI whose name is a whole piece of
#'   the sample's name (see `build_dataset()`). The proteins are named by
#'   their gene (see [spectronaut_feature_names()]; another name column can
#'   be chosen in `build_dataset()`). `NaN` and `Filtered` are missing
#'   values.
#'
#' With `format = "auto"` (the default), a table with a `PG.ProteinGroups`
#' column and columns ending in `.PG.Quantity` is a Spectronaut report;
#' any other table is wide.
#'
#' The reading itself is done by one small function per table format (see
#' `table_readers`), so a new format only needs one more reader.
#'
#' @param path Table file (e.g. CSV or TSV).
#' @param format Table format: "auto", "wide" (ROIs as rows) or
#'   "spectronaut" (Spectronaut's protein report).
#' @inheritParams read_image
#'
#' @return A list with `table` (a data frame; number columns are numeric,
#'   category columns are text), `column_types` (a named character vector,
#'   "number" or "category" for each column), `messages` (a data frame
#'   with columns `level` and `text`) and `format`. A Spectronaut report
#'   also has `proteins` (one row per protein feature, in the table's
#'   order: `groups`, `genes`, `names`, as in the report's `PG.` columns,
#'   `NA` where the report has no such column) and `id_column` (the column
#'   with the samples). If the file cannot be used, the function stops with
#'   a plain-language message.
#' @export
read_feature_table <- function(path, format = c("auto", "wide", "spectronaut"), limits = upload_limits()) {
  format <- match.arg(format)
  check_upload_size(path, "table", limits)
  if (format == "auto") format <- detect_table_format(path)
  read <- table_readers[[format]](path)
  result <- finish_feature_table(read$table, read$messages)
  c(result, list(format = format), read[setdiff(names(read), c("table", "messages"))])
}

#' One reader per table format
#'
#' Each reader takes a file path and returns a list with `table` (a data
#' frame with ROIs as rows and features as columns) and `messages`, and
#' may add parts of its own (e.g. `proteins`).
#' @noRd
table_readers <- list(
  wide = function(path) read_wide_table(path),
  spectronaut = function(path) read_spectronaut_report(path)
)

#' The format of a table, from its column names
#'
#' Reads only the first line. A Spectronaut protein report has a
#' `PG.ProteinGroups` column and columns ending in `.PG.Quantity`.
#' @noRd
detect_table_format <- function(path) {
  header <- tryCatch(
    suppressWarnings(names(data.table::fread(path, nrows = 0, encoding = "UTF-8", showProgress = FALSE))),
    error = function(e) character()
  )
  if ("PG.ProteinGroups" %in% header && any(grepl("\\.PG\\.Quantity$", header))) "spectronaut" else "wide"
}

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

#' The column with the samples, in a Spectronaut report turned around
#' @noRd
spectronaut_id_column <- "Spectronaut sample"

#' The report's columns that can name the proteins, by choice
#' @noRd
spectronaut_name_columns <- c(genes = "PG.Genes", groups = "PG.ProteinGroups", names = "PG.ProteinNames")

#' Read Spectronaut's protein report and turn it around
#'
#' One row per protein becomes one row per sample: the sample names (from
#' the `.PG.Quantity` columns) go into the column "Spectronaut sample", and
#' each protein becomes a number column, named by its gene. Other columns
#' of the report (e.g. `PG.ProteinDescriptions`, `PG.Qvalue`) are not used.
#' @noRd
read_spectronaut_report <- function(path) {
  messages <- new_messages()
  report <- tryCatch(
    withCallingHandlers(
      data.table::fread(
        path,
        header = TRUE, na.strings = c("", "NA", "NaN", "Filtered"), encoding = "UTF-8",
        integer64 = "double", data.table = FALSE, showProgress = FALSE
      ),
      warning = function(w) {
        messages <<- add_message(messages, "warning", fread_warning_text(conditionMessage(w)))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) stop_problem(text_spectronaut_unreadable())
  )
  quantity <- grep("\\.PG\\.Quantity$", names(report), value = TRUE)
  if (!"PG.ProteinGroups" %in% names(report) || length(quantity) == 0) stop_problem(text_spectronaut_not_report())
  if (nrow(report) == 0) stop_problem(text_spectronaut_no_proteins())

  values <- lapply(report[quantity], function(v) {
    numbers <- suppressWarnings(as.numeric(v))
    numbers[is.nan(numbers)] <- NA_real_
    numbers
  })
  not_number <- sum(vapply(seq_along(values), function(i) {
    sum(!is.na(report[[quantity[i]]]) & is.na(values[[i]]))
  }, integer(1)))
  if (not_number > 0) messages <- add_message(messages, "warning", text_spectronaut_not_number(not_number))

  text_column <- function(name) {
    if (name %in% names(report)) trim_id(report[[name]]) else rep(NA_character_, nrow(report))
  }
  proteins <- data.frame(
    groups = text_column("PG.ProteinGroups"), genes = text_column("PG.Genes"), names = text_column("PG.ProteinNames")
  )
  # a protein group with no ID cannot be told apart: left out
  no_group <- is.na(proteins$groups)
  if (any(no_group)) {
    messages <- add_message(messages, "warning", text_spectronaut_no_group(sum(no_group)))
    proteins <- proteins[!no_group, , drop = FALSE]
    values <- lapply(values, function(v) v[!no_group])
  }
  rownames(proteins) <- NULL

  samples <- spectronaut_sample_names(quantity)
  feature_names <- spectronaut_feature_names(proteins)
  # one row per sample: each quantity column becomes a row
  table <- as.data.frame(do.call(rbind, unname(values)))
  names(table) <- feature_names
  table <- cbind(stats::setNames(data.frame(samples), spectronaut_id_column), table)

  used <- c(quantity, "PG.ProteinGroups", spectronaut_name_columns)
  unused <- setdiff(names(report), used)
  messages <- add_message(messages, "note", text_spectronaut_read(length(feature_names), length(samples), unused))
  list(table = table, messages = messages, proteins = proteins, id_column = spectronaut_id_column)
}

#' Sample names from the report's quantity columns
#'
#' "[3] run_tumor_3_Slot1-41.d.PG.Quantity" becomes "run_tumor_3_Slot1-41":
#' the number in brackets, the `.PG.Quantity` and the ending of the raw
#' file (e.g. `.d`, `.raw`) are taken off.
#' @noRd
spectronaut_sample_names <- function(columns) {
  x <- sub("^\\[[0-9]+\\]\\s*", "", columns)
  x <- sub("\\.PG\\.Quantity$", "", x)
  x <- sub("\\.(d|raw|wiff|wiff2|mzml|htrms)$", "", x, ignore.case = TRUE)
  make.unique(x)
}

#' Feature names for the proteins of a Spectronaut report
#'
#' Each protein is named by the first entry of the chosen column (e.g.
#' "Arxes1" for "Arxes1;Arxes2"). An empty entry gives the first protein
#' group ID. A name that two proteins share gets the protein group in
#' brackets, e.g. "Gls (D3Z7P3-2)", so every protein has its own name.
#'
#' @param proteins The `proteins` part of `read_feature_table()`'s result.
#' @param from "genes" (`PG.Genes`), "groups" (`PG.ProteinGroups`) or
#'   "names" (`PG.ProteinNames`).
#' @return One name per protein.
#' @export
spectronaut_feature_names <- function(proteins, from = "genes") {
  from <- match.arg(from, names(spectronaut_name_columns))
  first <- function(x) trim_id(sub(";.*$", "", x))
  group_first <- first(proteins$groups)
  names <- first(proteins[[from]])
  names[is.na(names)] <- group_first[is.na(names)]
  shared <- names %in% names[duplicated(names)]
  names[shared] <- sprintf("%s (%s)", names[shared], proteins$groups[shared])
  make.unique(names)
}

#' The name columns a Spectronaut report has, as choices
#'
#' @param proteins The `proteins` part of `read_feature_table()`'s result.
#' @return A named vector: labels as names, "genes", "groups" or "names"
#'   as values. Columns the report does not have are left out.
#' @noRd
spectronaut_name_choices <- function(proteins) {
  labels <- c(
    genes = "Gene names (PG.Genes)", groups = "Protein groups (PG.ProteinGroups)",
    names = "Protein names (PG.ProteinNames)"
  )
  has <- vapply(names(labels), function(k) any(!is.na(proteins[[k]])), logical(1))
  stats::setNames(names(labels)[has], labels[has])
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
      format_count(sum(sharing)), format_examples(pairs, 2, more = FALSE)
    ))
  }

  is_number <- vapply(table, is.numeric, logical(1))
  table[!is_number] <- lapply(table[!is_number], as.character)
  column_types <- ifelse(is_number, "number", "category")
  names(column_types) <- names(table)

  list(table = table, column_types = column_types, messages = messages)
}
