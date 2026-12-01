#' Read the feature data
#'
#' Reads a table of per-ROI values ("features"). Two formats are read:
#'
#' * **wide**: one row per ROI and one column per feature, plus a column
#'   with the ROI ID (found in a later step). Commas, semicolons (also with
#'   decimal commas) and tabs are found on their own; empty cells and `NA`
#'   are missing values. Each column is detected as number or category.
#'   Column names are kept as they are; only exactly repeated names get a
#'   number added, so every feature has its own name.
#' * **spectronaut**: a Spectronaut report, in the pivot layout (e.g. the
#'   protein report: one row per protein, one `PG.Quantity` column per
#'   sample) or the long layout (e.g. a precursor report: one row per
#'   precursor and run, the run in `R.FileName`). Each quantity it has
#'   (e.g. `PG.Quantity`, `EG.TotalQuantity (Settings)`) is turned around
#'   into one row per sample, with the sample's name in a column
#'   "Spectronaut sample" (without the `[1] ` at the start and the quantity
#'   at the end), and one column per protein, peptide, precursor or PTM site,
#'   as the quantity's level. Each sample is linked to the QuPath ROI whose name is
#'   a whole piece of the sample's name (see `build_dataset()`). The
#'   features are named by their gene, with a peptide's sequence or a site (see
#'   [spectronaut_feature_names()]; another name column, and another
#'   quantity, can be chosen in `build_dataset()`). `NaN` and `Filtered`
#'   are missing values.
#'
#' With `format = "auto"` (the default), a table with a `PG.ProteinGroups`
#' (or, in a PTM report, `PTM.ProteinId`) column and quantity columns (`[n] <run>.PG.Quantity` and the like, or
#' `R.FileName` with e.g. `PG.Quantity`) is a Spectronaut report; any
#' other table is wide.
#'
#' The reading itself is done by one small function per table format (see
#' `table_readers`), so a new format only needs one more reader.
#'
#' @param path Table file (e.g. CSV or TSV).
#' @param format Table format: "auto", "wide" (ROIs as rows) or
#'   "spectronaut" (a Spectronaut report).
#' @inheritParams read_image
#'
#' @return A list with `table` (a data frame; number columns are numeric,
#'   category columns are text), `column_types` (a named character vector,
#'   "number" or "category" for each column), `messages` (a data frame
#'   with columns `level` and `text`) and `format`. A Spectronaut report
#'   also has `proteins` (one row per feature, in the table's order:
#'   `groups`, `genes`, `names`, as in the report's `PG.` columns, `NA`
#'   where the report has no such column; for a peptide or precursor also
#'   `sequence`, `modified` and `charge`; for a PTM site `site` and
#'   `modification`, with its `PTM.ProteinId` as `groups`; and `key`), `id_column` (the
#'   column with the samples), `quantity` (the quantity in `table`),
#'   `quantities` (each quantity's `table`, `proteins` and `level`:
#'   "protein", "peptide", "precursor" or "site") and `read_texts` (the note on
#'   what was read, per quantity). If the file cannot be used, the function
#'   stops with a plain-language message.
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
#' Reads only the first line. A Spectronaut report has a
#' `PG.ProteinGroups` or `PTM.ProteinId` column and quantity columns (see
#' `read_spectronaut_report()`).
#' @noRd
detect_table_format <- function(path) {
  header <- tryCatch(
    suppressWarnings(names(data.table::fread(path, nrows = 0, encoding = "UTF-8", showProgress = FALSE))),
    error = function(e) character()
  )
  if (is_spectronaut_header(header)) "spectronaut" else "wide"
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
        "The feature data could not be read. Please save it as CSV or as a",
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

#' The level of a quantity, by the start of its column name
#' @noRd
spectronaut_levels <- c(PG = "protein", PEP = "peptide", EG = "precursor", FG = "precursor", PTM = "site")

#' The column a report's rows are placed by: the protein group, or in a
#' PTM report without one (its pivot layout) the site's protein
#' @noRd
spectronaut_group_columns <- c("PG.ProteinGroups", "PTM.ProteinId")

#' A quantity column's name: a level, then a name with "Quantity" or
#' "IBAQ" in it, e.g. "PG.Quantity", "PG.IBAQ", "EG.TotalQuantity (Settings)",
#' "PTM.Quantity"
#' @noRd
spectronaut_quantity <- "(PG|PEP|EG|FG|PTM)\\.[^.]*(Quantity|IBAQ)[^.]*"

#' A quantity column of the pivot layout, e.g. "[1] run.d.PG.Quantity"
#' (the run name is the first group, the quantity the second)
#' @noRd
spectronaut_pivot_column <- paste0("^\\[[0-9]+\\]\\s*(.+)\\.(", spectronaut_quantity, ")$")

#' A quantity column of the long layout, e.g. "EG.TotalQuantity (Settings)"
#' @noRd
spectronaut_long_column <- paste0("^", spectronaut_quantity, "$")

#' Is it a Spectronaut report, from its column names?
#' @noRd
is_spectronaut_header <- function(header) {
  any(spectronaut_group_columns %in% header) && (
    any(grepl(spectronaut_pivot_column, header)) ||
      ("R.FileName" %in% header && any(grepl(spectronaut_long_column, header)))
  )
}

#' Read a Spectronaut report and turn it around
#'
#' Two layouts are read:
#' * **pivot** (the default protein report): one row per protein (or
#'   peptide, or precursor), one column per sample and quantity, named
#'   `[n] <run name>.<quantity>`, e.g. `[1] run_tumor_1.d.PG.Quantity`;
#' * **long**: one row per precursor (or protein) and run, with the run in
#'   `R.FileName` and one column per quantity, e.g. `PG.Quantity` and
#'   `EG.TotalQuantity (Settings)`.
#'
#' Each quantity (a column name with "Quantity" or "IBAQ" in it, after
#' `PG.`, `PEP.`, `EG.`, `FG.` or `PTM.`) is turned around on its own: one row per
#' sample, in the column "Spectronaut sample", and one number column per
#' feature of its level: a protein for `PG.` (by `PG.ProteinGroups`), a
#' peptide for `PEP.` (by `PEP.StrippedSequence`), a precursor for `EG.`
#' and `FG.` (by `EG.ModifiedSequence` and `FG.Charge`, or
#' `EG.PrecursorId`), a PTM site for `PTM.` (by `PTM.CollapseKey`). A level whose columns are not in the report is left
#' out. When a feature has several rows for a sample (e.g. `PG.Quantity` in
#' a precursor report, once per precursor), the first value is used.
#' `PTM.Quantity` is shown first, then `PG.Quantity`, if the report has them. Other columns (e.g.
#' `PG.ProteinDescriptions`, `PG.Qvalue`, `PTM.SiteProbability`) are not used.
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
  pivot_columns <- grep(spectronaut_pivot_column, names(report), value = TRUE)
  long <- length(pivot_columns) == 0 && "R.FileName" %in% names(report)
  kinds <- if (long) {
    grep(spectronaut_long_column, names(report), value = TRUE)
  } else {
    unique(sub(spectronaut_pivot_column, "\\2", pivot_columns))
  }
  group_column <- intersect(spectronaut_group_columns, names(report))[1]
  if (is.na(group_column) || length(kinds) == 0) stop_problem(text_spectronaut_not_report())
  if (nrow(report) == 0) stop_problem(text_spectronaut_no_proteins())

  # a row with no protein group (or, in the long layout, no run) cannot be
  # placed: left out
  no_group <- is.na(trim_id(report[[group_column]]))
  if (any(no_group)) messages <- add_message(messages, "warning", text_spectronaut_no_group(sum(no_group)))
  keep <- !no_group
  if (long) keep <- keep & !is.na(trim_id(report$R.FileName))
  report <- report[keep, , drop = FALSE]
  rownames(report) <- NULL
  if (nrow(report) == 0) stop_problem(text_spectronaut_no_proteins())

  if (long) {
    runs <- trim_id(report$R.FileName)
    run_names <- unique(runs)
    run_of_row <- match(runs, run_names)
  }

  quantities <- list()
  used <- c("PG.ProteinGroups", spectronaut_name_columns, if (long) "R.FileName")
  not_number <- 0L
  not_number_kinds <- character()
  for (kind in kinds) {
    level <- spectronaut_levels[[sub("\\..*$", "", kind)]]
    features <- spectronaut_features(report, level)
    if (is.null(features)) next
    used <- c(used, features$used)
    if (long) {
      raw <- list(report[[kind]])
      samples <- spectronaut_sample_names(run_names)
      sample_of <- run_of_row
      used <- c(used, kind)
    } else {
      columns <- pivot_columns[sub(spectronaut_pivot_column, "\\2", pivot_columns) == kind]
      raw <- unname(as.list(report[columns]))
      samples <- spectronaut_sample_names(columns)
      sample_of <- rep(seq_along(columns), each = nrow(report))
      used <- c(used, columns)
    }
    values <- lapply(raw, function(v) {
      numbers <- suppressWarnings(as.numeric(v))
      numbers[is.nan(numbers)] <- NA_real_
      numbers
    })
    bad <- sum(vapply(seq_along(raw), function(i) sum(!is.na(raw[[i]]) & is.na(values[[i]])), integer(1)))
    if (bad > 0) {
      not_number <- not_number + bad
      not_number_kinds <- c(not_number_kinds, kind)
    }
    quantities[[kind]] <- list(
      table = spectronaut_wide(unlist(values), rep(features$index, length(raw)), sample_of, features$info, samples),
      proteins = features$info,
      level = level
    )
  }
  if (length(quantities) == 0) stop_problem(text_spectronaut_not_report())
  if (not_number > 0) messages <- add_message(messages, "warning", text_spectronaut_not_number(not_number, not_number_kinds))

  first <- intersect(c("PTM.Quantity", "PG.Quantity"), names(quantities))
  shown <- if (length(first) > 0) first[1] else names(quantities)[1]
  unused <- spectronaut_unused(setdiff(names(report), used))
  report_level <- spectronaut_report_level(quantities)
  several <- length(quantities) > 1
  read_texts <- vapply(names(quantities), function(kind) {
    q <- quantities[[kind]]
    text_spectronaut_read(
      report_level, ncol(q$table) - 1L, q$level, nrow(q$table), unused, quantity = if (several) kind
    )
  }, character(1))
  messages <- add_message(messages, "note", read_texts[[shown]])
  if (several) messages <- add_message(messages, "note", text_spectronaut_quantities(spectronaut_quantity_choices(quantities)))
  for (q in quantities) {
    if (q$level == "site" && any(!is.na(q$proteins$modification))) {
      messages <- add_message(messages, "note", text_spectronaut_modifications(q$proteins$modification))
      break
    }
  }
  list(
    table = quantities[[shown]]$table, messages = messages, proteins = quantities[[shown]]$proteins,
    id_column = spectronaut_id_column, quantity = shown, quantities = quantities, read_texts = read_texts
  )
}

#' The features of one level of a Spectronaut report
#'
#' @param report The report (rows with a protein group).
#' @param level "protein", "peptide", "precursor" or "site".
#' @return `NULL` if the report lacks the level's columns; otherwise a list:
#'   `index` (the feature of each row), `info` (one row per feature, in the
#'   order first seen: `groups`, `genes`, `names`, for a peptide or
#'   precursor also `sequence`, `modified` and `charge`, for a site
#'   `site` (e.g. "S72", "S72 M2" when multiply modified) and
#'   `modification`, and `key`, which
#'   stays the same when the names change) and `used` (the columns used).
#' @noRd
spectronaut_features <- function(report, level) {
  text_column <- function(name) {
    if (name %in% names(report)) trim_id(report[[name]]) else rep(NA_character_, nrow(report))
  }
  info <- data.frame(
    groups = text_column("PG.ProteinGroups"), genes = text_column("PG.Genes"), names = text_column("PG.ProteinNames")
  )
  used <- character()
  if (level == "protein") {
    key <- paste0("protein:", info$groups)
  } else if (level == "peptide") {
    sequence <- text_column("PEP.StrippedSequence")
    if (all(is.na(sequence))) return(NULL)
    info$sequence <- sequence
    info$modified <- NA_character_
    info$charge <- NA_character_
    key <- ifelse(is.na(sequence), NA_character_, paste0("peptide:", info$groups, "|", sequence))
    used <- "PEP.StrippedSequence"
  } else if (level == "site") {
    collapse <- text_column("PTM.CollapseKey")
    aa <- text_column("PTM.SiteAA")
    location <- text_column("PTM.SiteLocation")
    if (all(is.na(collapse)) || all(is.na(aa)) || all(is.na(location))) return(NULL)
    # the site's own protein (an isoform has its own site position)
    protein <- text_column("PTM.ProteinId")
    info$groups[!is.na(protein)] <- protein[!is.na(protein)]
    info$site <- ifelse(is.na(aa) | is.na(location), NA_character_, paste0(aa, location))
    multiplicity <- suppressWarnings(as.integer(text_column("PTM.Multiplicity")))
    multiple <- !is.na(info$site) & !is.na(multiplicity) & multiplicity > 1
    info$site[multiple] <- paste0(info$site[multiple], " M", multiplicity[multiple])
    info$modification <- text_column("PTM.ModificationTitle")
    key <- ifelse(is.na(collapse), NA_character_, paste0("site:", collapse))
    used <- c("PTM.CollapseKey", "PTM.ProteinId", "PTM.SiteAA", "PTM.SiteLocation", "PTM.Multiplicity", "PTM.ModificationTitle")
  } else {
    modified <- text_column("EG.ModifiedSequence")
    charge <- text_column("FG.Charge")
    used <- c("EG.ModifiedSequence", "FG.Charge")
    if (all(is.na(modified))) {
      # "_SEQ_.2": the modified sequence, then the charge
      id <- text_column("EG.PrecursorId")
      if (all(is.na(id))) return(NULL)
      modified <- sub("\\.[0-9]+$", "", id)
      charge <- ifelse(grepl("\\.[0-9]+$", id), sub("^.*\\.", "", id), NA_character_)
      used <- "EG.PrecursorId"
    }
    sequence <- text_column("PEP.StrippedSequence")
    sequence[is.na(sequence)] <- strip_modifications(modified[is.na(sequence)])
    info$sequence <- sequence
    info$modified <- modified
    info$charge <- charge
    key <- ifelse(is.na(modified), NA_character_, paste0("precursor:", info$groups, "|", modified, "|", charge))
    used <- c(used, "PEP.StrippedSequence")
  }
  keys <- unique(key[!is.na(key)])
  info <- info[match(keys, key), , drop = FALSE]
  info$key <- keys
  rownames(info) <- NULL
  list(index = match(key, keys), info = info, used = used)
}

#' A sequence without its modifications, e.g. "_M[Oxidation (M)]EK_" to "MEK"
#' @noRd
strip_modifications <- function(x) {
  x <- gsub("\\[[^]]*\\]", "", x)
  x <- gsub("\\([^)]*\\)", "", x)
  trim_id(gsub("_", "", x, fixed = TRUE))
}

#' One quantity as a table: one row per sample, one column per feature
#'
#' @param value,feature,sample One entry per value: the value, its
#'   feature's row in `info`, its sample's place in `samples`.
#' @param info The features (see `spectronaut_features()`).
#' @param samples The sample names.
#' @noRd
spectronaut_wide <- function(value, feature, sample, info, samples) {
  n <- length(samples)
  wide <- matrix(NA_real_, n, nrow(info))
  ok <- !is.na(value) & !is.na(feature) & !is.na(sample)
  cell <- (feature[ok] - 1L) * n + sample[ok]
  first <- !duplicated(cell)
  wide[cell[first]] <- value[ok][first]
  table <- as.data.frame(wide)
  names(table) <- spectronaut_feature_names(info)
  cbind(stats::setNames(data.frame(samples), spectronaut_id_column), table)
}

#' The columns not used, each per-sample column once, by its quantity
#' @noRd
spectronaut_unused <- function(columns) {
  per_sample <- grepl("^\\[[0-9]+\\]", columns)
  columns[per_sample] <- sub(
    "^\\[[0-9]+\\]\\s*.*?\\.((PG|PEP|EG|FG|PTM|R)\\..*)$", "\\1", columns[per_sample], perl = TRUE
  )
  unique(columns)
}

#' What a report is of, from its quantities' levels: "PTM" (any site
#' quantity), else the finest level
#' @noRd
spectronaut_report_level <- function(quantities) {
  levels <- vapply(quantities, `[[`, "", "level")
  if ("site" %in% levels) return("PTM")
  for (level in c("precursor", "peptide")) if (level %in% levels) return(level)
  "protein"
}

#' The quantities of a report, as choices, e.g. "Proteins: PG.Quantity"
#'
#' @param quantities The `quantities` part of `read_feature_table()`'s
#'   result.
#' @return A named vector: labels as names, the quantities as values.
#' @noRd
spectronaut_quantity_choices <- function(quantities) {
  if (length(quantities) == 0) return(character())
  levels <- vapply(quantities, `[[`, "", "level")
  plural <- c(protein = "Proteins", peptide = "Peptides", precursor = "Precursors", site = "Sites")
  stats::setNames(names(quantities), paste0(plural[levels], ": ", names(quantities)))
}

#' Sample names from the report's quantity columns or run names
#'
#' "[3] run_tumor_3_Slot1-41.d.PG.Quantity" becomes "run_tumor_3_Slot1-41":
#' the number in brackets, the quantity and the ending of the raw
#' file (e.g. `.d`, `.raw`) are taken off. A run name of the long layout
#' (`R.FileName`) has only the ending, if any.
#' @noRd
spectronaut_sample_names <- function(columns) {
  x <- sub("^\\[[0-9]+\\]\\s*", "", columns)
  x <- sub(paste0("\\.", spectronaut_quantity, "$"), "", x)
  x <- sub("\\.(d|raw|wiff|wiff2|mzml|htrms)$", "", x, ignore.case = TRUE)
  make.unique(x)
}

#' Feature names for the features of a Spectronaut report
#'
#' Each protein is named by the first entry of the chosen column (e.g.
#' "Arxes1" for "Arxes1;Arxes2"). An empty entry gives the first protein
#' group ID. A peptide or precursor adds its sequence, and a precursor its
#' charge, e.g. "Vim · LLEGEESR/2+"; a PTM site adds the site, e.g.
#' "Stat1 Y701" ("Stat1 Y701 M2" when multiply modified). A name that two features share
#' gets the protein group in brackets, e.g. "Gls (D3Z7P3-2)" (a precursor
#' gets its modified sequence; a site its protein), so every feature has its own name.
#'
#' @param proteins The `proteins` part of `read_feature_table()`'s result.
#' @param from "genes" (`PG.Genes`), "groups" (`PG.ProteinGroups`) or
#'   "names" (`PG.ProteinNames`).
#' @return One name per feature.
#' @export
spectronaut_feature_names <- function(proteins, from = "genes") {
  from <- match.arg(from, names(spectronaut_name_columns))
  first <- function(x) trim_id(sub(";.*$", "", x))
  group_first <- first(proteins$groups)
  names <- first(proteins[[from]])
  names[is.na(names)] <- group_first[is.na(names)]
  sequences <- spectronaut_sequence_labels(proteins)
  has_sequence <- !is.na(sequences)
  names[has_sequence] <- paste(names[has_sequence], sequences[has_sequence], sep = " · ")
  if (!is.null(proteins$site)) {
    has_site <- !is.na(proteins$site)
    names[has_site] <- paste(names[has_site], proteins$site[has_site])
  }
  shared <- names %in% names[duplicated(names)]
  extra <- proteins$groups
  if (!is.null(proteins$modified)) {
    modified <- has_sequence & !is.na(proteins$modified)
    extra[modified] <- proteins$modified[modified]
  }
  names[shared] <- sprintf("%s (%s)", names[shared], extra[shared])
  make.unique(names)
}

#' A peptide's sequence, with a precursor's charge ("LLEGEESR/2+"); `NA`
#' for a protein
#' @noRd
spectronaut_sequence_labels <- function(proteins) {
  if (is.null(proteins$sequence)) return(rep(NA_character_, nrow(proteins)))
  charge <- proteins$charge %||% rep(NA_character_, nrow(proteins))
  ifelse(is.na(charge), proteins$sequence, paste0(proteins$sequence, "/", charge, "+"))
}

#' The name columns a Spectronaut report has, as choices
#'
#' @param proteins The `proteins` part of `read_feature_table()`'s result.
#' @return A named vector: labels as names, "genes", "groups" or "names"
#'   as values. Columns the report does not have are left out.
#' @noRd
spectronaut_name_choices <- function(proteins) {
  labels <- c(
    genes = "Gene names (PG.Genes)",
    groups = if (is.null(proteins$site)) "Protein groups (PG.ProteinGroups)" else "Proteins (PTM.ProteinId)",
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
      "The file was read only up to line %s, because that line has a different",
      "number of cells than the first line. Please check line %s of the file."
    ), line, line))
  }
  paste("Part of the file may not have been read correctly. (Details:", text, ")")
}

#' Checks and column types shared by all table formats
#'
#' @param table Data frame from a table reader.
#' @param messages Messages from the table reader.
#' @noRd
finish_feature_table <- function(table, messages) {
  if (ncol(table) < 2) {
    stop_problem(paste(
      "The feature data needs one column with the ROI IDs and at least one feature column.",
      "Please check that it is a CSV or tab-separated file with one row per ROI."
    ))
  }
  if (nrow(table) == 0) {
    stop_problem("The feature data has column names but no rows. Please check that it has one row per ROI.")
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
