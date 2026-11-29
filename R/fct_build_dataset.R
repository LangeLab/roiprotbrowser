#' Build the standard dataset
#'
#' Joins the four input files into one dataset: each ROI is linked to its
#' row in the feature table by the ROI ID, and the ROI shapes are lined up
#' with the image. What was chosen and anything that did not match is
#' explained in calm, plain messages.
#'
#' The ROI ID and the image scale are found on their own (see Details).
#' When they cannot be found without guessing, the dataset says what is
#' still needed (`needs`), and the choice can be given in a new call.
#'
#' @details
#' **ROI ID.** The ID can be the QuPath annotation name or class. Both are
#' tried, the table column that matches each best is found, and the option
#' that matches the most different IDs is taken. Spaces at the start or
#' end, and upper and lower case, are ignored (with a warning for case).
#' If name and class match equally well, or neither matches at least half
#' of the ROIs, `needs` includes "roi_id". With no table, the name is used
#' if names are unique, otherwise the class.
#'
#' **Spectronaut report.** Each sample (a row once the report is turned
#' around) is linked to the ROI whose ID is a whole piece of the sample's
#' name, e.g. "tumor_1" in "run_IF_tumor_1_Slot1-39" (not in
#' "run_IF_tumor_10_Slot1-52"). The quantity chosen in `quantity` colors
#' the ROIs (e.g. `PG.Quantity` for proteins, `EG.TotalQuantity (Settings)`
#' for precursors), the features are named from the column chosen in
#' `feature_names`, and `log2` shows log2 values instead of the report's.
#'
#' **Scale.** The downsample factor is the full-resolution size from the
#' QuPath project file divided by the image size, for width and height
#' separately. If they differ (e.g. a cropped image), `needs` includes
#' "scale" and the ROIs are not aligned. Without a project file, a typed
#' `downscale` (and optionally `pixel_size_um`) is used.
#'
#' **Alignment.** ROI coordinates are divided by the factor and y is
#' flipped (QuPath counts y from the top), so the image covers x from 0 to
#' its width and y from 0 to its height.
#'
#' **SpatialData.** With `spatialdata`, the image, ROI shapes and table
#' come from one SpatialData file (see [read_spatialdata()]), and `image`,
#' `rois`, `project` and `table` are not used. The ROI ID is the shapes'
#' ID, matched to the table's instance key, so it is never asked for. The
#' scale comes from the file's transforms; the pixel size from its unit,
#' or from `pixel_size_um` (which wins, as over the project file).
#' `image_name` chooses among the file's images; `downscale` is not used.
#' `log2` shows the log2 of the values from the table's matrix (X), after
#' adding `pseudo_count`; its other (obs) columns, e.g. an area, are shown
#' as they are.
#'
#' **Feature metadata.** With `metadata`, each feature gets its row of the
#' metadata table. Its ID column is the one that matches the most
#' features, by the feature's name, or for a Spectronaut report also by
#' gene, protein group or protein name (so a peptide or precursor gets its
#' protein group's row). Spaces at the start or end, and upper and lower
#' case, are ignored. The app computes nothing: the values are the table's.
#'
#' @param image Image file, or the result of [read_image()]. Not used
#'   with `spatialdata`.
#' @param rois GeoJSON file, or the result of [read_rois()]. Not used with
#'   `spatialdata`.
#' @param project QuPath project file, the result of
#'   [read_qupath_project()], or `NULL`.
#' @param table Feature table file, the result of [read_feature_table()],
#'   or `NULL` (possible when the GeoJSON has QuPath measurements).
#' @param id_source Where the ROI ID is: "name" or "class". `NULL` finds it.
#' @param id_column Table column with the ROI IDs. `NULL` finds it.
#' @param image_name Project image to use, if the project has several; or
#'   with `spatialdata`, the file's image to use, if it has several.
#' @param downscale Downsample factor used in QuPath's export dialog; used
#'   instead of the project file.
#' @param pixel_size_um Pixel size of the original image in \eqn{\mu}m;
#'   used instead of the project file's.
#' @param feature_names For a Spectronaut report: the column the protein
#'   names come from, "genes" (`PG.Genes`, the default), "groups"
#'   (`PG.ProteinGroups`) or "names" (`PG.ProteinNames`); see
#'   [spectronaut_feature_names()]. Not used for other tables.
#' @param log2 For a Spectronaut report: `TRUE` shows the log2 of each
#'   value (values of 0 or less become missing). For a SpatialData file:
#'   `TRUE` shows log2(value + `pseudo_count`) for the values from its
#'   table's matrix (values that are still 0 or less become missing). Not
#'   used for other tables.
#' @param pseudo_count For a SpatialData file with `log2`: the number added
#'   to each value before its log2 is taken, 0 or more; `NULL` for 1, so
#'   that 0 becomes 0. Not used otherwise.
#' @param quantity For a Spectronaut report with several quantities: the
#'   one shown, e.g. "PG.Quantity" (the default, if the report has it) or
#'   "EG.TotalQuantity (Settings)". Not used for other tables.
#' @param column_types Column types set by hand, e.g.
#'   `c(Score = "category")`; see [set_column_types()].
#' @param spatialdata A SpatialData file (a `.zarr` folder, zipped), or the
#'   result of [read_spatialdata()]; `NULL` for the QuPath files.
#' @param metadata A feature metadata table (one row per feature, e.g. the
#'   p-values of the user's own analysis), the result of
#'   [read_feature_metadata()], or `NULL`.
#' @param metadata_column The metadata table's column with the feature
#'   IDs. `NULL` finds it.
#' @inheritParams read_image
#'
#' @return A `roiprot_dataset`: a list with
#'   * `image`: `image` (nativeRaster), `width`, `height`, `format`;
#'   * `rois`: sf data frame, one row per ROI: `id` (`NA` if the ROI has no
#'     ID or the ID is not chosen yet), `name`, `class` and `geometry`
#'     (in image pixels, y counted from the bottom; still in
#'     full-resolution pixels if `needs` includes "scale");
#'   * `features`: data frame, one row per ROI in the same order: the
#'     table columns (without the ID column) and the QuPath measurements;
#'   * `column_types`: "number" or "category" for each feature;
#'   * `measurements`: the names of the features that are QuPath
#'     measurements (the others come from the table);
#'   * `feature_keys`: one key per feature that stays the same when the
#'     feature names change (for a Spectronaut report, "protein:" and the
#'     protein group, or for a precursor "precursor:" with its protein
#'     group, modified sequence and charge, or for a PTM site "site:" with
#'     its `PTM.CollapseKey`; otherwise the name), named by
#'     feature;
#'   * `feature_labels`: how each feature is shown in lists, e.g. "Nova2 -
#'     A0A1W2P872" for a protein (otherwise its name), named by feature;
#'   * `table`: the table's `format` ("wide", "spectronaut", "spatialdata"
#'     or `NA` with no table), for a SpatialData file `log2` and
#'     `pseudo_count` as used, and for a Spectronaut report `feature_names`, `log2` and
#'     `quantity` as used, `name_choices` (see `spectronaut_name_choices()`)
#'     and `quantity_choices` (see `spectronaut_quantity_choices()`);
#'   * `id`: the ROI ID choice: `source`, `column`, `status` ("found",
#'     "set by hand", "no table" or "needs a choice") and `options` (how
#'     well name and class match);
#'   * `scale`: `status` ("ok", "choose image", "type factor" or "does not
#'     fit"), `source` ("project file", "typed" or "spatialdata"), `image_name`,
#'     `full_width`, `full_height`, `factor_x`, `factor_y`,
#'     `pixel_width_um`, `pixel_height_um` (pixel size of the uploaded
#'     image; `NA` if not known, then there is no scale bar);
#'   * `matching`: what did not match: `no_id` (positions of ROIs without
#'     an ID), and the IDs in `rois_without_row`, `rows_without_roi`,
#'     `case_ignored`, `duplicate_roi_ids`, `duplicate_table_ids`;
#'   * `not_linked`: annotations without an ID, and the lines and points
#'     that are not drawn (`name`, `class`, `type`);
#'   * `spatialdata`: with a SpatialData file, what was used (see
#'     [read_spatialdata()]: `image_name`, `image_names`, `level`,
#'     `channels`, `shapes`, `table`); otherwise `NULL`;
#'   * `metadata`: with a feature metadata table, `values` (one row per
#'     feature, in the order of `features`; empty for a feature without a
#'     row), `column_types` ("number" or "text"), `id_column`, `by` (what
#'     the features were matched by: "name", "genes", "groups" or "names"),
#'     `status` ("found", "set by hand" or "no column"), `options` (each
#'     column tried, with how many rows and features it matched), and
#'     `rows_without_feature`, `duplicate_ids`, `case_ignored`,
#'     `features_without_row`, and for a Spectronaut report `proteins`
#'     (each feature's `genes` and `groups`); otherwise `NULL`;
#'   * `needs`: what is still needed: "roi_id", "scale", or nothing;
#'   * `messages`: all messages, the readers' first (`level`, `text`).
#'
#'   If a file cannot be used, the function stops with a plain-language
#'   message.
#' @export
#' @examples
#' \dontrun{
#' dataset <- build_dataset(
#'   "image.png", "rois.geojson", "project.qpproj", "features.csv"
#' )
#' dataset
#' }
build_dataset <- function(image = NULL, rois = NULL, project = NULL, table = NULL,
                          id_source = NULL, id_column = NULL,
                          image_name = NULL, downscale = NULL, pixel_size_um = NULL,
                          feature_names = NULL, log2 = FALSE, quantity = NULL, pseudo_count = NULL,
                          column_types = NULL, spatialdata = NULL,
                          metadata = NULL, metadata_column = NULL, limits = upload_limits()) {
  if (!is.null(spatialdata)) {
    sd <- spatialdata_part(spatialdata, image_name, limits)
    image <- sd$image
    rois <- sd$rois
    table <- spatialdata_log2(sd$table, log2, pseudo_count)
    match <- "exact"
    id <- spatialdata_roi_id(rois$rois, table)
    scale <- spatialdata_scale(sd, image$width, image$height, pixel_size_um)
  } else {
    if (is.null(image) || is.null(rois)) stop_problem(text_part_missing(if (is.null(image)) "image" else "rois"))
    image <- dataset_part(image, read_image, "image", limits)
    rois <- dataset_part(rois, read_rois, "rois", limits)
    if (!is.null(project)) project <- dataset_part(project, read_qupath_project, "images", limits)
    if (!is.null(table)) {
      table <- dataset_part(table, read_feature_table, "table", limits)
      table <- name_spectronaut_features(table, feature_names, log2, quantity)
    }
    match <- if (identical(table$format, "spectronaut")) "piece" else "exact"
    id <- find_roi_id(rois$rois, table$table, id_source, id_column, match)
    scale <- image_scale(
      image$width, image$height, project$images, image_name, downscale, pixel_size_um
    )
  }
  linked <- link_rois(rois$rois, rois$measurements, table$table, table$column_types, id, match)
  messages <- rbind(
    image$messages, rois$messages, project$messages, table$messages,
    id$messages, linked$messages, scale$messages
  )

  shapes <- linked$rois
  if (scale$status == "ok") {
    shapes <- align_rois(shapes, scale, image$height)
    outside <- rois_outside(shapes, image$width, image$height)
    if (length(outside) > 0) messages <- add_message(messages, "warning", text_rois_outside(outside, !is.null(spatialdata)))
  }
  if (ncol(linked$features) == 0) messages <- add_message(messages, "warning", text_no_features())
  if (!is.null(metadata)) {
    metadata <- dataset_part(metadata, read_feature_metadata, "table", limits)
    metadata <- match_feature_metadata(
      metadata, names(linked$features), table, linked$measurements, metadata_column
    )
    messages <- rbind(messages, metadata$messages)
    metadata$messages <- NULL
  }

  no_id <- linked$matching$no_id
  not_linked <- rbind(
    data.frame(name = rois$rois$name[no_id], class = rois$rois$class[no_id], type = rep("no ID", length(no_id))),
    rois$not_drawn
  )

  dataset <- structure(
    list(
      image = image[c("image", "width", "height", "format")],
      rois = shapes,
      features = linked$features,
      column_types = linked$column_types,
      measurements = linked$measurements,
      feature_keys = feature_keys(names(linked$features), table),
      feature_labels = feature_labels(names(linked$features), table),
      table = table_info(table),
      id = id[c("source", "column", "status", "options")],
      scale = scale[names(scale) != "messages"],
      matching = linked$matching,
      not_linked = not_linked,
      spatialdata = if (!is.null(spatialdata)) sd$spatialdata,
      metadata = metadata,
      needs = c("roi_id", "scale")[c(id$status == "needs a choice", scale$status != "ok")],
      messages = messages
    ),
    class = "roiprot_dataset"
  )
  if (length(column_types) > 0) dataset <- set_column_types(dataset, column_types)
  dataset
}

#' Choose the quantity of a Spectronaut report, name its features, and
#' log2 values
#'
#' @param table The result of `read_feature_table()`.
#' @param from "genes", "groups" or "names"; `NULL` for "genes".
#' @param log2 `TRUE` for log2 values.
#' @param quantity One of the report's quantities; `NULL` (or one it does
#'   not have) for the one read first.
#' @return `table`, with the chosen quantity's features (and the note on
#'   what was read about them), the feature columns renamed (and their
#'   values in log2), and `feature_names`, `log2` and `quantity` as used.
#'   Other tables are returned as they are.
#' @noRd
name_spectronaut_features <- function(table, from = NULL, log2 = FALSE, quantity = NULL) {
  if (!identical(table$format, "spectronaut")) return(table)
  if (!is.null(quantity) && quantity %in% names(table$quantities) && !identical(quantity, table$quantity)) {
    q <- table$quantities[[quantity]]
    note <- table$messages$text == table$read_texts[[table$quantity]]
    table$messages$text[note] <- table$read_texts[[quantity]]
    table$table <- q$table
    table$proteins <- q$proteins
    table$column_types <- stats::setNames(
      ifelse(vapply(q$table, is.numeric, logical(1)), "number", "category"), names(q$table)
    )
    table$quantity <- quantity
  }
  from <- from %||% "genes"
  if (!from %in% spectronaut_name_choices(table$proteins)) from <- "groups"
  features <- setdiff(names(table$table), table$id_column)
  new <- spectronaut_feature_names(table$proteins, from)
  names(table$table)[match(features, names(table$table))] <- new
  names(table$column_types)[match(features, names(table$column_types))] <- new
  if (isTRUE(log2)) table <- log2_columns(table, new)
  table$feature_names <- from
  table$log2 <- isTRUE(log2)
  table
}

#' Log2 values of a SpatialData file's matrix
#'
#' @param table The table part of `read_spatialdata()`.
#' @param log2 `TRUE` for log2 values.
#' @param pseudo_count The number added first; `NULL` for 1.
#' @return `table`, with the matrix's columns in log2 when asked, and
#'   `log2` and `pseudo_count` as used (`pseudo_count` is `NA` without
#'   log2).
#' @noRd
spatialdata_log2 <- function(table, log2 = FALSE, pseudo_count = NULL) {
  pseudo_count <- pseudo_count %||% 1
  if (!is.numeric(pseudo_count) || length(pseudo_count) != 1 || !is.finite(pseudo_count) || pseudo_count < 0) {
    stop_problem(text_pseudo_count_bad())
  }
  if (isTRUE(log2)) {
    columns <- intersect(table$matrix_columns, names(table$table)[vapply(table$table, is.numeric, logical(1))])
    table <- log2_columns(table, columns, pseudo_count)
  }
  table$log2 <- isTRUE(log2)
  table$pseudo_count <- if (isTRUE(log2)) as.numeric(pseudo_count) else NA_real_
  table
}

#' Log2 of some columns of a table, after adding a pseudo count
#'
#' Values that are still 0 or less have no log2 and become missing, with a
#' note saying how many.
#'
#' @param table A reader's table part (`table`, `messages`).
#' @param columns The number columns to change.
#' @param pseudo_count The number added to each value first.
#' @noRd
log2_columns <- function(table, columns, pseudo_count = 0) {
  not_positive <- 0L
  table$table[columns] <- lapply(table$table[columns], function(v) {
    v <- v + pseudo_count
    bad <- !is.na(v) & v <= 0
    not_positive <<- not_positive + sum(bad)
    v[bad] <- NA_real_
    log2(v)
  })
  if (not_positive > 0) {
    table$messages <- add_message(table$messages, "note", text_log2_not_positive(not_positive, pseudo_count))
  }
  table
}

#' Keys that stay the same when a Spectronaut report's names change
#'
#' @param features The dataset's feature names.
#' @param table The table part (after `name_spectronaut_features()`), or
#'   `NULL`.
#' @noRd
feature_keys <- function(features, table) {
  keys <- stats::setNames(features, features)
  if (identical(table$format, "spectronaut")) {
    at <- match(features, setdiff(names(table$table), table$id_column))
    p <- table$proteins[at[!is.na(at)], , drop = FALSE]
    keys[!is.na(at)] <- p$key %||% paste0("protein:", p$groups)
  }
  keys
}

#' How features are shown in lists: a protein with its gene and protein
#' group, e.g. "Nova2" with "A0A1W2P872"; a peptide, precursor or PTM site by its
#' name (with its sequence or site) and the gene and protein group not in it yet;
#' any other feature by its name
#' @noRd
feature_labels <- function(features, table) {
  labels <- stats::setNames(features, features)
  if (identical(table$format, "spectronaut")) {
    at <- match(features, setdiff(names(table$table), table$id_column))
    p <- table$proteins[at[!is.na(at)], , drop = FALSE]
    first <- function(x) trim_id(sub(";.*$", "", x))
    chosen <- first(p[[table$feature_names]])
    parts <- cbind(chosen, first(p$genes), first(p$groups))
    shown <- apply(parts, 1, function(x) paste(unique(x[!is.na(x)]), collapse = " \u00b7 "))
    sequence <- !is.na(spectronaut_sequence_labels(p))
    if (!is.null(p$site)) sequence <- sequence | !is.na(p$site)
    if (any(sequence)) {
      # the feature's own name (it has the sequence or site), then what it lacks
      named <- features[!is.na(at)][sequence]
      rest <- parts[sequence, -1, drop = FALSE]
      rest[!is.na(rest) & rest == chosen[sequence]] <- NA
      shown[sequence] <- vapply(seq_along(named), function(i) {
        x <- c(named[i], rest[i, ])
        paste(unique(x[!is.na(x)]), collapse = " \u00b7 ")
      }, "")
    }
    labels[!is.na(at)] <- shown
  }
  labels
}

#' The table's format and, for a Spectronaut report, its choices in use
#' @noRd
table_info <- function(table) {
  if (is.null(table)) return(list(format = NA_character_))
  if (identical(table$format, "spatialdata")) {
    return(list(format = "spatialdata", log2 = isTRUE(table$log2), pseudo_count = table$pseudo_count %||% NA_real_))
  }
  if (!identical(table$format, "spectronaut")) return(list(format = table$format %||% "wide"))
  list(
    format = "spectronaut", feature_names = table$feature_names, log2 = table$log2,
    name_choices = spectronaut_name_choices(table$proteins),
    quantity = table$quantity %||% "PG.Quantity",
    quantity_choices = spectronaut_quantity_choices(table$quantities)
  )
}

#' A file path read with its reader, or a reader's result as it is
#'
#' @param x File path, or a reader's result.
#' @param reader The reader, e.g. `read_image`.
#' @param field The part a reader's result must have, e.g. "image".
#' @noRd
dataset_part <- function(x, reader, field, limits) {
  if (is.character(x) && length(x) == 1) return(reader(x, limits = limits))
  if (is.list(x) && !is.null(x[[field]])) return(x)
  if (is.list(x) && is.data.frame(x$messages) && "problem" %in% x$messages$level) {
    # a result of read_safely() whose file could not be read
    stop_problem(x$messages$text[x$messages$level == "problem"][1])
  }
  stop_problem(text_part_missing(field))
}

#' A SpatialData file read with `read_spatialdata()`, or its result as it is
#' @noRd
spatialdata_part <- function(x, image_name, limits) {
  if (is.character(x) && length(x) == 1) return(read_spatialdata(x, image_name, limits))
  if (is.list(x) && !is.null(x$image) && !is.null(x$rois) && !is.null(x$table) && !is.null(x$scale)) return(x)
  if (is.list(x) && is.data.frame(x$messages) && "problem" %in% x$messages$level) {
    stop_problem(x$messages$text[x$messages$level == "problem"][1])
  }
  stop_problem(text_part_missing("spatialdata"))
}

#' The ROI ID of a SpatialData file: the shapes' ID, in the table's instance
#' key column; never a choice
#' @noRd
spatialdata_roi_id <- function(rois, table) {
  key <- table$id_column
  option <- id_option("name", rois$name, table$table, key)
  messages <- new_messages("note", text_id_spatialdata(key, option$rois_matched, nrow(rois)))
  if (option$rois_matched == 0) messages <- add_message(messages, "warning", text_id_spatialdata_none(key))
  roi_id_choice("name", key, "found", option, messages)
}

#' The image scale of a SpatialData file, as `image_scale()` gives it
#'
#' @param sd The result of `read_spatialdata()`.
#' @param image_width,image_height The image read, in pixels.
#' @param pixel_size_um A typed pixel size of the full-size image, or
#'   `NULL`; it wins over the file's.
#' @noRd
spatialdata_scale <- function(sd, image_width, image_height, pixel_size_um = NULL) {
  check_typed_number(pixel_size_um, "pixel size")
  s <- sd$scale
  typed <- !is.null(pixel_size_um)
  full_um <- if (typed) c(pixel_size_um, pixel_size_um) else c(s$pixel_width_um, s$pixel_height_um)
  pixel_um <- full_um * c(s$factor_x, s$factor_y)
  scale_info(
    "ok", "spatialdata", sd$spatialdata$image_name, s$full_width, s$full_height,
    s$factor_x, s$factor_y, pixel_um[1], pixel_um[2],
    new_messages("note", text_scale_spatialdata(s$factor_x, pixel_um[1], typed, s$unit))
  )
}

#' Switch features between number and category
#'
#' Each feature is a number or a category, as detected when the table was
#' read. Some numbers are really categories (e.g. a score of 1, 2, 3) and
#' can be switched. A category can be switched to a number only if all its
#' values are numbers; otherwise it stays a category, with a warning.
#'
#' @param dataset A dataset from [build_dataset()].
#' @param types Named: "number" or "category" for each column to set,
#'   e.g. `c(Score = "category")`. A named list works too.
#'
#' @return The dataset with the new types and values. Columns not in the
#'   data are left out, with a message.
#' @export
set_column_types <- function(dataset, types) {
  types <- unlist(types)
  if (length(types) == 0) return(dataset)
  if (is.null(names(types)) || any(names(types) == "") || !all(types %in% c("number", "category"))) {
    stop_problem(text_type_bad())
  }
  unknown <- setdiff(names(types), names(dataset$features))
  for (column in intersect(names(types), names(dataset$features))) {
    type <- types[[column]]
    if (type == dataset$column_types[[column]]) next
    values <- dataset$features[[column]]
    if (type == "category") {
      dataset$features[[column]] <- as.character(values)
    } else {
      numbers <- suppressWarnings(as.numeric(values))
      not_number <- !is.na(values) & is.na(numbers)
      if (any(not_number)) {
        dataset$messages <- add_message(
          dataset$messages, "warning", text_type_not_number(column, unique(values[not_number]))
        )
        next
      }
      dataset$features[[column]] <- numbers
    }
    dataset$column_types[[column]] <- type
  }
  if (length(unknown) > 0) {
    dataset$messages <- add_message(dataset$messages, "warning", text_type_unknown_column(unknown))
  }
  dataset
}

#' @export
print.roiprot_dataset <- function(x, ...) {
  types <- table(factor(x$column_types, levels = c("number", "category")))
  levels <- table(factor(x$messages$level, levels = message_levels))
  id <- if (x$id$status == "needs a choice") {
    "not chosen yet"
  } else if (!is.null(x$spatialdata)) {
    sprintf("from the SpatialData file, table column \"%s\"", x$id$column)
  } else if (is.na(x$id$column)) {
    paste("from", id_source_label(x$id$source))
  } else if (identical(x$table$format, "spectronaut")) {
    sprintf("from %s, found in the sample names", id_source_label(x$id$source))
  } else {
    sprintf("from %s, table column \"%s\"", id_source_label(x$id$source), x$id$column)
  }
  scale <- if (x$scale$status != "ok") {
    "not known yet"
  } else {
    paste0(
      format_factor(x$scale$factor_x), "\u00d7 smaller than full size; ",
      if (is.na(x$scale$pixel_width_um)) "no pixel size" else paste(format_um(x$scale$pixel_width_um), "\u00b5m per image pixel")
    )
  }
  needs <- c(roi_id = "the ROI ID (id_source, id_column)", scale = "the image scale (image_name or downscale)")
  cat(
    "ROI dataset",
    sprintf(
      "  Image: %s \u00d7 %s px (%s)", format_count(x$image$width), format_count(x$image$height),
      if (is.null(x$spatialdata)) {
        x$image$format
      } else {
        sprintf("SpatialData: image \"%s\", level %s", x$spatialdata$image_name, x$spatialdata$level)
      }
    ),
    sprintf("  ROIs: %s; ROI ID %s", format_count(nrow(x$rois)), id),
    sprintf("  Features: %s number, %s category", format_count(types[["number"]]), format_count(types[["category"]])),
    if (identical(x$table$format, "spectronaut")) {
      sprintf(
        "  Table: Spectronaut report; %s; named from %s%s",
        x$table$quantity,
        sub("^.*\\((.*)\\)$", "\\1", names(x$table$name_choices)[x$table$name_choices == x$table$feature_names]),
        if (isTRUE(x$table$log2)) "; log2 values" else ""
      )
    },
    if (identical(x$table$format, "spatialdata") && isTRUE(x$table$log2)) {
      sprintf("  Table: log2 values of the matrix, pseudo count %s", format(x$table$pseudo_count))
    },
    if (!is.null(x$metadata)) {
      m <- x$metadata
      if (is.na(m$id_column)) {
        "  Feature metadata: not linked (no column with feature names)"
      } else {
        # QuPath measurements are not counted, unless all features are
        counted <- setdiff(rownames(m$values), x$measurements)
        if (length(counted) == 0) counted <- rownames(m$values)
        sprintf(
          "  Feature metadata: %s columns; column \"%s\" matched %s of %s, by %s",
          format_count(ncol(m$values)), m$id_column,
          format_count(length(counted) - length(m$features_without_row)), count_text(length(counted), "feature"),
          metadata_by_label(m$by)
        )
      }
    },
    sprintf("  Scale: %s", scale),
    sprintf("  Messages: %s notes, %s warnings", levels[["note"]], levels[["warning"]]),
    if (length(x$needs) > 0) sprintf("  Still needed: %s", paste(needs[x$needs], collapse = "; ")),
    sep = "\n"
  )
  invisible(x)
}
