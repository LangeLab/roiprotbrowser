#' One ROI's details
#'
#' What the popup shows when an ROI is clicked (#27): how many features
#' have a value in this ROI and how many are missing, the value of the
#' feature shown and its place among the ROIs, the number features most
#' above the other ROIs, and the number features with the highest values
#' in this ROI.
#'
#' **Most above the other ROIs** (`above_others`): each number feature's
#' value in this ROI against the median of the other ROIs with a value
#' (the other ROIs with an ID and a table row). For a Spectronaut report
#' this is the log2 fold change (the log2 of the values is taken when the
#' dataset is not log2 already; a value of 0 or less has no log2 and is
#' left out). For another table, whose scale the app does not know, it is
#' the difference in the table's values (so log values work best). A
#' feature is listed only if it is above that median and has a value in
#' at least half of the other ROIs, so a feature found in only one or two
#' ROIs does not top the list on noise.
#'
#' **Highest in this ROI** (`highest`): by the ROI's own values (for
#' proteins, the most abundant), as on the map. These are much the same in
#' every ROI, hence the list above. The lowest values are not listed
#' (dropped Nov 9, 2026): for proteins they are the ones near the
#' detection limit, the noisiest.
#'
#' The counts and the lists are about the table's features: the QuPath
#' measurements (areas, cell counts) are left out, since their sizes have
#' nothing to do with the table's values, unless there is no table (then
#' they are the features). The feature shown is given whatever it is.
#'
#' Values are the dataset's, as on the map: log2 when the dataset was
#' built with `log2 = TRUE`; the order is the same either way. Category
#' features are counted but not ranked. Ties keep the features' order by
#' name.
#'
#' @param dataset A dataset from [build_dataset()].
#' @param roi_id The ROI's ID.
#' @param feature The feature shown on the map, or `NA`.
#' @param marker The feature shown as a marker (#39), or `NA`.
#' @param n How many features in each list.
#'
#' @return `NULL` if no ROI has this ID; otherwise a list with
#'   * `id`: the ROI ID;
#'   * `in_table`: `FALSE` if the ROI has no row in the feature table;
#'   * `n_features`, `n_values`, `n_missing`: the number of features, and
#'     of those with and without a value in this ROI;
#'   * `n_measurements`: the number of QuPath measurements left out;
#'   * `proteins`: `TRUE` if every feature is a protein of a Spectronaut
#'     report (so the popup can say "proteins");
#'   * `log2`: `TRUE` if the values are log2;
#'   * `fold_change`: `TRUE` if `above_others` is a log2 fold change (a
#'     Spectronaut report), `FALSE` if it is a difference in values;
#'   * `n_categories`: the number of category features (not ranked);
#'   * `shown`: `NULL` without a feature, else `feature`, `type`, `value`,
#'     and for a number with a value `rank` (1 for the highest, ties
#'     share the best rank) and `of` (the ROIs with an ID and a value);
#'   * `marker`: the same for the marker feature; `NULL` without one, or
#'     when it is the feature shown;
#'   * `above_others`: a data frame with `feature`, `value` (in this ROI,
#'     as on the map), `median` (of the other ROIs, on the same scale as
#'     `value`) and `above` (the log2 fold change or the difference),
#'     largest first;
#'   * `highest`: a data frame with `feature` and `value`, highest first.
#' @export
#' @examples
#' \dontrun{
#' roi_summary(dataset, "tumor_1", feature = "Cd3e")
#' }
roi_summary <- function(dataset, roi_id, feature = NA_character_, n = 10, marker = NA_character_) {
  ids <- dataset$rois$id
  row <- if (length(roi_id) == 1 && !is.na(roi_id)) match(roi_id, ids) else NA_integer_
  if (is.na(row)) return(NULL)
  features <- dataset$features
  measured <- intersect(dataset$measurements, names(features))
  if (length(measured) == ncol(features)) measured <- character() # no table
  features <- features[setdiff(names(features), measured)]
  names_all <- names(features)
  types <- unlist(dataset$column_types)[names_all]
  in_roi <- lapply(features, `[[`, row)
  has_value <- !vapply(in_roi, is.na, logical(1))

  number <- names_all[types == "number" & has_value]
  number <- sort_text(number)
  values <- stats::setNames(as.numeric(unlist(in_roi[number])), number)
  high <- values[order(values, decreasing = TRUE, method = "radix")][seq_len(min(n, length(values)))]

  without_row <- dataset$matching$rois_without_row
  fold_change <- identical(dataset$table$format, "spectronaut")
  log2_values <- isTRUE(dataset$table$log2)
  others <- setdiff(which(!is.na(ids) & !ids %in% without_row), row)
  above <- above_other_rois(features[number], row, others, n, log = fold_change && !log2_values)

  keys <- dataset$feature_keys[names_all]
  list(
    id = ids[row],
    in_table = !isTRUE(ids[row] %in% without_row),
    n_features = length(names_all),
    n_values = sum(has_value),
    n_missing = sum(!has_value),
    n_measurements = length(measured),
    proteins = length(keys) > 0 && all(startsWith(as.character(keys), "protein:") %in% TRUE),
    log2 = log2_values,
    fold_change = fold_change,
    n_categories = sum(types == "category"),
    shown = shown_feature(dataset, row, feature),
    marker = if (!identical(marker, feature)) shown_feature(dataset, row, marker),
    above_others = above,
    highest = data.frame(feature = names(high), value = unname(high))
  )
}

#' The number features most above the other ROIs, in one ROI
#'
#' @param features The number features with a value in this ROI (columns,
#'   one value per ROI), in name order.
#' @param row This ROI's row.
#' @param others The rows of the other ROIs to compare with.
#' @param n How many to list.
#' @param log `TRUE` to compare the log2 of the values (values of 0 or less
#'   are left out); the median is then given back on the values' scale.
#' @return A data frame with `feature`, `value`, `median` and `above`,
#'   largest `above` first; only features above the median, with a value
#'   in at least half of the other ROIs.
#' @noRd
above_other_rois <- function(features, row, others, n, log = FALSE) {
  empty <- data.frame(feature = character(), value = numeric(), median = numeric(), above = numeric())
  if (length(features) == 0 || length(others) == 0) return(empty)
  needed <- max(1, ceiling(length(others) / 2))
  # one matrix (ROIs x features) and the medians of all columns at once
  # (a median per feature took about 0.15 s for 4,500 proteins)
  m <- vapply(features, as.numeric, numeric(length(features[[1]])))
  if (!is.matrix(m)) m <- matrix(m, ncol = length(features), dimnames = list(NULL, names(features)))
  if (log) {
    m[!is.na(m) & m <= 0] <- NA
    m <- log2(m)
  }
  here <- m[row, ]
  medians <- column_medians(m[others, , drop = FALSE])
  counts <- colSums(!is.na(m[others, , drop = FALSE]))
  diffs <- here - medians
  diffs[counts < needed] <- NA
  keep <- names(features)[!is.na(diffs) & diffs > 0]
  if (length(keep) == 0) return(empty)
  top <- keep[order(diffs[keep], decreasing = TRUE, method = "radix")][seq_len(min(n, length(keep)))]
  data.frame(
    feature = top,
    value = vapply(top, function(f) as.numeric(features[[f]][[row]]), numeric(1), USE.NAMES = FALSE),
    median = unname(if (log) 2^medians[top] else medians[top]),
    above = unname(diffs[top])
  )
}

#' The median of each column of a matrix, without its missing values (`NA`
#' for a column without values), all columns at once
#' @noRd
column_medians <- function(m) {
  k <- colSums(!is.na(m))
  # each column sorted, missing values last
  sorted <- matrix(m[order(col(m), m, na.last = TRUE)], nrow = nrow(m))
  start <- (seq_len(ncol(m)) - 1) * nrow(m)
  low <- sorted[start + pmax((k + 1) %/% 2, 1)]
  high <- sorted[start + pmax(k %/% 2 + 1, 1)]
  medians <- (low + high) / 2
  medians[k == 0] <- NA
  stats::setNames(medians, colnames(m))
}

#' The feature shown on the map, in one ROI: its value and, for a number,
#' its place among the ROIs with an ID and a value
#' @noRd
shown_feature <- function(dataset, row, feature) {
  if (length(feature) != 1 || is.na(feature) || !feature %in% names(dataset$features)) return(NULL)
  all_values <- dataset$features[[feature]]
  value <- all_values[[row]]
  type <- dataset$column_types[[feature]]
  shown <- list(feature = feature, type = type, value = value, rank = NA_integer_, of = NA_integer_)
  if (type == "number" && !is.na(value)) {
    others <- all_values[!is.na(dataset$rois$id) & !is.na(all_values)]
    shown$rank <- sum(others > value) + 1L
    shown$of <- length(others)
  }
  shown
}
