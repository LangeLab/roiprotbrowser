#' One ROI's details
#'
#' What the popup shows when an ROI is clicked (#27): how many features
#' have a value in this ROI and how many are missing, the value of the
#' feature shown and its place among the ROIs, and the number features
#' with the highest and lowest values in this ROI, by the ROI's own values
#' (most and least abundant; not compared with the other ROIs).
#'
#' The counts and the lists are about the table's features: the QuPath
#' measurements (areas, cell counts) are left out, since their sizes have
#' nothing to do with the table's values, unless there is no table (then
#' they are the features). The feature shown is given whatever it is.
#'
#' Values are the dataset's, as on the map: log2 when the dataset was
#' built with `log2 = TRUE`; the order is the same either way. Category
#' features are counted but not ranked. When the ROI has fewer than `2 * n`
#' number features with a value, the lowest list holds only those not in
#' the highest list, so no feature is listed twice. Ties keep the
#' features' order by name.
#'
#' @param dataset A dataset from [build_dataset()].
#' @param roi_id The ROI's ID.
#' @param feature The feature shown on the map, or `NA`.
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
#'   * `n_categories`: the number of category features (not ranked);
#'   * `shown`: `NULL` without a feature, else `feature`, `type`, `value`,
#'     and for a number with a value `rank` (1 for the highest, ties
#'     share the best rank) and `of` (the ROIs with an ID and a value);
#'   * `highest`, `lowest`: data frames with `feature` and `value`.
#' @export
#' @examples
#' \dontrun{
#' roi_summary(dataset, "tumor_1", feature = "Cd3e")
#' }
roi_summary <- function(dataset, roi_id, feature = NA_character_, n = 10) {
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
  values <- stats::setNames(as.numeric(unlist(in_roi[number])), number)
  by_name <- order(number, method = "radix")
  values <- values[by_name]
  high <- values[order(values, decreasing = TRUE, method = "radix")][seq_len(min(n, length(values)))]
  rest <- values[setdiff(names(values), names(high))]
  low <- rest[order(rest, method = "radix")][seq_len(min(n, length(rest)))]

  keys <- dataset$feature_keys[names_all]
  list(
    id = ids[row],
    in_table = !isTRUE(ids[row] %in% dataset$matching$rois_without_row),
    n_features = length(names_all),
    n_values = sum(has_value),
    n_missing = sum(!has_value),
    n_measurements = length(measured),
    proteins = length(keys) > 0 && all(startsWith(as.character(keys), "protein:") %in% TRUE),
    log2 = isTRUE(dataset$table$log2),
    n_categories = sum(types == "category"),
    shown = shown_feature(dataset, row, feature),
    highest = data.frame(feature = names(high), value = unname(high)),
    lowest = data.frame(feature = names(low), value = unname(low))
  )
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
