#' Build the dataset for the app
#'
#' Like [build_dataset()], but it never stops: the app needs a dataset to
#' show, or a calm message saying what is missing. The image and the ROI
#' file are needed; the project file and the table are optional. Or a
#' SpatialData file, read again for the image chosen (see
#' `spatialdata_image()`). A choice
#' made in the app that cannot be used (e.g. a typed downsample factor of
#' 0) becomes a problem message, and the dataset is built without it:
#' first without the typed numbers (scale values and pseudo count), then
#' without any choice.
#'
#' @param parts The readers' results: `image`, `rois`, `project`, `table`
#'   (each `NULL` if not uploaded or not readable), or `spatialdata`; the
#'   optional `metadata` (a feature metadata table); and
#'   `source` ("qupath" or "spatialdata", for the message when a file is
#'   missing).
#' @param choices Choices made in the app: `id_source`, `id_column`,
#'   `feature_names`, `log2`, `quantity`, `image_name`, `metadata_column`, `downscale`, `pixel_size_um`,
#'   `pseudo_count` (`NULL` if not made), and
#'   `column_types` (features switched between number and category, e.g.
#'   `list(Score = "category")`; switches for features that are not in
#'   the data, e.g. after a new table, are left out quietly).
#' @inheritParams build_dataset
#'
#' @return A list: `dataset` (or `NULL`) and `messages` (the dataset's,
#'   plus a problem if a choice was left out).
#' @noRd
app_dataset <- function(parts, choices = list(), limits = upload_limits()) {
  spatialdata <- !is.null(parts$spatialdata)
  if (!spatialdata && (is.null(parts$image) || is.null(parts$rois))) {
    return(list(dataset = NULL, messages = new_messages("note", text_upload_needed(parts$source %||% "qupath"))))
  }
  types <- unlist(choices$column_types)
  build <- function(choices) {
    tryCatch(
      {
        dataset <- if (spatialdata) {
          build_dataset(
            spatialdata = spatialdata_image(parts$spatialdata, choices$image_name, limits),
            pixel_size_um = choices$pixel_size_um,
            log2 = isTRUE(choices$log2), pseudo_count = choices$pseudo_count,
            metadata = parts$metadata, metadata_column = choices$metadata_column, limits = limits
          )
        } else {
          build_dataset(
            parts$image, parts$rois, parts$project, parts$table,
            id_source = choices$id_source, id_column = choices$id_column,
            image_name = choices$image_name, downscale = choices$downscale,
            pixel_size_um = choices$pixel_size_um,
            feature_names = choices$feature_names, log2 = isTRUE(choices$log2),
            quantity = choices$quantity,
            metadata = parts$metadata, metadata_column = choices$metadata_column, limits = limits
          )
        }
        set_column_types(dataset, types[names(types) %in% names(dataset$features)])
      },
      roiprot_problem = function(e) conditionMessage(e)
    )
  }
  dataset <- build(choices)
  if (!is.character(dataset)) return(list(dataset = dataset, messages = dataset$messages))

  problem <- text_choice_not_used(dataset)
  for (fewer in list(choices[setdiff(names(choices), c("downscale", "pixel_size_um", "pseudo_count"))], list())) {
    dataset <- build(fewer)
    if (!is.character(dataset)) {
      return(list(dataset = dataset, messages = add_message(dataset$messages, "problem", problem)))
    }
  }
  list(dataset = NULL, messages = new_messages("problem", dataset))
}

#' A SpatialData file read for the image chosen
#'
#' The upload reads a SpatialData file once, with its first image. Another
#' image is read from the same file (its `path`, see `mod_upload_server()`);
#' the same image, no choice, or an image the file does not have gives the
#' part as it is.
#'
#' @param part The upload's result of [read_spatialdata()], with `path`;
#'   or `NULL`.
#' @param image_name The image chosen, or `NULL`.
#' @return The part for that image (with `path`), or the result of
#'   `read_safely()` with its problem.
#' @noRd
spatialdata_image <- function(part, image_name, limits = upload_limits()) {
  info <- part$spatialdata
  if (is.null(part) || is.null(image_name) || is.na(image_name) || is.null(part$path) ||
    identical(image_name, info$image_name) || !image_name %in% info$image_names) {
    return(part)
  }
  result <- read_safely(read_spatialdata(part$path, image_name, limits))
  if (!is.null(result$image)) result$path <- part$path
  result
}

#' The features as choices for a list: shown by their label (e.g. a
#' protein with its gene and protein group), chosen by their name
#'
#' @param dataset A dataset, or `NULL`.
#' @return A character vector of feature names, named by label.
#' @noRd
feature_choices <- function(dataset) {
  features <- names(dataset$features)
  if (length(features) == 0) return(character())
  labels <- dataset$feature_labels[features]
  labels[is.na(labels)] <- features[is.na(labels)]
  stats::setNames(features, labels)
}

#' Features renamed between two datasets
#'
#' When the names of a Spectronaut report's proteins come from another
#' column, the same protein has a new name. Its key (see
#' `build_dataset()`) stays the same.
#'
#' @param old_keys,new_keys `feature_keys` of the dataset before and now
#'   (`NULL` for none).
#' @return The new names, named by the old ones; only features whose name
#'   changed.
#' @noRd
renamed_features <- function(old_keys, new_keys) {
  common <- intersect(old_keys, new_keys)
  # e.g. no dataset now: nothing renamed
  if (length(common) == 0) return(stats::setNames(character(), character()))
  from <- names(old_keys)[match(common, old_keys)]
  to <- names(new_keys)[match(common, new_keys)]
  changed <- from != to
  stats::setNames(to[changed], from[changed])
}

#' Feature names, or a list named by feature, with renamed features'
#' new names (see `renamed_features()`)
#' @noRd
rename_features <- function(x, renamed, names_of = FALSE) {
  if (length(renamed) == 0 || length(x) == 0) return(x)
  swap <- function(v) ifelse(v %in% names(renamed), renamed[v], v)
  if (names_of) {
    names(x) <- swap(names(x))
  } else {
    x <- unname(swap(x))
  }
  x
}
