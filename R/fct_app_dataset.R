#' Build the dataset for the app
#'
#' Like [build_dataset()], but it never stops: the app needs a dataset to
#' show, or a calm message saying what is missing. The image and the ROI
#' file are needed; the project file and the table are optional. A choice
#' made in the app that cannot be used (e.g. a typed downscale factor of
#' 0) becomes a problem message, and the dataset is built without it:
#' first without the typed scale values, then without any choice.
#'
#' @param parts The readers' results: `image`, `rois`, `project`, `table`
#'   (each `NULL` if not uploaded or not readable).
#' @param choices Choices made in the app: `id_source`, `id_column`,
#'   `image_name`, `downscale`, `pixel_size_um` (`NULL` if not made), and
#'   `column_types` (features switched between number and category, e.g.
#'   `list(Score = "category")`; switches for features that are not in
#'   the data, e.g. after a new table, are left out quietly).
#' @inheritParams build_dataset
#'
#' @return A list: `dataset` (or `NULL`) and `messages` (the dataset's,
#'   plus a problem if a choice was left out).
#' @noRd
app_dataset <- function(parts, choices = list(), limits = upload_limits()) {
  if (is.null(parts$image) || is.null(parts$rois)) {
    return(list(dataset = NULL, messages = new_messages("note", text_upload_needed())))
  }
  types <- unlist(choices$column_types)
  build <- function(choices) {
    tryCatch(
      {
        dataset <- build_dataset(
          parts$image, parts$rois, parts$project, parts$table,
          id_source = choices$id_source, id_column = choices$id_column,
          image_name = choices$image_name, downscale = choices$downscale,
          pixel_size_um = choices$pixel_size_um, limits = limits
        )
        set_column_types(dataset, types[names(types) %in% names(dataset$features)])
      },
      roiprot_problem = function(e) conditionMessage(e)
    )
  }
  dataset <- build(choices)
  if (!is.character(dataset)) return(list(dataset = dataset, messages = dataset$messages))

  problem <- text_choice_not_used(dataset)
  for (fewer in list(choices[setdiff(names(choices), c("downscale", "pixel_size_um"))], list())) {
    dataset <- build(fewer)
    if (!is.character(dataset)) {
      return(list(dataset = dataset, messages = add_message(dataset$messages, "problem", problem)))
    }
  }
  list(dataset = NULL, messages = new_messages("problem", dataset))
}
