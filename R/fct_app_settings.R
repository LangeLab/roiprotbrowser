#' Settings from the app's controls
#'
#' Like [figure_settings()], but it never stops: a value that cannot be
#' used (e.g. a figure width typed as 0, or a color range with the min
#' above the max) is left out, the figure uses the default for it, and a
#' problem message says so. So a typing slip never hides the figure.
#'
#' @param view,style,color_range,legend_titles,labels,italic_titles As for
#'   [figure_settings()]: the settings the controls set. In `style` and
#'   `labels`, a `NULL` value (a control not in the page yet) keeps its
#'   default; in `view`, a `NULL` crop means the whole image.
#'
#' @return A list: `settings` (complete, as from [figure_settings()]) and
#'   `messages` (see `new_messages()`).
#' @noRd
app_settings <- function(view = list(), style = list(), color_range = list(), legend_titles = list(),
                         labels = list(), italic_titles = character()) {
  specs <- setting_specs()
  messages <- new_messages()
  given <- list(
    view = view,
    style = Filter(Negate(is.null), style),
    labels = Filter(Negate(is.null), labels)
  )
  for (group in names(given)) {
    for (name in names(given[[group]])) {
      spec <- specs[[group]][[name]]
      value <- spec$tidy(given[[group]][[name]])
      if (spec$ok(value)) {
        given[[group]][name] <- list(value) # keeps a NULL crop
      } else {
        messages <- add_message(messages, "problem", text_control_not_used(spec$label, spec$rule))
        given[[group]][[name]] <- NULL
      }
    }
  }

  range <- list()
  for (feature in names(color_range)) {
    checked <- check_color_range(color_range[feature])
    if (length(checked$problems) == 0) {
      range[feature] <- checked$value
    } else {
      messages <- add_message(messages, "problem", text_color_range_not_used(feature))
    }
  }

  titles <- spec_legend_titles()
  legend_titles <- titles$tidy(legend_titles)
  if (!titles$ok(legend_titles)) {
    messages <- add_message(messages, "problem", text_control_not_used(titles$label, titles$rule))
    legend_titles <- titles$default
  }

  italic <- spec_italic_titles()
  italic_titles <- italic$tidy(italic_titles)
  if (!italic$ok(italic_titles)) {
    messages <- add_message(messages, "problem", text_control_not_used(italic$label, italic$rule))
    italic_titles <- italic$default
  }

  settings <- figure_settings(
    view = given$view, style = given$style, color_range = range, legend_titles = legend_titles, labels = given$labels,
    italic_titles = italic_titles
  )
  list(settings = settings, messages = messages)
}

#' The crop for what the browser shows ("Crop to this view")
#'
#' The browser sends which part of the image is in view, as fractions of
#' the image as it is drawn now, counted from its left and top edges. They
#' are below 0 or above 1 where the view shows more than the image (e.g.
#' the legend, or no zoom at all).
#'
#' @param view `list(left, right, top, bottom)`, fractions.
#' @param area The area the figure shows now, from `crop_area()`.
#' @param dataset Anything with `image$width` and `image$height` (a
#'   dataset, or `list(image = <read_image() result>)`).
#'
#' @return The new crop, `list(x_min, x_max, y_min, y_max)` in image
#'   pixels (y counted from the bottom, widened to whole pixels), or
#'   `NULL` when it is the whole image. If no part of the image is in view,
#'   the area does not change.
#' @noRd
view_to_crop <- function(view, area, dataset) {
  part <- lapply(view[c("left", "right", "top", "bottom")], function(v) min(max(round(as.numeric(v), 6), 0), 1))
  if (part$left >= part$right || part$top >= part$bottom) part <- list(left = 0, right = 1, top = 0, bottom = 1)
  width <- area$x_max - area$x_min
  height <- area$y_max - area$y_min
  crop <- list(
    x_min = area$x_min + part$left * width,
    x_max = area$x_min + part$right * width,
    y_min = area$y_max - part$bottom * height,
    y_max = area$y_max - part$top * height
  )
  whole_or_crop(crop_area(dataset, lapply(crop, round, 6)), dataset)
}

#' The crop from typed edges
#'
#' @param edges `list(left, right, bottom, top)`, in image pixels (y
#'   counted from the bottom); empty fields are `NA`.
#' @inheritParams view_to_crop
#'
#' @return A list: `crop` (as from `view_to_crop()`; `NULL` for the whole
#'   image) and `message` (`NULL`, or why the edges cannot be used; then
#'   `crop` is not given).
#' @noRd
typed_crop <- function(edges, dataset) {
  values <- vapply(edges[c("left", "right", "bottom", "top")], function(v) {
    if (length(v) == 1 && is.numeric(v)) as.numeric(v) else NA_real_
  }, numeric(1))
  bad <- list(message = text_crop_not_used(dataset$image$width, dataset$image$height))
  if (anyNA(values) || values[["left"]] >= values[["right"]] || values[["bottom"]] >= values[["top"]]) return(bad)
  crop <- list(x_min = values[["left"]], x_max = values[["right"]], y_min = values[["bottom"]], y_max = values[["top"]])
  area <- tryCatch(crop_area(dataset, crop), roiprot_problem = function(e) NULL)
  if (is.null(area)) return(bad)
  list(crop = whole_or_crop(area, dataset), message = NULL)
}

#' `NULL` when an area is the whole image, else the area
#' @noRd
whole_or_crop <- function(area, dataset) {
  if (identical(area, crop_area(dataset, NULL))) NULL else area
}
