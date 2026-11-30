#' Settings for the figure
#'
#' All settings that [make_figure()] uses, as plain numbers and text, with
#' defaults. They are grouped like the saved app project file, so they can
#' be written as JSON as they are. Only the settings to change need to be
#' given; the rest keep their defaults. Bad values stop with a message
#' that names the setting and what it must be.
#'
#' @section `view`:
#' * `feature`: the feature that colors the ROIs (a column of
#'   `dataset$features`); `NA` colors every ROI in the missing-value color.
#' * `marker_feature`: a second feature, shown as a marker inside each ROI
#'   with an ID that has a value for it, colored by that value (e.g. a
#'   phosphosite normalized to its protein, next to the protein that colors
#'   the ROIs); `NA` (default) for no marker. Its color range and legend
#'   title are the feature's own, as when it colors the ROIs.
#' * `unit`: the unit of the values (e.g. "log2 intensity", "z-score"),
#'   shown under the legend title in smaller text, and after the value on
#'   hover and in the ROI's popup; `NA` or "" (default) for none. One unit
#'   for whichever feature colors the ROIs, not one per feature.
#'   `marker_unit`: the same for the marker's legend and values.
#' * `crop`:`NULL` for the whole image, or the area to show, in image
#'   pixels: `list(x_min, x_max, y_min, y_max)`, x counted from the left
#'   and y from the bottom, as the ROI shapes in the dataset. It is widened
#'   to whole pixels.
#'
#' @section `style`:
#' * `image_opacity` (0 to 1, default 1) and `background_color` (shown
#'   through the image when it is see-through; default "black").
#' * `invert` (like a photo negative) and `grayscale`: `TRUE` or `FALSE`.
#' * `roi_opacity` (0 to 1, default 0.8), `outline_color` (default
#'   "white"), `outline_width_pt` (in points; default 0, no outline).
#' * `show_no_id`: draw the annotations without an ID (e.g. a tissue
#'   outline) in the missing-value color, or hide them.
#' * `number_palette`: for number features: "viridis", "magma",
#'   "inferno", "plasma", "cividis", "rocket", "mako", "turbo", "Blues",
#'   "Greens", "Reds", "Purples", "Greys", "YlOrRd", "YlGnBu", "RdBu",
#'   "RdYlBu", "PuOr", "BrBG" or "Spectral". `reverse_palette` turns it
#'   around (high values get the low colors).
#' * `category_palette`: for category features: "Okabe-Ito", "Set1",
#'   "Set2", "Dark2", "Paired", "Set3" or "Hues" (any number of colors).
#' * `missing_color`: for ROIs without a value (default "grey60").
#'   `hide_missing`: `TRUE` hides the ROIs without a value for the feature,
#'   and their labels (default `FALSE`). It applies only when a feature is
#'   chosen; annotations without an ID follow `show_no_id`.
#' * The marker (see `view$marker_feature`): `marker_shape` ("dot",
#'   "square", "triangle" or "diamond"), `marker_size_pt` (its width in
#'   points, default 6), `marker_outline_color` (default "grey10", so it
#'   stands out on any fill; `NA` for none). `marker_number_palette`: one
#'   of the number palettes, or "auto" (default): "RdBu", blue below 0 and
#'   red above, centered on 0, when the values are both below and above 0
#'   (e.g. a site normalized to its protein), otherwise "viridis". A color
#'   range set for the feature replaces the centered one.
#'   `marker_reverse_palette` turns it around. `marker_category_palette`:
#'   one of the category palettes.
#' * `legend`, `scale_bar`: `TRUE` or `FALSE`. The scale bar is drawn
#'   only when the pixel size is known. `scale_bar_um`: its length in
#'   \eqn{\mu}m, or `NA` to choose one that fits; `scale_bar_position`
#'   ("bottom right", "bottom left", "top right", "top left") and
#'   `scale_bar_color`.
#' * The legend (#44): `legend_title_size_pt` (its title's size; the
#'   unit under it is 80% of it) and `legend_text_size_pt` (its numbers
#'   and category names), in points, or `NA` (default) to follow
#'   `font_size_pt`. `legend_bar_length_mm` and `legend_bar_thickness_mm`:
#'   the color bar's length (along the bar) and thickness (across it), in
#'   mm, or `NA` (default) for ggplot2's size; a category legend's keys
#'   are squares the size of the thickness. Both legends (the fill's and
#'   the marker's) follow them.
#' * `font`: "Liberation Sans" (like Arial) or "Liberation Serif" (like
#'   Times New Roman); both ship with the app. `font_size_pt`: for the
#'   legend (unless its own sizes are set) and the scale bar, in points.
#' * `width_mm`, `height_mm`: the figure's print size. Fonts and lines
#'   are designed for this size.
#' * `dpi` (dots per inch, default 300) and `export_format` ("png",
#'   "tiff", "pdf" or "svg"; default "png"): for exported files (see
#'   [export_figure()]). The dpi sets the pixels of a PNG or TIFF file,
#'   and of the image inside a PDF or SVG file.
#'
#' @section `color_range`:
#' Min and max of the color range for number features, per feature:
#' `list(Gls = list(min = 0, max = 10))`. Values outside get the end
#' colors. A feature that is not listed, or `NA` for min or max, uses the
#' range of its values.
#'
#' @section `legend_titles`:
#' Edited legend titles, per feature: `list(Gls = "Gls (log2)")`. A
#' feature that is not listed, or has an empty text, gets its own name as
#' the title.
#'
#' @section `italic_titles`:
#' The features whose legend title is in italics (e.g. genes and
#' transcripts), a character vector: `c("Gls", "Vim")`; default none. The
#' whole title is in italics; the unit under it is not. Kept per feature,
#' as the legend titles.
#'
#' @section `labels`:
#' * `show`: "none" (default), "id", "value" or "id and value".
#' * `texts`: edited label texts that replace the default, per ROI ID:
#'   `list(roi_1 = "Tumor A")`. An empty text hides that label.
#' * `seed`: a whole number. Labels are placed so they do not overlap,
#'   which involves chance; the same seed always gives the same placement.
#' * `font`, `font_size_pt`, `color` and `halo_color` (an outline around
#'   the letters, which helps on busy images; default `NA`, none).
#'
#' @section `batch`:
#' * `features`: the features for [export_figures()], one file each (a
#'   character vector; default none).
#'
#' Colors are R color names (e.g. "white", "grey60") or codes such as
#' "#FF0000".
#'
#' @param view,style,color_range,legend_titles,labels,batch Named lists of
#'   the settings to change (see the sections below).
#' @param italic_titles The features with a legend title in italics (see
#'   the section below).
#'
#' @return A named list with the groups `view`, `style`, `color_range`,
#'   `legend_titles`, `italic_titles`, `labels` and `batch`, every setting
#'   filled in.
#' @export
#' @examples
#' figure_settings(
#'   view = list(feature = "Gls"),
#'   style = list(number_palette = "magma", roi_opacity = 0.6),
#'   legend_titles = list(Gls = "Gls (log2)"),
#'   labels = list(show = "id")
#' )
figure_settings <- function(view = list(), style = list(), color_range = list(), legend_titles = list(),
                            labels = list(), batch = list(), italic_titles = character()) {
  check_figure_settings(list(
    view = view, style = style, color_range = color_range, legend_titles = legend_titles,
    italic_titles = italic_titles, labels = labels, batch = batch
  ))
}

#' The groups of the settings, in order
#' @noRd
settings_groups <- function() c("view", "style", "color_range", "legend_titles", "italic_titles", "labels", "batch")

#' Check settings and fill in the defaults
#'
#' Used for settings from [figure_settings()] and for settings read back
#' from a saved file (JSON `null` is read as `NULL` and treated like `NA`).
#' Every bad value is reported, in one problem.
#'
#' @param settings A named list of groups, as from [figure_settings()];
#'   missing groups and settings get their defaults.
#' @return The settings, complete and in a fixed order.
#' @noRd
check_figure_settings <- function(settings) {
  if (!is.list(settings)) stop_problem(text_settings_not_list())
  specs <- setting_specs()
  problems <- vapply(setdiff(names(settings), settings_groups()), text_setting_unknown, "", USE.NAMES = FALSE)
  out <- list()

  for (group in names(specs)) {
    checked <- check_group(settings[[group]], specs[[group]], group)
    problems <- c(problems, checked$problems)
    out[[group]] <- checked$value
  }

  range <- check_color_range(settings$color_range)
  problems <- c(problems, range$problems)
  out$color_range <- range$value

  titles <- spec_legend_titles()
  value <- titles$tidy(settings$legend_titles)
  if (!titles$ok(value)) {
    problems <- c(problems, text_setting_bad(titles$label, "legend_titles", titles$rule))
    value <- titles$default
  }
  out$legend_titles <- value

  italic <- spec_italic_titles()
  value <- italic$tidy(settings$italic_titles)
  if (!italic$ok(value)) {
    problems <- c(problems, text_setting_bad(italic$label, "italic_titles", italic$rule))
    value <- italic$default
  }
  out$italic_titles <- value
  out <- out[settings_groups()]

  if (length(problems) > 0) stop_problem(paste(problems, collapse = "\n"))
  out
}

#' Check one group of settings against its specs
#'
#' @param given The values given: a named list, or `NULL`.
#' @param specs The specs of the group (see `setting_specs()`).
#' @param group The group's name, for messages.
#' @return A list: `value` (every setting in the specs' order; the default
#'   for a missing or bad value) and `problems` (texts).
#' @noRd
check_group <- function(given, specs, group) {
  problems <- character()
  if (is.null(given)) given <- list()
  if (!is.list(given) || (length(given) > 0 && is.null(names(given)))) {
    problems <- text_setting_group_bad(group)
    given <- list()
  }
  unknown <- setdiff(names(given), names(specs))
  problems <- c(problems, vapply(sprintf("%s$%s", group, unknown), text_setting_unknown, "", USE.NAMES = FALSE))
  value <- list()
  for (name in names(specs)) {
    spec <- specs[[name]]
    v <- if (name %in% names(given)) spec$tidy(given[[name]]) else spec$default
    if (!spec$ok(v)) {
      problems <- c(problems, text_setting_bad(spec$label, paste0(group, "$", name), spec$rule))
      v <- spec$default
    }
    # `[<-` keeps a NULL value (e.g. no crop), `[[<-` would drop it
    value[name] <- list(v)
  }
  list(value = value, problems = problems)
}

#' Every setting with its default and its check
#'
#' Each spec has a `label` (plain name for messages), a `default`, a
#' `rule` (what the value must be, for messages), `tidy` (makes values
#' read back from JSON the right type) and `ok` (`TRUE` if the value is
#' fine); colors also have `color = TRUE`.
#' @noRd
setting_specs <- function() {
  fonts <- names(shipped_fonts())
  list(
    view = list(
      feature = spec_text("feature", NA_character_),
      marker_feature = spec_text("second feature", NA_character_),
      unit = spec_text("unit", NA_character_),
      marker_unit = spec_text("unit of the second feature", NA_character_),
      crop = spec_crop()
    ),
    style = list(
      image_opacity = spec_number("image opacity", 1, 0, 1),
      background_color = spec_color("background color", "black"),
      invert = spec_flag("setting for inverting colors", FALSE),
      grayscale = spec_flag("grayscale setting", FALSE),
      roi_opacity = spec_number("ROI opacity", 0.8, 0, 1),
      outline_color = spec_color("outline color", "white"),
      outline_width_pt = spec_number("outline width", 0, 0, 10),
      show_no_id = spec_flag("setting for showing annotations without an ID", TRUE),
      number_palette = spec_choice("palette for numbers", "viridis", names(number_palettes())),
      reverse_palette = spec_flag("setting for reversing the palette for numbers", FALSE),
      category_palette = spec_choice("palette for categories", "Okabe-Ito", names(category_palettes())),
      missing_color = spec_color("missing-value color", "grey60"),
      hide_missing = spec_flag("setting for hiding ROIs without a value", FALSE),
      marker_shape = spec_choice("shape of the second feature", "dot", names(marker_shapes())),
      marker_size_pt = spec_number("size of the second feature", 6, 1, 30),
      marker_outline_color = spec_color("outline color of the second feature", "grey10", na_ok = TRUE),
      marker_number_palette = spec_choice(
        "palette for numbers of the second feature", "auto", c("auto", names(number_palettes()))
      ),
      marker_reverse_palette = spec_flag(
        "setting for reversing the palette for numbers of the second feature", FALSE
      ),
      marker_category_palette = spec_choice(
        "palette for categories of the second feature", "Okabe-Ito", names(category_palettes())
      ),
      legend = spec_flag("legend", TRUE),
      legend_title_size_pt = spec_number(
        "legend title size", NA_real_, 2, 72, na_ok = TRUE, rule = "a number from 2 to 72, or NA to follow the font size"
      ),
      legend_text_size_pt = spec_number(
        "legend text size", NA_real_, 2, 72, na_ok = TRUE, rule = "a number from 2 to 72, or NA to follow the font size"
      ),
      legend_bar_length_mm = spec_number(
        "legend bar length", NA_real_, 0, 1000,
        na_ok = TRUE, above_min = TRUE, rule = "a number greater than 0 and up to 1,000, or NA for the usual length"
      ),
      legend_bar_thickness_mm = spec_number(
        "legend bar thickness", NA_real_, 0, 1000,
        na_ok = TRUE, above_min = TRUE, rule = "a number greater than 0 and up to 1,000, or NA for the usual thickness"
      ),
      scale_bar = spec_flag("scale bar", TRUE),
      scale_bar_um = spec_number(
        "scale bar length", NA_real_, 0, Inf,
        na_ok = TRUE, above_min = TRUE, rule = "a number greater than 0, or NA to choose a length that fits"
      ),
      scale_bar_position = spec_choice(
        "scale bar position", "bottom right", c("bottom right", "bottom left", "top right", "top left")
      ),
      scale_bar_color = spec_color("scale bar color", "white"),
      font = spec_choice("font", fonts[1], fonts),
      font_size_pt = spec_number("font size", 8, 2, 72),
      width_mm = spec_number("figure width", 180, 10, 1000),
      height_mm = spec_number("figure height", 150, 10, 1000),
      dpi = spec_number("dpi", 300, 50, 2400, whole = TRUE),
      export_format = spec_choice("file format", "png", c("png", "tiff", "pdf", "svg"))
    ),
    labels = list(
      show = spec_choice("what labels show", "none", c("none", "id", "value", "id and value")),
      texts = spec_texts(),
      seed = spec_number("label seed", 1, 0, .Machine$integer.max, whole = TRUE),
      font = spec_choice("label font", fonts[1], fonts),
      font_size_pt = spec_number("label font size", 7, 2, 72),
      color = spec_color("label color", "white"),
      halo_color = spec_color("label outline color", NA_character_, na_ok = TRUE)
    ),
    batch = list(
      features = spec_features()
    )
  )
}

# ---- kinds of settings --------------------------------------------------------

#' A value read back from JSON `null`, or a lone `NA`, as `NA` of a type
#' @noRd
tidy_missing <- function(x, na) {
  if (is.null(x) || (length(x) == 1 && is.logical(x) && is.na(x))) na else x
}

is_one <- function(x) length(x) == 1 && !is.list(x)

spec_number <- function(label, default, min, max, whole = FALSE, na_ok = FALSE, above_min = FALSE, rule = NULL) {
  if (is.null(rule)) {
    rule <- sprintf("a %snumber from %s to %s", if (whole) "whole " else "", format_count(min), format_count(max))
  }
  list(
    label = label, default = default, rule = rule,
    tidy = function(x) {
      x <- tidy_missing(x, NA_real_)
      if (is.numeric(x)) as.numeric(x) else x
    },
    ok = function(x) {
      if (!is_one(x) || !is.numeric(x)) return(FALSE)
      if (is.na(x)) return(na_ok)
      is.finite(x) && (if (above_min) x > min else x >= min) && x <= max && (!whole || x == round(x))
    }
  )
}

spec_flag <- function(label, default) {
  list(
    label = label, default = default, rule = "TRUE or FALSE",
    tidy = identity,
    ok = function(x) is_one(x) && is.logical(x) && !is.na(x)
  )
}

spec_choice <- function(label, default, choices, na_ok = FALSE) {
  list(
    label = label, default = default,
    rule = paste0("one of: ", paste0("\"", choices, "\"", collapse = ", "), if (na_ok) ", or NA for none"),
    tidy = if (na_ok) function(x) tidy_missing(x, NA_character_) else identity,
    ok = function(x) is_one(x) && is.character(x) && (x %in% choices || (na_ok && is.na(x)))
  )
}

spec_color <- function(label, default, na_ok = FALSE) {
  list(
    label = label, default = default, color = TRUE,
    rule = paste0(
      "a color name (e.g. \"white\") or code (e.g. \"#FF0000\")", if (na_ok) ", or NA for none" else ""
    ),
    tidy = function(x) tidy_missing(x, NA_character_),
    ok = function(x) {
      if (!is_one(x) || !is.character(x)) return(FALSE)
      if (is.na(x)) return(na_ok)
      is_color(x)
    }
  )
}

spec_text <- function(label, default) {
  list(
    label = label, default = default, rule = "a single text, or NA for none",
    tidy = function(x) tidy_missing(x, NA_character_),
    ok = function(x) is_one(x) && is.character(x)
  )
}

spec_crop <- function() {
  corners <- c("x_min", "x_max", "y_min", "y_max")
  list(
    label = "crop", default = NULL,
    rule = paste(
      "NULL for the whole image, or list(x_min, x_max, y_min, y_max) in image pixels,",
      "with x_min below x_max and y_min below y_max"
    ),
    tidy = function(x) {
      if (length(x) == 0) return(NULL)
      if (is.numeric(x)) x <- as.list(x)
      if (is.list(x) && setequal(names(x), corners)) {
        x <- lapply(x[corners], function(v) {
          v <- tidy_missing(v, NA_real_)
          if (is.numeric(v)) as.numeric(v) else v
        })
      }
      x
    },
    ok = function(x) {
      if (is.null(x)) return(TRUE)
      is.list(x) && identical(names(x), corners) &&
        all(vapply(x, function(v) is_one(v) && is.numeric(v) && is.finite(v), logical(1))) &&
        x$x_min < x$x_max && x$y_min < x$y_max
    }
  )
}

spec_features <- function(label = "features for several figures") {
  list(
    label = label, default = character(),
    rule = "a list of feature names, each once",
    tidy = function(x) {
      if (length(x) == 0) return(character())
      if (is.list(x) && all(vapply(x, function(v) is_one(v) && is.character(v), logical(1)))) x <- unlist(x, use.names = FALSE)
      if (is.character(x)) unname(x) else x
    },
    ok = function(x) is.character(x) && !anyNA(x) && !anyDuplicated(x)
  )
}

spec_texts <- function(label = "edited label texts",
                       rule = "a list of texts named by ROI ID, e.g. list(roi_1 = \"Tumor A\")") {
  list(
    label = label, default = list(), rule = rule,
    tidy = function(x) if (length(x) == 0) list() else as.list(x),
    ok = function(x) {
      length(x) == 0 || (
        !is.null(names(x)) && all(names(x) != "") && !anyDuplicated(names(x)) &&
          all(vapply(x, function(v) is_one(v) && is.character(v) && !is.na(v), logical(1)))
      )
    }
  )
}

spec_legend_titles <- function() {
  spec_texts("legend titles", "a list of texts named by feature, e.g. list(Gls = \"Gls (log2)\")")
}

#' The features with a legend title in italics
#' @noRd
spec_italic_titles <- function() spec_features("legend titles in italics")

#' Whether a feature's legend title is in italics
#' @noRd
italic_title <- function(settings, feature) isTRUE(feature %in% settings$italic_titles)

#' The legend title for a feature: the edited one, or the feature's name
#' @noRd
legend_title <- function(settings, feature) {
  title <- settings$legend_titles[[feature]]
  if (is.null(title) || !nzchar(title)) feature else title
}

#' A unit as shown (#42): without spaces at its ends; "" for none (`NA`,
#' `NULL` or only spaces)
#' @noRd
unit_text <- function(unit) {
  if (length(unit) != 1 || is.na(unit)) return("")
  trimws(unit)
}

#' Is this a color R knows?
#' @noRd
is_color <- function(x) {
  tryCatch(
    {
      grDevices::col2rgb(x)
      TRUE
    },
    error = function(e) FALSE
  )
}

#' A color as its code, e.g. "#FFFFFF" for "white"; `NA` stays `NA`
#' @noRd
color_code <- function(x) {
  if (is.na(x)) return(x)
  v <- grDevices::col2rgb(x, alpha = TRUE)[, 1]
  if (v[4] == 255) grDevices::rgb(v[1], v[2], v[3], maxColorValue = 255) else grDevices::rgb(v[1], v[2], v[3], v[4], maxColorValue = 255)
}

#' Check the color range: min and max per feature
#'
#' @param x A named list, one `list(min, max)` per feature, or `NULL`.
#' @return A list with the tidied `value` and the `problems` found.
#' @noRd
check_color_range <- function(x) {
  if (length(x) == 0) return(list(value = list(), problems = character()))
  if (!is.list(x) || is.null(names(x)) || any(names(x) == "") || anyDuplicated(names(x))) {
    return(list(value = list(), problems = text_color_range_bad()))
  }
  problems <- character()
  value <- list()
  for (feature in names(x)) {
    range <- x[[feature]]
    if (is.numeric(range)) range <- as.list(range)
    if (!is.list(range) || !all(names(range) %in% c("min", "max"))) {
      problems <- c(problems, text_color_range_feature_bad(feature))
      next
    }
    range <- lapply(c(min = "min", max = "max"), function(end) tidy_missing(range[[end]], NA_real_))
    numbers <- all(vapply(range, function(v) is_one(v) && is.numeric(v) && !is.nan(v) && !is.infinite(v), logical(1)))
    if (!numbers || (!anyNA(unlist(range)) && range$min >= range$max)) {
      problems <- c(problems, text_color_range_feature_bad(feature))
      next
    }
    value[[feature]] <- lapply(range, as.numeric)
  }
  list(value = value, problems = problems)
}
