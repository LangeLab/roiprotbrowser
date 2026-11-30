test_that("figure_settings() gives every setting a default, grouped like the saved file", {
  s <- figure_settings()
  expect_identical(names(s), c("view", "style", "color_range", "legend_titles", "italic_titles", "labels", "batch"))
  expect_identical(s$legend_titles, list())
  expect_identical(s$italic_titles, character())
  expect_false(s$style$hide_missing)
  expect_identical(names(s$view), c("feature", "marker_feature", "unit", "marker_unit", "crop"))
  # no units by default (#42)
  expect_true(is.na(s$view$unit))
  expect_true(is.na(s$view$marker_unit))
  expect_true(is.na(s$view$feature))
  # no marker by default; a dark-outlined dot, colored by an "auto" palette
  expect_true(is.na(s$view$marker_feature))
  expect_identical(s$style$marker_shape, "dot")
  expect_identical(s$style$marker_size_pt, 6)
  expect_identical(s$style$marker_outline_color, "grey10")
  expect_identical(s$style$marker_number_palette, "auto")
  expect_false(s$style$marker_reverse_palette)
  expect_identical(s$style$marker_category_palette, "Okabe-Ito")
  expect_null(s$view$crop)
  expect_identical(s$style$image_opacity, 1)
  expect_identical(s$style$number_palette, "viridis")
  expect_identical(s$style$font, "Liberation Sans")
  expect_identical(s$color_range, list())
  expect_identical(s$labels$show, "none")
  expect_identical(s$labels$seed, 1)
  expect_identical(s$style$dpi, 300)
  expect_identical(s$style$export_format, "png")
  expect_identical(s$batch$features, character())
})

test_that("the units are a text each, or none (#42)", {
  s <- figure_settings(view = list(unit = "log2 intensity", marker_unit = "log2 ratio"))
  expect_identical(s$view$unit, "log2 intensity")
  expect_identical(s$view$marker_unit, "log2 ratio")
  # JSON null is none
  expect_true(is.na(check_figure_settings(list(view = list(unit = NULL)))$view$unit))
  expect_error(figure_settings(view = list(unit = 2)), "view$unit", fixed = TRUE, class = "roiprot_problem")
  # as shown: no spaces at the ends, "" for none
  expect_identical(unit_text("  log2 ratio "), "log2 ratio")
  expect_identical(unit_text(NA_character_), "")
  expect_identical(unit_text("   "), "")
  expect_identical(unit_text(NULL), "")
})

test_that("the legend's sizes follow the font size and ggplot2 by default, or are set (#44)", {
  s <- figure_settings()
  sizes <- c("legend_title_size_pt", "legend_text_size_pt", "legend_bar_length_mm", "legend_bar_thickness_mm")
  for (name in sizes) expect_identical(s$style[[name]], NA_real_, label = name)
  set <- figure_settings(style = list(
    legend_title_size_pt = 10, legend_text_size_pt = 6, legend_bar_length_mm = 40, legend_bar_thickness_mm = 2.5
  ))
  expect_identical(unlist(set$style[sizes], use.names = FALSE), c(10, 6, 40, 2.5))
  # JSON null is NA (follow the font size, ggplot2's size)
  back <- check_figure_settings(list(style = list(legend_title_size_pt = NULL, legend_bar_length_mm = NULL)))
  expect_identical(back$style$legend_title_size_pt, NA_real_)
  expect_identical(back$style$legend_bar_length_mm, NA_real_)

  bad <- function(style, message) expect_error(figure_settings(style = style), message, class = "roiprot_problem")
  bad(list(legend_title_size_pt = 1), "legend title size \\(style\\$legend_title_size_pt\\) must be a number from 2 to 72, or NA to follow the font size")
  bad(list(legend_text_size_pt = 100), "legend text size \\(style\\$legend_text_size_pt\\)")
  bad(list(legend_text_size_pt = "small"), "style\\$legend_text_size_pt")
  bad(list(legend_bar_length_mm = 0), "legend bar length \\(style\\$legend_bar_length_mm\\) must be a number greater than 0")
  bad(list(legend_bar_length_mm = -5), "style\\$legend_bar_length_mm")
  bad(list(legend_bar_length_mm = 2000), "style\\$legend_bar_length_mm")
  bad(list(legend_bar_thickness_mm = 0), "legend bar thickness \\(style\\$legend_bar_thickness_mm\\) must be a number greater than 0")
  bad(list(legend_bar_thickness_mm = -1), "style\\$legend_bar_thickness_mm")
})

test_that("figure_settings() changes only the settings given", {
  s <- figure_settings(
    view = list(feature = "Vim"),
    style = list(roi_opacity = 0.5),
    labels = list(show = "id", texts = list(roi_1 = "Tumor A"))
  )
  d <- figure_settings()
  expect_identical(s$view$feature, "Vim")
  expect_identical(s$style$roi_opacity, 0.5)
  expect_identical(s$style[names(s$style) != "roi_opacity"], d$style[names(d$style) != "roi_opacity"])
  expect_identical(s$labels$texts, list(roi_1 = "Tumor A"))
})

test_that("settings hold only plain numbers and text", {
  s <- figure_settings(
    view = list(feature = "Vim", crop = list(x_min = 10, x_max = 110, y_min = 20, y_max = 120)),
    color_range = list(Vim = list(min = 0, max = 5)),
    labels = list(texts = list(roi_1 = "A"))
  )
  plain <- rapply(s, function(x) is.null(x) || is.atomic(x) && is.null(attributes(x)), how = "unlist")
  expect_true(all(plain))
})

test_that("settings survive a round trip through JSON (for saved files)", {
  s <- figure_settings(
    view = list(feature = "Vim", marker_feature = "Gls", crop = list(x_min = 10, x_max = 110, y_min = 20, y_max = 120)),
    style = list(scale_bar_um = 50, invert = TRUE, marker_shape = "triangle", marker_outline_color = NA),
    color_range = list(Vim = list(min = 0, max = NA), Gls = list(min = 1, max = 20)),
    labels = list(show = "id and value", texts = list(roi_1 = "A", roi_2 = ""), seed = 42, halo_color = NA),
    batch = list(features = c("Vim", "Gls"))
  )
  json <- jsonlite::toJSON(s, auto_unbox = TRUE, null = "null", na = "null", digits = NA)
  back <- check_figure_settings(jsonlite::fromJSON(json, simplifyVector = FALSE))
  expect_identical(back, s)

  defaults <- figure_settings()
  json <- jsonlite::toJSON(defaults, auto_unbox = TRUE, null = "null", na = "null", digits = NA)
  expect_identical(check_figure_settings(jsonlite::fromJSON(json, simplifyVector = FALSE)), defaults)

  # one feature for several figures is written as one text, not a list
  one <- figure_settings(style = list(dpi = 600, export_format = "pdf"), batch = list(features = "Vim"))
  json <- jsonlite::toJSON(one, auto_unbox = TRUE, null = "null", na = "null", digits = NA)
  expect_identical(check_figure_settings(jsonlite::fromJSON(json, simplifyVector = FALSE)), one)
})

test_that("check_figure_settings() fills in missing groups and settings", {
  s <- check_figure_settings(list(style = list(legend = FALSE)))
  expect_false(s$style$legend)
  expect_identical(s$view, figure_settings()$view)
  expect_identical(check_figure_settings(list()), figure_settings())
})

test_that("unknown settings are rejected, naming them", {
  expect_error(figure_settings(style = list(opacity = 1)), "style\\$opacity", class = "roiprot_problem")
  expect_error(check_figure_settings(list(colours = list())), "\"colours\"", class = "roiprot_problem")
  expect_error(check_figure_settings("viridis"), "must be a list", class = "roiprot_problem")
  expect_error(figure_settings(style = "dark"), "\"style\" must be a list", class = "roiprot_problem")
})

test_that("bad values are rejected with a message saying what is allowed", {
  bad <- function(..., message) {
    expect_error(figure_settings(...), message, class = "roiprot_problem")
  }
  bad(style = list(image_opacity = 2), message = "image opacity \\(style\\$image_opacity\\) must be a number from 0 to 1")
  bad(style = list(roi_opacity = "half"), message = "style\\$roi_opacity")
  bad(style = list(roi_opacity = c(0.1, 0.2)), message = "style\\$roi_opacity")
  bad(style = list(number_palette = "rainbow"), message = "one of: \"viridis\", \"magma\"")
  bad(style = list(category_palette = "viridis"), message = "style\\$category_palette")
  bad(style = list(missing_color = "not a color"), message = "a color name")
  bad(style = list(missing_color = NA), message = "style\\$missing_color")
  bad(style = list(legend = "yes"), message = "legend \\(style\\$legend\\) must be TRUE or FALSE")
  bad(style = list(invert = NA), message = "style\\$invert")
  bad(style = list(scale_bar_um = 0), message = "greater than 0")
  bad(style = list(scale_bar_um = Inf), message = "style\\$scale_bar_um")
  bad(style = list(font = "Comic Sans MS"), message = "one of: \"Liberation Sans\", \"Liberation Serif\"")
  bad(style = list(width_mm = 5), message = "figure width \\(style\\$width_mm\\) must be a number from 10 to 1,000")
  bad(view = list(feature = 3), message = "view\\$feature")
  bad(view = list(crop = list(x_min = 50, x_max = 10, y_min = 0, y_max = 10)), message = "x_min below x_max")
  bad(view = list(crop = list(x_min = 0, x_max = 10)), message = "view\\$crop")
  bad(view = list(crop = list(x_min = 0, x_max = NA, y_min = 0, y_max = 10)), message = "view\\$crop")
  bad(labels = list(show = "name"), message = "labels\\$show")
  bad(labels = list(seed = 1.5), message = "label seed \\(labels\\$seed\\) must be a whole number")
  bad(labels = list(texts = list("A")), message = "labels\\$texts")
  bad(labels = list(texts = list(roi_1 = 1)), message = "labels\\$texts")
  bad(labels = list(halo_color = "glow"), message = "or NA for none")
  bad(color_range = list(Vim = list(min = 5, max = 1)), message = "\"Vim\".*min smaller than max")
  bad(color_range = list(Vim = list(min = "low", max = 1)), message = "\"Vim\"")
  bad(color_range = list(list(min = 0, max = 1)), message = "one entry per feature")
  bad(legend_titles = list("Vimentin"), message = "legend titles \\(legend_titles\\) must be a list of texts named by feature")
  bad(legend_titles = list(Vim = 1), message = "legend_titles")
  bad(legend_titles = list(Vim = NA_character_), message = "legend_titles")
  bad(italic_titles = c("Vim", "Vim"), message = "legend titles in italics \\(italic_titles\\) must be a list of feature names")
  bad(italic_titles = 1, message = "italic_titles")
  bad(italic_titles = NA_character_, message = "italic_titles")
  bad(style = list(hide_missing = "yes"), message = "style\\$hide_missing")
  bad(style = list(dpi = 72.5), message = "dpi \\(style\\$dpi\\) must be a whole number from 50 to 2,400")
  bad(style = list(dpi = 10000), message = "style\\$dpi")
  bad(style = list(export_format = "jpeg"), message = "one of: \"png\", \"tiff\", \"pdf\", \"svg\"")
  bad(batch = list(features = c("Vim", "Vim")), message = "batch\\$features")
  bad(batch = list(features = list("Vim", 3)), message = "batch\\$features")
  bad(batch = list(feature = "Vim"), message = "batch\\$feature")
  bad(view = list(marker_feature = 3), message = "second feature \\(view\\$marker_feature\\)")
  bad(style = list(marker_shape = "star"), message = "one of: \"dot\", \"square\", \"triangle\", \"diamond\"")
  bad(style = list(marker_size_pt = 0), message = "size of the second feature \\(style\\$marker_size_pt\\) must be a number from 1 to 30")
  bad(style = list(marker_outline_color = "glow"), message = "style\\$marker_outline_color.*or NA for none")
  bad(style = list(marker_number_palette = "rainbow"), message = "one of: \"auto\", \"viridis\"")
  bad(style = list(marker_reverse_palette = "yes"), message = "style\\$marker_reverse_palette")
  bad(style = list(marker_category_palette = "viridis"), message = "style\\$marker_category_palette")
})

test_that("every bad value is reported at once", {
  e <- expect_error(
    figure_settings(style = list(image_opacity = -1, legend = "no"), labels = list(seed = -3)),
    class = "roiprot_problem"
  )
  lines <- strsplit(conditionMessage(e), "\n")[[1]]
  expect_length(lines, 3)
})

test_that("NA and JSON null mean 'none' or 'automatic' where allowed", {
  s <- figure_settings(
    view = list(feature = NULL, marker_feature = NULL),
    style = list(scale_bar_um = NULL, marker_outline_color = NULL),
    color_range = list(Vim = list(min = NULL, max = 4)),
    labels = list(halo_color = NULL)
  )
  expect_true(is.na(s$view$feature))
  expect_true(is.na(s$view$marker_feature))
  expect_true(is.na(s$style$scale_bar_um))
  expect_true(is.na(s$style$marker_outline_color))
  expect_identical(s$color_range$Vim, list(min = NA_real_, max = 4))
  expect_true(is.na(s$labels$halo_color))
})

test_that("a crop given as numbers is kept as a list", {
  s <- figure_settings(view = list(crop = c(x_min = 1, x_max = 2, y_min = 3, y_max = 4)))
  expect_identical(s$view$crop, list(x_min = 1, x_max = 2, y_min = 3, y_max = 4))
})
