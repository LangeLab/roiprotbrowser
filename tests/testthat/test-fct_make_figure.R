test_that("make_figure() draws a number feature over the image", {
  d <- fixture_dataset()
  p <- make_figure(d, settings_for("Vim"))
  expect_s3_class(p, "ggplot")
  rois <- roi_data(p)
  expect_identical(nrow(rois), 6L)
  expect_identical(rois$data_id, paste0("roi_", 1:6))
  # missing values (roi_3, roi_6) get the missing-value color
  expect_identical(rois$fill[c(3, 6)], c("grey60", "grey60"))
  expect_false(any(rois$fill[-c(3, 6)] == "grey60"))
  expect_identical(unique(rois$alpha), 0.8)
  expect_identical(p$scales$get_scales("fill")$name, "Vim")
  expect_no_error(girafe_html(p))
})

test_that("make_figure() draws a category feature with one color per category", {
  d <- fixture_dataset()
  p <- make_figure(d, settings_for("Grade"))
  rois <- roi_data(p)
  okabe_ito <- category_palettes()[["Okabe-Ito"]]
  high <- d$features$Grade %in% "high"
  low <- d$features$Grade %in% "low"
  expect_identical(unique(rois$fill[high]), okabe_ito[1])
  expect_identical(unique(rois$fill[low]), okabe_ito[2])
  expect_true(all(rois$fill[is.na(d$features$Grade)] == "grey60"))
  expect_identical(as.vector(built_fill_scale(p)$get_breaks()), c("high", "low"))
  expect_no_error(girafe_html(p))
})

test_that("without a feature, every ROI gets the missing-value color and there is no legend", {
  d <- fixture_dataset()
  p <- make_figure(d, figure_settings(style = list(missing_color = "#123456")))
  expect_identical(unique(roi_data(p)$fill), "#123456")
  expect_null(p$scales$get_scales("fill"))
})

test_that("every number palette draws, and reverse turns it around", {
  d <- fixture_dataset()
  lowest <- which.min(d$features$Vim)
  highest <- which.max(d$features$Vim)
  for (palette in names(number_palettes())) {
    p <- make_figure(d, settings_for("Vim", style = list(number_palette = palette)))
    r <- make_figure(d, settings_for("Vim", style = list(number_palette = palette, reverse_palette = TRUE)))
    fills <- roi_data(p)$fill
    expect_identical(roi_data(r)$fill[lowest], fills[highest], info = palette)
    expect_no_error(draw_figure(p))
  }
})

test_that("every category palette draws", {
  d <- fixture_dataset()
  for (palette in names(category_palettes())) {
    p <- make_figure(d, settings_for("Grade", style = list(category_palette = palette)))
    colors <- category_colors(palette, 2)
    expect_identical(unique(roi_data(p)$fill[d$features$Grade %in% "low"]), colors[2], info = palette)
    expect_no_error(draw_figure(p))
  }
})

test_that("the color range sets min and max; values outside get the end colors", {
  d <- fixture_dataset()
  d$features$Vim <- c(3, 4.7, NA, 2.1, 5.5, NA)
  p <- make_figure(d, settings_for("Vim", color_range = list(Vim = list(min = 3, max = 4))))
  fills <- roi_data(p)$fill
  expect_identical(built_fill_scale(p)$get_limits(), c(3, 4))
  expect_identical(fills[4], fills[1]) # 2.1 is below min, so it looks like min (3)
  expect_identical(fills[2], fills[5]) # 4.7 and 5.5 are both above max
  expect_false(fills[1] == fills[2])
  # NA uses the range of the values
  p <- make_figure(d, settings_for("Vim", color_range = list(Vim = list(min = 0, max = NA))))
  expect_identical(built_fill_scale(p)$get_limits(), c(0, 5.5))
})

test_that("a number feature with no values still draws", {
  d <- fixture_dataset()
  d$features$Vim <- NA_real_
  p <- make_figure(d, settings_for("Vim"))
  expect_true(all(roi_data(p)$fill == "grey60"))
  expect_no_error(draw_figure(p))
})

test_that("the crop shows only that area and the image part made for it", {
  d <- fixture_dataset()
  s <- settings_for("Vim", view = list(crop = list(x_min = 0, x_max = 100, y_min = 0, y_max = 100)))
  p <- make_figure(d, s)
  built <- ggplot2::ggplot_build(p)
  expect_equal(built$layout$panel_params[[1]]$x_range, c(0, 100))
  expect_equal(built$layout$panel_params[[1]]$y_range, c(0, 100))
  image <- p$layers[[1]]$geom_params
  expect_identical(c(image$xmin, image$xmax, image$ymin, image$ymax), c(0, 100, 0, 100))
  expect_error(
    make_figure(d, figure_settings(view = list(crop = list(x_min = 500, x_max = 600, y_min = 0, y_max = 10)))),
    "outside the image", class = "roiprot_problem"
  )
})

test_that("the image part must be the one made for these settings", {
  d <- fixture_dataset()
  image <- figure_image(d, figure_settings())
  expect_no_error(make_figure(d, figure_settings(), image))
  expect_error(make_figure(d, figure_settings(style = list(invert = TRUE)), image), "another crop")
  cropped <- figure_settings(view = list(crop = list(x_min = 0, x_max = 50, y_min = 0, y_max = 50)))
  expect_error(make_figure(d, cropped, image), "another crop")
})

test_that("image opacity is applied to the image's pixels", {
  d <- fixture_dataset()
  image <- figure_image(d, figure_settings())
  p <- make_figure(d, figure_settings(style = list(image_opacity = 0.5)), image)
  drawn <- p$layers[[1]]$geom_params$grob$raster
  expect_identical(as.integer(drawn), as.integer(set_image_opacity(image$image, 0.5)))
})

test_that("a 1-pixel stand-in lands exactly where the image would", {
  d <- fixture_dataset()
  for (s in list(
    settings_for("Vim", labels = list(show = "id")),
    settings_for("Grade", view = list(crop = list(x_min = 30, x_max = 130, y_min = 50, y_max = 120)))
  )) {
    image <- figure_image(d, s)
    real <- girafe_html(make_figure(d, s, image))
    linked <- girafe_html(make_figure(d, s, stand_in_image(image)))
    expect_false(identical(real, linked))
    expect_identical(html_layout(real), html_layout(linked))
  }
})

test_that("while the scale is not known, only the image is drawn", {
  p <- fixture_parts()
  d <- build_dataset(p$image, p$rois, NULL, p$table)
  expect_true("scale" %in% d$needs)
  fig <- make_figure(d, settings_for("Vim", labels = list(show = "id")))
  expect_length(fig$layers, 1)
  expect_identical(figure_messages(d, figure_settings())$text, text_rois_not_drawn())
})

test_that("annotations without an ID are drawn or hidden by a setting", {
  p <- fixture_parts()
  d <- build_dataset(p$image, read_rois(test_path("fixtures", "rois_extra.geojson")), p$project)
  no_id <- d$matching$no_id
  expect_length(no_id, 1)
  shown <- roi_data(make_figure(d, figure_settings()))
  hidden <- roi_data(make_figure(d, figure_settings(style = list(show_no_id = FALSE))))
  expect_identical(nrow(hidden), nrow(shown) - 1L)
})

test_that("ROIs without a value can be hidden, with their labels", {
  d <- fixture_dataset() # Vim: no value for roi_3 and roi_6
  s <- settings_for("Vim", style = list(hide_missing = TRUE), labels = list(show = "id"))
  p <- make_figure(d, s)
  kept <- paste0("roi_", c(1, 2, 4, 5))
  expect_identical(roi_data(p)$data_id, kept)
  expect_false(any(roi_data(p)$fill == "grey60"))
  expect_identical(label_data(p)$label, kept)
  expect_no_error(draw_figure(p))
  # the colors of the others do not change
  shown <- roi_data(make_figure(d, settings_for("Vim")))
  expect_identical(shown$fill[shown$data_id %in% kept], roi_data(p)$fill)
  # off by default
  expect_identical(nrow(shown), 6L)
  # without a feature, every ROI is still drawn in the missing-value color
  none <- roi_data(make_figure(d, figure_settings(style = list(hide_missing = TRUE))))
  expect_identical(nrow(none), 6L)
  expect_identical(unique(none$fill), "grey60")
})

test_that("hiding ROIs without a value leaves annotations without an ID to their own setting", {
  p <- fixture_parts()
  d <- build_dataset(p$image, read_rois(test_path("fixtures", "rois_extra.geojson")), p$project)
  feature <- "Area µm^2 (QuPath)"
  d$features[[feature]] <- NA_real_ # roi_8 has no value now; the annotation without an ID has none either
  hidden <- roi_data(make_figure(d, settings_for(feature, style = list(hide_missing = TRUE))))
  expect_identical(nrow(hidden), 1L)
  expect_true(is.na(hidden$data_id))
  # both hidden: nothing is left, and the figure still draws
  p <- make_figure(d, settings_for(feature, style = list(hide_missing = TRUE, show_no_id = FALSE)))
  expect_identical(nrow(roi_data(p)), 0L)
  expect_no_error(draw_figure(p))
})

test_that("the legend title is the feature's name unless it is edited, per feature", {
  d <- fixture_dataset()
  titles <- list(Vim = "Vimentin (a.u.)", Grade = "Tumor grade", Actb = "")
  title <- function(feature) make_figure(d, settings_for(feature, legend_titles = titles))$scales$get_scales("fill")$name
  expect_identical(title("Vim"), "Vimentin (a.u.)")
  expect_identical(title("Grade"), "Tumor grade")
  expect_identical(title("Actb"), "Actb") # empty: the feature's name
  expect_identical(title("Gls"), "Gls") # not edited
  expect_no_error(draw_figure(make_figure(d, settings_for("Vim", legend_titles = titles))))
})

test_that("unknown features are a problem", {
  d <- fixture_dataset()
  expect_error(make_figure(d, settings_for("Nope")), "no feature called \"Nope\"", class = "roiprot_problem")
})

test_that("tooltips show the ROI ID and value, made safe for HTML", {
  expect_identical(
    roi_tooltips(c("roi_1", "a<b", NA), "Vim", c(3.21234, NA, 1)),
    c("roi_1<br/>Vim: 3.212", "a&lt;b<br/>Vim: no value", "No ROI ID<br/>Vim: 1")
  )
  expect_identical(roi_tooltips(c("roi_1", NA), NA, c(NA, NA)), c("roi_1", "No ROI ID"))
  d <- fixture_dataset()
  rois <- roi_data(make_figure(d, settings_for("Grade")))
  expect_identical(rois$tooltip[1], "roi_1<br/>Grade: low")
})

# ---- labels ---------------------------------------------------------------------

test_that("labels are off by default", {
  d <- fixture_dataset()
  expect_null(label_data(make_figure(d, settings_for("Vim"))))
})

test_that("labels show the ROI ID, the value, or both", {
  d <- fixture_dataset() # Vim: 3.2, 4.7, NA, 2.1, 5.5, NA
  ids <- paste0("roi_", 1:6)
  expect_identical(label_data(make_figure(d, settings_for("Vim", labels = list(show = "id"))))$label, ids)
  expect_identical(
    label_data(make_figure(d, settings_for("Vim", labels = list(show = "value"))))$label,
    c("3.2", "4.7", "2.1", "5.5")
  )
  expect_identical(
    label_data(make_figure(d, settings_for("Vim", labels = list(show = "id and value"))))$label,
    c("roi_1: 3.2", "roi_2: 4.7", "roi_3", "roi_4: 2.1", "roi_5: 5.5", "roi_6")
  )
  labels <- label_data(make_figure(d, settings_for("Grade", labels = list(show = "value"))))
  expect_identical(labels$label, c("low", "high", "high", "low"))
})

test_that("edited label texts replace the default; an empty text hides the label", {
  d <- fixture_dataset()
  s <- settings_for("Vim", labels = list(show = "id", texts = list(roi_2 = "Tumor A", roi_5 = "")))
  labels <- label_data(make_figure(d, s))
  expect_identical(labels$label, c("roi_1", "Tumor A", "roi_3", "roi_4", "roi_6"))
})

test_that("labels start just above their ROI, and only ROIs in the crop get one", {
  d <- fixture_dataset()
  s <- settings_for("Vim", labels = list(show = "id"))
  fig <- make_figure(d, s)
  layer <- Filter(function(l) inherits(l$geom, "GeomTextRepel"), fig$layers)[[1]]
  boxes <- t(vapply(sf::st_geometry(d$rois), function(g) as.numeric(sf::st_bbox(g)), numeric(4)))
  # each label points at the middle of its ROI's top edge
  expect_equal(layer$data$x, (boxes[, 1] + boxes[, 3]) / 2)
  expect_equal(layer$data$y, boxes[, 4])
  # and starts a gap above it: half the text height plus 0.5 mm
  gap <- layer$position$y
  expect_gt(gap, 0)
  # 7 pt text in a 180 x 150 mm figure showing 200 x 200 px: 146 mm for 200 px
  expect_equal(gap, (7 * 25.4 / 72 / 2 + 0.5) / (146 / 200))

  crop <- list(x_min = 0, x_max = 100, y_min = 0, y_max = 100)
  labels <- label_data(make_figure(d, settings_for("Vim", view = list(crop = crop), labels = list(show = "id"))))
  expect_true(all(labels$x <= 100 & labels$y <= 100))
  expect_lt(nrow(labels), 6)
})

test_that("the same seed always gives the same label placement", {
  d <- fixture_dataset()
  # large labels in a small figure, so they must be moved apart
  crowded <- function(seed) {
    s <- settings_for("Vim", labels = list(show = "id and value", font_size_pt = 30, seed = seed))
    girafe_html(make_figure(d, s), width_mm = 60, height_mm = 50)
  }
  expect_identical(crowded(1), crowded(1))
  expect_false(identical(crowded(1), crowded(2)))
})

# ---- scale bar, legend, fonts ---------------------------------------------------------

scale_bar_label <- function(plot) {
  texts <- Filter(function(l) inherits(l$geom, "GeomText"), plot$layers)
  if (length(texts) == 0) return(NULL)
  texts[[1]]$aes_params$label
}

test_that("the scale bar has a round length and is drawn only when the pixel size is known", {
  d <- fixture_dataset() # 200 px at 4.5 um per pixel = 900 um across
  expect_identical(scale_bar_label(make_figure(d, figure_settings())), "100 \u00b5m")
  s <- figure_settings(style = list(scale_bar_um = 250))
  expect_identical(scale_bar_label(make_figure(d, s)), "250 \u00b5m")
  expect_null(scale_bar_label(make_figure(d, figure_settings(style = list(scale_bar = FALSE)))))

  p <- fixture_parts()
  typed <- build_dataset(p$image, p$rois, NULL, p$table, downscale = 20)
  expect_true(is.na(typed$scale$pixel_width_um))
  expect_null(scale_bar_label(make_figure(typed, figure_settings())))
})

test_that("nice_length() picks 1, 2 or 5 times a power of ten", {
  expect_identical(nice_length(180), 100)
  expect_identical(nice_length(450), 200)
  expect_identical(nice_length(10), 10)
  expect_identical(nice_length(0.9), 0.5)
  expect_identical(scale_bar_text(2000), "2 mm")
  expect_identical(scale_bar_text(1500), "1,500 \u00b5m")
})

test_that("the legend can be turned off; fonts and sizes are set in points", {
  d <- fixture_dataset()
  p <- make_figure(d, settings_for("Vim", style = list(legend = FALSE, font = "Liberation Serif", font_size_pt = 11)))
  expect_identical(p$theme$legend.position, "none")
  expect_identical(p$theme$legend.text$family, "Liberation Serif")
  expect_identical(p$theme$legend.text$size, 11)
  expect_match(girafe_html(p), "Liberation Serif")
})

test_that("pt_to_linewidth() turns points into ggplot's line width", {
  # R's line width counts in 1/96 inch, ggplot's linewidth times .pt gives it
  expect_equal(pt_to_linewidth(0.75) * ggplot2::.pt, 1)
})

# ---- messages ------------------------------------------------------------------------

test_that("figure_messages() warns when category colors repeat", {
  d <- fixture_dataset()
  # 12 ROIs with 12 categories, more than the 7 Okabe-Ito colors
  d$rois <- rbind(d$rois, d$rois)
  d$features <- rbind(d$features, d$features)
  d$features$Grade <- LETTERS[1:12]
  m <- figure_messages(d, settings_for("Grade"))
  expect_identical(m$level, "warning")
  expect_match(m$text, "12 categories.*\"Okabe-Ito\" has only 7 colors")
  expect_identical(nrow(figure_messages(d, settings_for("Grade", style = list(category_palette = "Hues")))), 0L)
})

test_that("figure_messages() notes a feature without values", {
  d <- fixture_dataset()
  expect_identical(nrow(figure_messages(d, settings_for("Vim"))), 0L)
  d$features$Vim <- NA_real_
  expect_match(figure_messages(d, settings_for("Vim"))$text, "drawn in the missing-value color")
  hidden <- figure_messages(d, settings_for("Vim", style = list(hide_missing = TRUE)))$text
  expect_match(hidden, "no values for these ROIs, so all of them are hidden")
  expect_match(hidden, "Hide ROIs without a value", fixed = TRUE)
})

test_that("figure_messages() notes when the scale bar cannot be drawn", {
  p <- fixture_parts()
  typed <- build_dataset(p$image, p$rois, NULL, p$table, downscale = 20)
  expect_identical(figure_messages(typed, settings_for("Vim"))$text, text_no_scale_bar())
  expect_identical(nrow(figure_messages(typed, settings_for("Vim", style = list(scale_bar = FALSE)))), 0L)
})

# ---- label texts and a height that fits ------------------------------------------------

test_that("label_texts() gives each ROI with an ID the text its label shows", {
  d <- fixture_dataset()
  texts <- label_texts(d, settings_for("Vim", labels = list(show = "id and value", texts = list(roi_2 = "Tumor A"))))
  expect_identical(names(texts), paste0("roi_", 1:6))
  expect_identical(unname(texts[c("roi_1", "roi_2", "roi_3")]), c("roi_1: 3.2", "Tumor A", "roi_3"))
  # with labels off, the ROI ID (the text to start editing from)
  expect_identical(unname(label_texts(d, settings_for("Vim"))), paste0("roi_", 1:6))
})

test_that("fit_height_mm() gives the height at which the image fills the width", {
  d <- fixture_dataset() # a square image
  no_legend <- list(legend = FALSE, width_mm = 100)
  # 2 mm margins all round: a 96 mm square image
  expect_identical(fit_height_mm(d, settings_for("Vim", style = no_legend)), 100)
  # a crop twice as tall as it is wide
  tall <- list(crop = list(x_min = 0, x_max = 50, y_min = 0, y_max = 100))
  expect_identical(fit_height_mm(d, settings_for("Vim", view = tall, style = no_legend)), 196)
  # the legend takes some of the width, so the square image is lower
  with_legend <- fit_height_mm(d, settings_for("Vim", style = list(width_mm = 100)))
  expect_lt(with_legend, 100)
  expect_gt(with_legend, 70)
  # a very wide crop: the legend is taller than the image
  wide <- list(crop = list(x_min = 0, x_max = 200, y_min = 0, y_max = 2))
  expect_gt(fit_height_mm(d, settings_for("Vim", view = wide, style = list(width_mm = 100))), 10)
})

test_that("fit_width_mm() gives the width at which the image fills the height", {
  d <- fixture_dataset() # a square image
  # 2 mm margins all round: a 96 mm square image
  expect_identical(fit_width_mm(d, settings_for("Vim", style = list(legend = FALSE, height_mm = 100))), 100)
  # a crop twice as tall as it is wide
  tall <- list(crop = list(x_min = 0, x_max = 50, y_min = 0, y_max = 100))
  expect_identical(fit_width_mm(d, settings_for("Vim", view = tall, style = list(legend = FALSE, height_mm = 196))), 100)
  # the legend takes some width, so the figure is wider than the image
  expect_gt(fit_width_mm(d, settings_for("Vim", style = list(height_mm = 100))), 110)
  # the other way round from fit_height_mm(), up to rounding to whole mm
  for (height in c(60, 90, 140)) {
    s <- settings_for("Vim", view = tall, style = list(height_mm = height))
    s$style$width_mm <- fit_width_mm(d, s)
    expect_lte(abs(fit_height_mm(d, s) - height), 1)
  }
  # within the allowed widths
  wide <- list(crop = list(x_min = 0, x_max = 200, y_min = 0, y_max = 2))
  expect_identical(fit_width_mm(d, settings_for("Vim", view = wide, style = list(height_mm = 500))), 1000)
})

# ---- the marker: a second feature (#39) ----------------------------------------------------

marker_settings <- function(marker = "Vim_S72_norm", feature = "Vim", style = list(), ...) {
  settings_for(feature, view = list(marker_feature = marker), style = style, ...)
}

test_that("without a marker feature, no marker is drawn", {
  p <- make_figure(marker_dataset(), settings_for("Vim"))
  expect_null(marker_data(p))
  expect_null(marker_outline_data(p))
  expect_null(p$scales$get_scales("colour"))
})

test_that("the marker is drawn inside each ROI with a value for the second feature, and nowhere else", {
  d <- marker_dataset() # Vim_S72_norm: no value for roi_4
  p <- make_figure(d, marker_settings())
  markers <- marker_data(p)
  shown <- paste0("roi_", c(1, 2, 3, 5, 6))
  expect_identical(markers$data_id, shown)
  # inside its ROI, also roi_3, which has a hole in the middle
  for (i in seq_len(nrow(markers))) {
    roi <- sf::st_geometry(d$rois)[d$rois$id == markers$data_id[i]]
    point <- sf::st_sfc(sf::st_point(c(markers$x[i], markers$y[i])))
    expect_true(lengths(sf::st_intersects(point, roi)) == 1, label = markers$data_id[i])
  }
  # the ROIs are drawn as before
  expect_identical(roi_data(p)$fill, roi_data(make_figure(d, settings_for("Vim")))$fill)
  expect_no_error(draw_figure(p))
  expect_no_error(girafe_html(p))
})

test_that("a marker feature with no values draws no marker", {
  d <- marker_dataset()
  d$features$Vim_S72_norm <- NA_real_
  p <- make_figure(d, marker_settings())
  expect_null(marker_data(p))
  expect_no_error(draw_figure(p))
})

test_that("annotations without an ID and hidden ROIs get no marker", {
  p <- fixture_parts()
  d <- build_dataset(p$image, read_rois(test_path("fixtures", "rois_extra.geojson")), p$project)
  d$features$Score <- seq_len(nrow(d$features)) * 1.5 # a value for every row, the annotation without an ID too
  d$column_types[["Score"]] <- "number"
  markers <- marker_data(make_figure(d, marker_settings("Score", feature = NA)))
  expect_false(anyNA(markers$data_id))
  expect_identical(nrow(markers), sum(!is.na(d$rois$id)))

  # Vim hides roi_3 and roi_6 (no value), and their markers with them
  hidden <- make_figure(marker_dataset(), marker_settings(style = list(hide_missing = TRUE)))
  expect_identical(marker_data(hidden)$data_id, paste0("roi_", c(1, 2, 5)))
})

test_that("values on both sides of 0 get a diverging palette centered on 0, blue below and red above", {
  d <- marker_dataset() # from -1.2 to 2
  p <- make_figure(d, marker_settings())
  expect_identical(built_colour_scale(p)$get_limits(), c(-2, 2))
  markers <- marker_data(p)
  rdbu <- number_palettes()[["RdBu"]]
  expect_identical(markers$colour[markers$data_id == "roi_3"], rdbu[1]) # 2: dark red, the end of the range
  blue <- grDevices::col2rgb(markers$colour[markers$data_id == "roi_1"]) # -1.2
  expect_gt(blue["blue", 1], blue["red", 1])
  # reversed
  reversed <- marker_data(make_figure(d, marker_settings(style = list(marker_reverse_palette = TRUE))))
  expect_identical(reversed$colour[reversed$data_id == "roi_3"], rdbu[11])
})

test_that("a color range set for the marker feature replaces the centered one", {
  d <- marker_dataset()
  ranged <- marker_settings(color_range = list(Vim_S72_norm = list(min = -1, max = 1)))
  expect_identical(built_colour_scale(make_figure(d, ranged))$get_limits(), c(-1, 1))
  # values outside get the end colors
  markers <- marker_data(make_figure(d, ranged))
  expect_identical(markers$colour[markers$data_id == "roi_3"], number_palettes()[["RdBu"]][1])
  # one end set: the other from the values, not centered
  half <- marker_settings(color_range = list(Vim_S72_norm = list(min = -1, max = NA)))
  expect_identical(built_colour_scale(make_figure(d, half))$get_limits(), c(-1, 2))
})

test_that("values on one side of 0, or a chosen palette, are not centered", {
  d <- marker_dataset()
  # Vim is above 0 everywhere: viridis over its own range
  p <- make_figure(d, marker_settings("Vim", feature = "Gls"))
  expect_identical(built_colour_scale(p)$get_limits(), range(d$features$Vim, na.rm = TRUE))
  markers <- marker_data(p)
  highest <- markers$colour[markers$data_id == "roi_5"] # Vim's highest value
  viridis <- number_palettes()[["viridis"]]
  expect_identical(grDevices::col2rgb(highest), grDevices::col2rgb(viridis[length(viridis)]))
  # a chosen palette: the range of the values
  magma <- make_figure(d, marker_settings(style = list(marker_number_palette = "magma")))
  expect_identical(built_colour_scale(magma)$get_limits(), c(-1.2, 2))
})

test_that("a category feature as the marker gets one color per category from its own palette", {
  d <- marker_dataset()
  high <- d$rois$id[d$features$Grade %in% "high"]
  colors <- function(style = list()) {
    markers <- marker_data(make_figure(d, marker_settings("Grade", style = style)))
    unique(markers$colour[markers$data_id %in% high])
  }
  expect_identical(colors(), category_palettes()[["Okabe-Ito"]][1])
  expect_identical(colors(list(marker_category_palette = "Dark2")), category_palettes()[["Dark2"]][1])
  # the fill's palette is its own
  expect_identical(colors(list(category_palette = "Dark2")), category_palettes()[["Okabe-Ito"]][1])
  p <- make_figure(d, marker_settings("Grade"))
  expect_identical(as.vector(built_colour_scale(p)$get_breaks()), c("high", "low"))
  expect_no_error(draw_figure(p))
})

test_that("the marker's shape, size and outline can be changed; no outline color, no outline", {
  d <- marker_dataset()
  p <- make_figure(d, marker_settings())
  markers <- marker_data(p)
  outline <- marker_outline_data(p)
  expect_identical(unique(markers$shape), 16)
  expect_equal(unique(markers$size), 6 / 0.75 / ggplot2::.pt)
  # the outline: the same places, a little larger, below the marker
  expect_identical(outline$data_id, markers$data_id)
  expect_identical(outline[c("x", "y")], markers[c("x", "y")])
  expect_identical(unique(outline$colour), "grey10")
  expect_gt(unique(outline$size), unique(markers$size))
  layers <- vapply(p$layers, function(l) inherits(l$geom, "GeomInteractivePoint"), logical(1))
  expect_true("colour" %in% names(p$layers[[which(layers)[2]]]$mapping)) # outline first

  changed <- make_figure(d, marker_settings(style = list(
    marker_shape = "triangle", marker_size_pt = 12, marker_outline_color = "white"
  )))
  expect_identical(unique(marker_data(changed)$shape), 17)
  expect_equal(unique(marker_data(changed)$size), 12 / 1.01 / ggplot2::.pt)
  expect_identical(unique(marker_outline_data(changed)$colour), "white")

  none <- make_figure(d, marker_settings(style = list(marker_outline_color = NA)))
  expect_null(marker_outline_data(none))
  expect_identical(nrow(marker_data(none)), 5L)
})

test_that("the marker has a second legend, below the fill's, with its own editable title", {
  d <- marker_dataset()
  p <- make_figure(d, marker_settings())
  expect_identical(p$scales$get_scales("colour")$name, "Vim_S72_norm")
  expect_equal(p$scales$get_scales("fill")$guide$params$order, 1)
  expect_equal(p$scales$get_scales("colour")$guide$params$order, 2)
  # the same title as when the feature colors the ROIs
  titles <- list(Vim_S72_norm = "pS72 / Vim (log2)")
  expect_identical(make_figure(d, marker_settings(legend_titles = titles))$scales$get_scales("colour")$name, titles[[1]])
  expect_identical(make_figure(d, settings_for("Vim_S72_norm", legend_titles = titles))$scales$get_scales("fill")$name, titles[[1]])
  # no legend: neither is drawn
  expect_no_error(draw_figure(make_figure(d, marker_settings(style = list(legend = FALSE)))))
  # the figure's layout counts the second legend
  without <- figure_layout_mm(d, check_figure_settings(settings_for("Vim")))
  with <- figure_layout_mm(d, check_figure_settings(marker_settings()))
  expect_gt(with$legend_height, without$legend_height)
})

test_that("a category legend's keys show the marker with its outline", {
  key <- data.frame(colour = "red", size = 2, shape = 16, stroke = 0, alpha = NA, fill = NA)
  outlined <- marker_key("grey10", 3)(key, list(), c(1, 1))
  expect_s3_class(outlined, "gTree")
  expect_length(outlined$children, 2)
  expect_false(inherits(marker_key(NA, 3)(key, list(), c(1, 1)), "gTree"))
})

test_that("hover shows both values, on the ROI and on its marker", {
  d <- marker_dataset()
  p <- make_figure(d, marker_settings())
  expect_identical(roi_data(p)$tooltip[1], "roi_1<br/>Vim: 3.2<br/>Vim_S72_norm: -1.2")
  expect_identical(roi_data(p)$tooltip[4], "roi_4<br/>Vim: 2.1<br/>Vim_S72_norm: no value")
  expect_identical(marker_data(p)$tooltip[1], "roi_1<br/>Vim: 3.2<br/>Vim_S72_norm: -1.2")
  expect_identical(marker_outline_data(p)$tooltip, marker_data(p)$tooltip)
  # without a fill feature, the marker's value only; the same feature once
  expect_identical(roi_tooltips("roi_1", NA, NA, "Vim_S72_norm", -1.2), "roi_1<br/>Vim_S72_norm: -1.2")
  expect_identical(roi_tooltips("roi_1", "Vim", 3.2, "Vim", 3.2), "roi_1<br/>Vim: 3.2")
})

test_that("an unknown marker feature is a problem", {
  expect_error(
    make_figure(marker_dataset(), marker_settings("Nope")), "no feature called \"Nope\"", class = "roiprot_problem"
  )
})

test_that("figure_messages() notes a marker feature without values, and warns when its colors repeat", {
  d <- marker_dataset()
  expect_identical(nrow(figure_messages(d, marker_settings())), 0L)
  d$features$Vim_S72_norm <- NA_real_
  expect_match(figure_messages(d, marker_settings())$text, "second feature \"Vim_S72_norm\" has no values.*so it is not shown")

  d$rois <- rbind(d$rois, d$rois)
  d$features <- rbind(d$features, d$features)
  d$features$Grade <- LETTERS[1:12]
  m <- figure_messages(d, marker_settings("Grade", feature = NA))
  expect_identical(m$level, "warning")
  expect_match(m$text, "\"Grade\" has 12 categories.*\"Okabe-Ito\" has only 7 colors")
  hues <- figure_messages(d, marker_settings("Grade", feature = NA, style = list(marker_category_palette = "Hues")))
  expect_identical(nrow(hues), 0L)
})

# ---- picture snapshots (made-up files only) -----------------------------------------------

test_that("the figure looks as before", {
  skip_if_not_installed("vdiffr")
  d <- fixture_dataset()
  vdiffr::expect_doppelganger(
    "number feature with labels",
    make_figure(d, settings_for("Vim", labels = list(show = "id and value")))
  )
  vdiffr::expect_doppelganger(
    "category feature on a see-through image",
    make_figure(d, settings_for(
      "Grade",
      style = list(image_opacity = 0.5, background_color = "white", category_palette = "Dark2"),
      labels = list(show = "id", texts = list(roi_2 = "Edited"))
    ))
  )
  vdiffr::expect_doppelganger(
    "crop with inverted image and scale bar",
    make_figure(d, figure_settings(
      view = list(feature = "Gls", crop = list(x_min = 10, x_max = 110, y_min = 10, y_max = 110)),
      style = list(invert = TRUE, scale_bar_position = "top left", scale_bar_color = "black"),
      color_range = list(Gls = list(min = 0, max = NA))
    ))
  )
  vdiffr::expect_doppelganger(
    "fill and a marker colored by a normalized site",
    make_figure(marker_dataset(), settings_for(
      "Vim", view = list(marker_feature = "Vim_S72_norm"), labels = list(show = "id")
    ))
  )
  vdiffr::expect_doppelganger(
    "fill and a category marker",
    make_figure(marker_dataset(), settings_for(
      "Vim", view = list(marker_feature = "Grade"), style = list(marker_shape = "diamond", marker_size_pt = 9)
    ))
  )
})

test_that("the palette drop-down lists every number palette once, in order", {
  expect_identical(unlist(number_palette_choices(), use.names = FALSE), names(number_palettes()))
})

# ---- the unit under the legend title (#42) ---------------------------------------------------

# The texts of the figure as ggiraph's SVG device draws them, as the screen
# does: one row per text, with its place and font size.
svg_texts <- function(plot, width_mm = 120, height_mm = 100) {
  file <- withr::local_tempfile(fileext = ".svg")
  ggiraph::dsvg(file, width = width_mm / 25.4, height = height_mm / 25.4)
  device <- grDevices::dev.cur()
  print(plot)
  grDevices::dev.off(device)
  svg <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  tags <- regmatches(svg, gregexpr("<text [^>]*>[^<]*</text>", svg))[[1]]
  data.frame(
    text = sub("^<text [^>]*>([^<]*)</text>$", "\\1", tags),
    x = vapply(tags, svg_number, numeric(1), name = "x", USE.NAMES = FALSE),
    y = vapply(tags, svg_number, numeric(1), name = "y", USE.NAMES = FALSE),
    size = vapply(tags, svg_number, numeric(1), name = "font-size", USE.NAMES = FALSE)
  )
}

test_that("the unit is drawn right below the legend title, smaller, in line with it", {
  d <- fixture_dataset()
  texts <- svg_texts(make_figure(d, settings_for("Vim", view = list(unit = "log2 intensity"))))
  title <- texts[texts$text == "Vim", ]
  unit <- texts[texts$text == "log2 intensity", ]
  expect_identical(nrow(unit), 1L)
  expect_equal(unit$size / title$size, unit_size_ratio())
  expect_equal(unit$x, title$x) # both start at the left
  expect_gt(unit$y, title$y) # below it (y counts from the top)
  expect_lt(unit$y - title$y, 2 * title$size) # right below, no gap
  # the color bar's numbers are below the unit
  numbers <- texts[grepl("^[0-9.]+$", texts$text), ]
  expect_true(all(numbers$y > unit$y))
})

test_that("without a unit the legend is as before", {
  d <- fixture_dataset()
  guide <- ggplot2::guide_colourbar(nbin = 300, order = 1)
  expect_identical(guide_with_unit(guide, NA_character_), guide)
  expect_identical(guide_with_unit(guide, "  "), guide)
  plain <- svg_texts(make_figure(d, settings_for("Vim")))
  blank <- svg_texts(make_figure(d, settings_for("Vim", view = list(unit = " "))))
  expect_identical(blank, plain)
})

test_that("the figure's layout makes room for the unit", {
  d <- fixture_dataset()
  without <- figure_layout_mm(d, check_figure_settings(settings_for("Vim")))
  with <- figure_layout_mm(d, check_figure_settings(settings_for("Vim", view = list(unit = "log2 intensity"))))
  expect_gt(with$legend_height, without$legend_height)
  # a unit wider than the legend widens it
  long <- figure_layout_mm(d, check_figure_settings(settings_for("Vim", view = list(unit = strrep("log2 intensity ", 4)))))
  expect_gt(long$fixed_width, without$fixed_width)
  # with the legend off, nothing changes and the figure draws
  off <- list(legend = FALSE)
  expect_identical(
    figure_layout_mm(d, check_figure_settings(settings_for("Vim", view = list(unit = "log2"), style = off))),
    figure_layout_mm(d, check_figure_settings(settings_for("Vim", style = off)))
  )
})

test_that("a category legend gets the unit too, and the marker's legend its own", {
  d <- marker_dataset()
  texts <- svg_texts(make_figure(d, settings_for("Grade", view = list(unit = "grade"))))
  expect_identical(sum(texts$text == "grade"), 1L)
  # each legend has its own unit below its own title
  s <- settings_for("Vim", view = list(marker_feature = "Vim_S72_norm", unit = "log2 intensity", marker_unit = "log2 ratio"))
  texts <- svg_texts(make_figure(d, s))
  at <- function(text) texts[texts$text == text, ]
  expect_gt(at("log2 intensity")$y, at("Vim")$y)
  expect_gt(at("log2 ratio")$y, at("Vim_S72_norm")$y)
  expect_gt(at("Vim_S72_norm")$y, at("log2 intensity")$y) # the marker's legend is the second one
  expect_equal(at("log2 ratio")$size / at("Vim_S72_norm")$size, unit_size_ratio())
  # a category marker
  s <- settings_for("Vim", view = list(marker_feature = "Grade", marker_unit = "grade"))
  expect_identical(sum(svg_texts(make_figure(d, s))$text == "grade"), 1L)
  # only the marker's unit: none under the fill's title
  s <- settings_for("Vim", view = list(marker_feature = "Vim_S72_norm", marker_unit = "log2 ratio"))
  texts <- svg_texts(make_figure(d, s))
  expect_identical(texts$text[texts$y > at("Vim")$y & texts$y < at("Vim_S72_norm")$y & texts$size < at("Vim")$size], character())
})

# ---- a legend title in italics (e.g. a gene) ---------------------------------------------------

# Whether each text of the figure is in italics, as ggiraph's SVG device
# (the screen) draws it.
svg_italic <- function(plot) {
  file <- withr::local_tempfile(fileext = ".svg")
  ggiraph::dsvg(file, width = 120 / 25.4, height = 100 / 25.4)
  device <- grDevices::dev.cur()
  print(plot)
  grDevices::dev.off(device)
  svg <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  tags <- regmatches(svg, gregexpr("<text [^>]*>[^<]*</text>", svg))[[1]]
  stats::setNames(grepl("font-style='italic'", tags, fixed = TRUE), sub("^<text [^>]*>([^<]*)</text>$", "\\1", tags))
}

test_that("a legend title is in italics for the features listed, its unit and the other legend upright", {
  d <- marker_dataset()
  view <- list(marker_feature = "Vim_S72_norm", unit = "log2 intensity", marker_unit = "log2 ratio")
  upright <- svg_italic(make_figure(d, settings_for("Vim", view = view)))
  expect_false(any(upright))
  italic <- svg_italic(make_figure(d, settings_for("Vim", view = view, italic_titles = "Vim")))
  expect_true(italic[["Vim"]])
  expect_false(any(italic[names(italic) != "Vim"]))
  # the marker's title on its own, with an edited title and a category marker
  s <- settings_for(
    "Vim", view = list(marker_feature = "Grade"), italic_titles = "Grade", legend_titles = list(Grade = "Tumor grade")
  )
  italic <- svg_italic(make_figure(d, s))
  expect_true(italic[["Tumor grade"]])
  expect_false(italic[["Vim"]])
  # a category fill, and the font and size kept
  s <- settings_for("Grade", italic_titles = "Grade", style = list(font = "Liberation Serif", legend_title_size_pt = 11))
  title <- make_figure(d, s)$scales$get_scales("fill")$guide$params$theme$legend.title
  expect_identical(title$face, "italic")
  expect_true(svg_italic(make_figure(d, s))[["Grade"]])
  expect_no_error(draw_figure(make_figure(d, s)))
})

test_that("a legend title in italics takes the room it needs in the layout", {
  # Liberation Serif's italic letters are narrower than its upright ones
  # (Liberation Sans's are as wide, as in Arial)
  d <- fixture_dataset()
  s <- function(...) {
    check_figure_settings(settings_for(
      "Vim", legend_titles = list(Vim = strrep("Vimentin ", 4)), style = list(font = "Liberation Serif"), ...
    ))
  }
  expect_lt(figure_layout_mm(d, s(italic_titles = "Vim"))$fixed_width, figure_layout_mm(d, s())$fixed_width)
})

test_that("hover shows each value with its legend's unit; 'no value' has none", {
  expect_identical(
    roi_tooltips(c("roi_1", "roi_4"), "Vim", c(21.3, NA), unit = "log2 intensity"),
    c("roi_1<br/>Vim: 21.3 log2 intensity", "roi_4<br/>Vim: no value")
  )
  expect_identical(
    roi_tooltips("roi_1", "Vim", 21.3, "Vim_S72_norm", -1.2, unit = "log2 intensity", marker_unit = "log2 ratio"),
    "roi_1<br/>Vim: 21.3 log2 intensity<br/>Vim_S72_norm: -1.2 log2 ratio"
  )
  # the same feature once, with the fill's unit
  expect_identical(
    roi_tooltips("roi_1", "Vim", 21.3, "Vim", 21.3, unit = "log2 intensity", marker_unit = "log2 ratio"),
    "roi_1<br/>Vim: 21.3 log2 intensity"
  )
  # made safe for HTML
  expect_identical(roi_tooltips("roi_1", "Vim", 2, unit = "<b>"), "roi_1<br/>Vim: 2 &lt;b&gt;")
  # on the figure, on the ROI and on its marker
  d <- marker_dataset()
  p <- make_figure(d, settings_for("Vim", view = list(
    marker_feature = "Vim_S72_norm", unit = "log2 intensity", marker_unit = "log2 ratio"
  )))
  expected <- "roi_1<br/>Vim: 3.2 log2 intensity<br/>Vim_S72_norm: -1.2 log2 ratio"
  expect_identical(roi_data(p)$tooltip[1], expected)
  expect_identical(marker_data(p)$tooltip[1], expected)
})

# ---- the legend's size (#44) ------------------------------------------------------------------

# The size in mm of each legend's color bar, or of its first key, as laid
# out on ggiraph's SVG device (the screen's): one row per legend, in order.
legend_sizes <- function(plot, width_mm = 120, height_mm = 100) {
  file <- withr::local_tempfile(fileext = ".svg")
  ggiraph::dsvg(file, width = width_mm / 25.4, height = height_mm / 25.4)
  device <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(device))
  layout <- ggplot2::ggplotGrob(plot)
  box <- layout$grobs[[which(layout$layout$name == "guide-box-right")]]
  guides <- box$grobs[grepl("^guides", box$layout$name)]
  rows <- lapply(guides, function(guide) {
    part <- guide$layout[guide$layout$name %in% c("bar", "key-1-1-bg"), ][1, ]
    data.frame(
      part = part$name,
      width = sum(grid::convertWidth(guide$widths[part$l:part$r], "mm", valueOnly = TRUE)),
      height = sum(grid::convertHeight(guide$heights[part$t:part$b], "mm", valueOnly = TRUE))
    )
  })
  do.call(rbind, rows)
}

test_that("by default the legend is as before: ggplot2's size, in the font size", {
  d <- fixture_dataset()
  p <- make_figure(d, settings_for("Vim", style = list(font_size_pt = 9)))
  expect_identical(p$theme$legend.title$size, 9)
  expect_identical(p$theme$legend.text$size, 9)
  # a key 1.2 lines wide (lines of the device's 12 pt, whatever the font
  # size), a bar 5 keys long
  bar <- legend_sizes(p)
  expect_equal(bar$height / bar$width, 5)
  expect_equal(bar$width, 1.2 * 12 * 1.2 * 25.4 / 72)
})

test_that("the color bar is drawn at the length and thickness given, in mm", {
  d <- fixture_dataset()
  sized <- function(...) legend_sizes(make_figure(d, settings_for("Vim", style = list(...))))
  bar <- sized(legend_bar_length_mm = 40, legend_bar_thickness_mm = 3)
  expect_identical(bar$part, "bar")
  expect_equal(c(bar$width, bar$height), c(3, 40))
  # one set, the other as before
  default <- sized()
  expect_equal(unlist(sized(legend_bar_length_mm = 60)[c("width", "height")]), c(width = default$width, height = 60))
  expect_equal(unlist(sized(legend_bar_thickness_mm = 2)[c("width", "height")]), c(width = 2, height = default$height))
})

test_that("a category legend's keys are squares the size of the thickness; the length does not change them", {
  d <- fixture_dataset()
  keys <- legend_sizes(make_figure(d, settings_for("Grade", style = list(legend_bar_thickness_mm = 4, legend_bar_length_mm = 50))))
  expect_identical(keys$part, "key-1-1-bg")
  expect_equal(c(keys$width, keys$height), c(4, 4))
})

test_that("the legend's title and text get their own sizes; the unit stays at 80% of the title", {
  d <- fixture_dataset()
  s <- settings_for("Vim", view = list(unit = "log2 intensity"), style = list(legend_title_size_pt = 12, legend_text_size_pt = 6))
  p <- make_figure(d, s)
  expect_identical(p$theme$legend.title$size, 12)
  expect_identical(p$theme$legend.text$size, 6)
  texts <- svg_texts(p)
  title <- texts[texts$text == "Vim", ]
  unit <- texts[texts$text == "log2 intensity", ]
  numbers <- texts[grepl("^[0-9.]+$", texts$text), ]
  expect_equal(numbers$size / title$size, rep(6 / 12, nrow(numbers)))
  expect_equal(unit$size / title$size, unit_size_ratio())
  expect_gt(unit$y, title$y) # still right below it
  expect_lt(unit$y - title$y, 2 * title$size)
  # the scale bar keeps the font size
  base <- svg_texts(make_figure(d, settings_for("Vim")))
  expect_identical(texts$size[grepl("µm", texts$text)], base$size[grepl("µm", base$text)])
  # only the title set: the numbers follow the font size
  title_only <- svg_texts(make_figure(d, settings_for("Vim", style = list(legend_title_size_pt = 12))))
  expect_identical(title_only$size[grepl("^[0-9.]+$", title_only$text)], base$size[grepl("^[0-9.]+$", base$text)])
})

test_that("both legends get the same size, the fill's and the marker's", {
  d <- marker_dataset()
  style <- list(legend_bar_length_mm = 25, legend_bar_thickness_mm = 4, legend_title_size_pt = 11)
  bars <- legend_sizes(make_figure(d, settings_for("Vim", view = list(marker_feature = "Vim_S72_norm"), style = style)))
  expect_identical(bars$part, c("bar", "bar"))
  expect_equal(bars$width, c(4, 4))
  expect_equal(bars$height, c(25, 25))
  texts <- svg_texts(make_figure(d, settings_for("Vim", view = list(marker_feature = "Vim_S72_norm"), style = style)))
  expect_identical(texts$size[texts$text == "Vim_S72_norm"], texts$size[texts$text == "Vim"])
  # a category marker's keys, under a color bar
  mixed <- legend_sizes(make_figure(d, settings_for("Vim", view = list(marker_feature = "Grade"), style = style)))
  expect_identical(mixed$part, c("bar", "key-1-1-bg"))
  expect_equal(c(mixed$width[2], mixed$height[2]), c(4, 4))
})

test_that("a long bar makes the legend taller than the image: the fitted height makes room for it", {
  d <- fixture_dataset() # a square image
  long <- list(width_mm = 100, legend_bar_length_mm = 150)
  layout <- figure_layout_mm(d, check_figure_settings(settings_for("Vim", style = long)))
  expect_gt(layout$legend_height, 150)
  height <- fit_height_mm(d, settings_for("Vim", style = long))
  expect_gte(height, round(layout$legend_height + layout$fixed_height))
  # two legends of that length are stacked: taller still
  two <- settings_for("Vim", view = list(marker_feature = "Vim_S72_norm"), style = long)
  expect_gt(fit_height_mm(marker_dataset(), two), height + 150)
  # a short bar leaves the height to the image, as before
  short <- list(width_mm = 100, legend_bar_length_mm = 10)
  expect_identical(fit_height_mm(d, settings_for("Vim", style = short)), fit_height_mm(d, settings_for("Vim", style = list(width_mm = 100, legend_bar_length_mm = 20))))
})

test_that("a thicker bar takes more of the width: the fitted width and height follow", {
  d <- fixture_dataset()
  thin <- fit_width_mm(d, settings_for("Vim", style = list(height_mm = 100, legend_bar_thickness_mm = 2)))
  thick <- fit_width_mm(d, settings_for("Vim", style = list(height_mm = 100, legend_bar_thickness_mm = 12)))
  expect_equal(thick - thin, 10, tolerance = 1)
  # the other way round from fit_height_mm(), as without the setting
  s <- settings_for("Vim", style = list(height_mm = 100, legend_bar_thickness_mm = 12, legend_bar_length_mm = 40))
  s$style$width_mm <- fit_width_mm(d, s)
  expect_lte(abs(fit_height_mm(d, s) - 100), 1)
})
