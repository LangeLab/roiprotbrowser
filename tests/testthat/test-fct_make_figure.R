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
})

test_that("the palette drop-down lists every number palette once, in order", {
  expect_identical(unlist(number_palette_choices(), use.names = FALSE), names(number_palettes()))
})
