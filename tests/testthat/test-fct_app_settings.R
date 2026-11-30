test_that("the controls' values become settings", {
  built <- app_settings(
    view = list(feature = "Vim", crop = NULL),
    style = list(number_palette = "magma", roi_opacity = 0.5, width_mm = 120),
    color_range = list(Vim = list(min = 1, max = NA)),
    legend_titles = list(Vim = "Vimentin (a.u.)"),
    labels = list(show = "id", texts = list(roi_2 = "Tumor A"), seed = 4)
  )
  expect_identical(built$messages, new_messages())
  expect_identical(built$settings$legend_titles, list(Vim = "Vimentin (a.u.)"))
  s <- built$settings
  expect_identical(s$view$feature, "Vim")
  expect_null(s$view$crop)
  expect_identical(s$style[c("number_palette", "roi_opacity", "width_mm")], list(number_palette = "magma", roi_opacity = 0.5, width_mm = 120))
  expect_identical(s$color_range, list(Vim = list(min = 1, max = NA_real_)))
  expect_identical(s$labels$texts, list(roi_2 = "Tumor A"))
  expect_identical(s$labels$seed, 4)
})

test_that("legend titles that cannot be used are left out, with a problem message", {
  built <- app_settings(legend_titles = list(Vim = 1))
  expect_identical(built$settings$legend_titles, list())
  expect_identical(built$messages$level, "problem")
  expect_match(built$messages$text, "legend titles")
})

test_that("the legend titles in italics become settings; a bad list is left out, with a problem message", {
  built <- app_settings(italic_titles = c("Vim", "Gls"))
  expect_identical(built$messages, new_messages())
  expect_identical(built$settings$italic_titles, c("Vim", "Gls"))
  built <- app_settings(italic_titles = c("Vim", "Vim"))
  expect_identical(built$settings$italic_titles, character())
  expect_identical(built$messages$level, "problem")
  expect_match(built$messages$text, "legend titles in italics")
})

test_that("a control not in the page yet keeps its default", {
  built <- app_settings(style = list(legend = NULL, font_size_pt = 10), labels = list(color = NULL))
  expect_identical(built$messages, new_messages())
  expect_true(built$settings$style$legend)
  expect_identical(built$settings$style$font_size_pt, 10)
  expect_identical(built$settings$labels$color, figure_settings()$labels$color)
})

test_that("a value that cannot be used keeps its default, with a problem message for each", {
  built <- app_settings(
    style = list(width_mm = 0, height_mm = NA, roi_opacity = 0.3),
    color_range = list(Vim = list(min = 5, max = 2), Actb = list(min = 0, max = 10)),
    labels = list(seed = 1.5)
  )
  s <- built$settings
  defaults <- figure_settings()
  expect_identical(s$style$width_mm, defaults$style$width_mm)
  expect_identical(s$style$height_mm, defaults$style$height_mm)
  expect_identical(s$style$roi_opacity, 0.3)
  expect_identical(s$labels$seed, defaults$labels$seed)
  # only the bad range is left out
  expect_identical(names(s$color_range), "Actb")

  expect_identical(built$messages$level, rep("problem", 4))
  expect_identical(built$messages$text[1], "The figure width must be a number from 10 to 1,000. The figure uses the default for now.")
  expect_match(built$messages$text[2], "The figure height must be", fixed = TRUE)
  expect_match(built$messages$text[3], "The label seed must be a whole number", fixed = TRUE)
  expect_identical(built$messages$text[4], text_color_range_not_used("Vim"))
})

test_that("an empty scale bar length means a length that fits", {
  built <- app_settings(style = list(scale_bar_um = NA))
  expect_identical(built$messages, new_messages())
  expect_identical(built$settings$style$scale_bar_um, NA_real_)
})

# ---- crop ---------------------------------------------------------------------------

image_200 <- list(image = list(width = 200, height = 100))
whole_200 <- list(x_min = 0, x_max = 200, y_min = 0, y_max = 100)

test_that("the view in the browser becomes a crop in image pixels, y counted from the bottom", {
  # the left half and the top 40% of the image in view
  crop <- view_to_crop(list(left = 0, right = 0.5, top = 0, bottom = 0.4), whole_200, image_200)
  expect_identical(crop, list(x_min = 0, x_max = 100, y_min = 60, y_max = 100))

  # inside a crop: fractions of the crop, not of the image
  area <- list(x_min = 100, x_max = 200, y_min = 0, y_max = 50)
  crop <- view_to_crop(list(left = 0.25, right = 0.75, top = 0.5, bottom = 1), area, image_200)
  expect_identical(crop, list(x_min = 125, x_max = 175, y_min = 0, y_max = 25))
})

test_that("a view crop is widened to whole pixels and kept inside the image", {
  crop <- view_to_crop(list(left = -0.3, right = 0.333, top = 0.105, bottom = 1.4), whole_200, image_200)
  expect_identical(crop, list(x_min = 0, x_max = 67, y_min = 0, y_max = 90))
  # tiny rounding errors from the browser do not add a pixel
  crop <- view_to_crop(list(left = 0.25, right = 0.5000000001, top = 0, bottom = 0.5), whole_200, image_200)
  expect_identical(crop$x_max, 100)
})

test_that("a view showing the whole image, or none of it, does not crop", {
  # no zoom: the view shows the image and the legend around it
  expect_null(view_to_crop(list(left = -0.1, right = 1.3, top = -0.05, bottom = 1.05), whole_200, image_200))
  # the image panned out of view: the crop stays as it is
  area <- list(x_min = 100, x_max = 200, y_min = 0, y_max = 50)
  expect_identical(view_to_crop(list(left = 1.2, right = 2, top = 0, bottom = 1), area, image_200), area)
})

test_that("typed edges become a crop, or a message when they cannot be used", {
  typed <- typed_crop(list(left = 10, right = 60.5, bottom = 0, top = 40), image_200)
  expect_null(typed$message)
  expect_identical(typed$crop, list(x_min = 10, x_max = 61, y_min = 0, y_max = 40))

  # beyond the edge is kept inside the image; the whole image is no crop
  expect_identical(typed_crop(list(left = 150, right = 300, bottom = -5, top = 50), image_200)$crop, list(x_min = 150, x_max = 200, y_min = 0, y_max = 50))
  expect_null(typed_crop(list(left = 0, right = 200, bottom = 0, top = 100), image_200)$crop)

  message <- text_crop_not_used(200, 100)
  expect_identical(typed_crop(list(left = 60, right = 10, bottom = 0, top = 40), image_200), list(message = message))
  expect_identical(typed_crop(list(left = NA, right = 10, bottom = 0, top = 40), image_200), list(message = message))
  expect_identical(typed_crop(list(left = 300, right = 400, bottom = 0, top = 40), image_200), list(message = message))
  expect_match(message, "0 to 200 pixels across, 0 to 100 up", fixed = TRUE)
})
