project_images <- function(width, height, pixel_um = 0.225, name = "slide_a") {
  data.frame(
    name = name, width = width, height = height,
    pixel_width_um = pixel_um, pixel_height_um = pixel_um
  )
}

# ---- image scale ------------------------------------------------------------------

test_that("image_scale() works out the scale from the project file", {
  p <- fixture_parts()
  s <- image_scale(200, 200, p$project$images)
  expect_identical(s$status, "ok")
  expect_identical(s$source, "project file")
  expect_identical(s$image_name, "made_up_slide.czi - TR1")
  expect_identical(c(s$full_width, s$full_height), c(4000, 4000))
  expect_identical(c(s$factor_x, s$factor_y), c(20, 20))
  expect_equal(c(s$pixel_width_um, s$pixel_height_um), c(4.5, 4.5))
  expect_identical(s$messages$level, "note")
  expect_identical(s$messages$text, paste(
    "Image scale from the QuPath project file: the image is 20\u00d7 smaller than",
    "the full-size image, so one image pixel is 4.5 \u00b5m."
  ))
})

test_that("image_scale() allows the rounding of QuPath's export size", {
  # the real-data example: 38,699 x 38,695 px exported 4x smaller
  s <- image_scale(9674, 9674, project_images(38699, 38695))
  expect_identical(s$status, "ok")
  expect_equal(s$pixel_width_um, 0.225 * 38699 / 9674)
  expect_match(s$messages$text, "4\u00d7 smaller", fixed = TRUE)

  # a small image, where one pixel of rounding is a larger share
  expect_identical(image_scale(50, 51, project_images(1001, 1019))$status, "ok")
})

test_that("image_scale() warns, and does not align, when the image is cropped", {
  s <- image_scale(150, 200, project_images(4000, 4000))
  expect_identical(s$status, "does not fit")
  expect_equal(c(s$factor_x, s$factor_y), c(4000 / 150, 20))
  expect_identical(s$messages$level, "warning")
  expect_match(s$messages$text, "26.67\u00d7 smaller in width but 20\u00d7 in height", fixed = TRUE)
  expect_match(s$messages$text, "may be\ncropped|may be cropped")

  s <- image_scale(5000, 5000, project_images(4000, 4000))
  expect_identical(s$status, "does not fit")
  expect_match(s$messages$text, "larger than the full-size image", fixed = TRUE)
})

test_that("image_scale() uses the project image given by name", {
  p <- read_qupath_project(test_path("fixtures", "project_two_images.qpproj"))
  s <- image_scale(200, 200, p$images)
  expect_identical(s$status, "choose image")
  expect_identical(s$factor_x, NA_real_)
  expect_identical(nrow(s$messages), 0L) # the project reader already says so

  s <- image_scale(200, 200, p$images, image_name = "made_up_slide.czi - TR1")
  expect_identical(s$status, "ok")
  expect_identical(s$factor_x, 20)

  # the second image has a different shape than the uploaded one
  s <- image_scale(200, 200, p$images, image_name = "made_up_slide_2.czi - TR1")
  expect_identical(s$status, "does not fit")
  # ... and fits an image of the right shape, but has no pixel size
  s <- image_scale(300, 200, p$images, image_name = "made_up_slide_2.czi - TR1")
  expect_identical(s$status, "ok")
  expect_identical(s$pixel_width_um, NA_real_)
  expect_identical(
    s$messages$text,
    "Image scale from the QuPath project file: the image is 10\u00d7 smaller than the full-size image."
  )

  s <- image_scale(200, 200, p$images, image_name = "not_there")
  expect_identical(s$status, "choose image")
  expect_identical(s$messages$level, "warning")
  expect_match(s$messages$text, "no image called \"not_there\"", fixed = TRUE)
})

test_that("image_scale() asks for a typed factor without a project file", {
  for (images in list(NULL, project_images(4000, 4000)[0, ], project_images(NA, NA))) {
    s <- image_scale(200, 200, images)
    expect_identical(s$status, "type factor")
    expect_identical(s$factor_x, NA_real_)
  }
  s <- image_scale(200, 200)
  expect_identical(s$messages$level, "warning")
  expect_match(s$messages$text, "Please type the\ndownsample factor|Please type the downsample factor")
})

test_that("image_scale() uses a typed factor and pixel size", {
  s <- image_scale(200, 200, downscale = 20, pixel_size_um = 0.225)
  expect_identical(s$status, "ok")
  expect_identical(s$source, "typed")
  expect_identical(c(s$full_width, s$full_height), c(4000, 4000))
  expect_equal(s$pixel_width_um, 4.5)
  expect_match(s$messages$text, "^Image scale typed by hand: the image is 20\u00d7 smaller")

  s <- image_scale(200, 200, downscale = 20)
  expect_identical(s$pixel_width_um, NA_real_)
  expect_match(s$messages$text, "Without the pixel size there is no scale bar.", fixed = TRUE)

  # typed values win over the project file
  p <- fixture_parts()
  s <- image_scale(200, 200, p$project$images, downscale = 10)
  expect_identical(s$source, "typed")
  expect_identical(s$factor_x, 10)
  # a typed pixel size fills in a project image without one
  s <- image_scale(300, 200, project_images(3000, 2000, NA), pixel_size_um = 0.5)
  expect_identical(s$source, "project file")
  expect_equal(s$pixel_width_um, 5)
})

test_that("image_scale() stops calmly on typed values that are not numbers above 0", {
  expect_error(image_scale(200, 200, downscale = 0), class = "roiprot_problem")
  expect_error(image_scale(200, 200, downscale = "4"), "downsample factor must be a number", fixed = TRUE)
  expect_error(image_scale(200, 200, downscale = 4, pixel_size_um = -1), "pixel size", fixed = TRUE)
})

# ---- alignment ----------------------------------------------------------------------

test_that("align_rois() divides by the factor and flips y", {
  p <- fixture_parts()
  s <- image_scale(200, 200, p$project$images)
  rois <- align_rois(p$rois$rois, s, 200)
  # roi_1 is x 400-1000, y 400-1000 (from the top) at full size
  expect_equal(as.numeric(sf::st_bbox(rois[1, ])), c(20, 150, 50, 180))
  # roi_3 keeps its hole: (1000^2 - 400^2) / 20^2
  expect_equal(as.numeric(sf::st_area(rois[3, ])), 2100)
  expect_identical(rois$name, p$rois$rois$name)

  extra <- read_rois(test_path("fixtures", "rois_extra.geojson"))$rois
  aligned <- sf::st_geometry(align_rois(extra, s, 200))[[1]]
  expect_s3_class(aligned, "MULTIPOLYGON")
  expect_length(aligned[[2]], 2)
})

test_that("aligned ROIs sit on their shapes in the image", {
  p <- fixture_parts()
  s <- image_scale(p$image$width, p$image$height, p$project$images)
  rois <- align_rois(p$rois$rois, s, p$image$height)
  image <- p$image$image
  background <- image[1]
  inside <- sf::st_coordinates(sf::st_point_on_surface(sf::st_geometry(rois)))
  # image rows count from the top, the figure's y from the bottom
  rows <- ceiling(p$image$height - inside[, "Y"])
  cols <- ceiling(inside[, "X"])
  # a nativeRaster stores its pixels row by row
  expect_true(all(image[(rows - 1) * p$image$width + cols] != background))
})

test_that("rois_outside() names ROIs that do not fit on the image", {
  p <- fixture_parts()
  rois <- align_rois(p$rois$rois, image_scale(200, 200, downscale = 20), 200)
  expect_identical(rois_outside(rois, 200, 200), character())
  rois <- align_rois(p$rois$rois, image_scale(200, 200, downscale = 15), 200)
  expect_identical(rois_outside(rois, 200, 200), c("roi_3", "roi_5", "roi_6"))
  expect_match(text_rois_outside(c("roi_3", "roi_5")), "^2 ROIs lie partly outside the image")
})
