test_that("crop_area() is the whole image without a crop", {
  d <- fixture_dataset()
  expect_identical(crop_area(d, NULL), list(x_min = 0, x_max = 200, y_min = 0, y_max = 200))
})

test_that("crop_area() widens the crop to whole pixels and keeps it on the image", {
  d <- fixture_dataset()
  expect_identical(
    crop_area(d, list(x_min = 10.4, x_max = 20.2, y_min = 30.9, y_max = 40)),
    list(x_min = 10, x_max = 21, y_min = 30, y_max = 40)
  )
  expect_identical(
    crop_area(d, list(x_min = -50, x_max = 250, y_min = 190, y_max = 300)),
    list(x_min = 0, x_max = 200, y_min = 190, y_max = 200)
  )
  expect_error(
    crop_area(d, list(x_min = 300, x_max = 400, y_min = 0, y_max = 10)),
    "outside the image", class = "roiprot_problem"
  )
})

test_that("cut_image() keeps the whole image as it is", {
  image <- fixture_dataset()$image$image
  expect_identical(cut_image(image, list(x_min = 0, x_max = 200, y_min = 0, y_max = 200)), image)
})

test_that("cut_image() cuts out exactly the crop area (y counted from the bottom)", {
  pixels <- matrix(seq_len(4 * 6), nrow = 4, ncol = 6) # 6 wide, 4 high
  image <- native_image(pixels)
  # x from 1 to 4 = columns 2 to 4; y from 0 to 2 = the 2 bottom rows
  cut <- cut_image(image, list(x_min = 1, x_max = 4, y_min = 0, y_max = 2))
  expect_s3_class(cut, "nativeRaster")
  expect_identical(dim(cut), c(2L, 3L))
  expect_identical(image_matrix(cut), pixels[3:4, 2:4])
})

test_that("cut_image() shrinks to the width asked for, and never enlarges", {
  pixels <- matrix(seq_len(8 * 8), nrow = 8)
  image <- native_image(pixels)
  whole <- list(x_min = 0, x_max = 8, y_min = 0, y_max = 8)
  half <- cut_image(image, whole, width_px = 4)
  expect_identical(dim(half), c(4L, 4L))
  # each new pixel is the one under its centre: rows and columns 2, 4, 6, 8
  expect_identical(image_matrix(half), pixels[c(2, 4, 6, 8), c(2, 4, 6, 8)])
  expect_identical(cut_image(image, whole, width_px = 100), image)
  crop <- cut_image(image, list(x_min = 0, x_max = 4, y_min = 0, y_max = 2), width_px = 100)
  expect_identical(dim(crop), c(2L, 4L))
})

test_that("adjust_image() inverts colors and keeps transparency", {
  image <- native_image(matrix(c(pixel(0, 0, 0), pixel(255, 128, 10, 100)), nrow = 1))
  inverted <- adjust_image(image, invert = TRUE, grayscale = FALSE)
  expect_s3_class(inverted, "nativeRaster")
  expect_identical(image_matrix(inverted), matrix(c(pixel(255, 255, 255), pixel(0, 127, 245, 100)), nrow = 1))
  expect_identical(adjust_image(inverted, invert = TRUE, grayscale = FALSE), image)
  expect_identical(adjust_image(image, invert = FALSE, grayscale = FALSE), image)
})

test_that("adjust_image() makes grayscale from the plain average of red, green and blue", {
  image <- native_image(matrix(c(pixel(255, 0, 0), pixel(0, 0, 255, 50), pixel(10, 20, 31)), nrow = 1))
  gray <- adjust_image(image, invert = FALSE, grayscale = TRUE)
  expect_identical(
    image_matrix(gray),
    matrix(c(pixel(85, 85, 85), pixel(85, 85, 85, 50), pixel(20, 20, 20)), nrow = 1)
  )
  both <- adjust_image(image, invert = TRUE, grayscale = TRUE)
  expect_identical(image_matrix(both)[1], pixel(170, 170, 170))
})

test_that("set_image_opacity() changes only the transparency", {
  image <- native_image(matrix(c(pixel(255, 128, 10), pixel(1, 2, 3, 100)), nrow = 1))
  expect_identical(
    image_matrix(set_image_opacity(image, 0.5)),
    matrix(c(pixel(255, 128, 10, 128), pixel(1, 2, 3, 50)), nrow = 1)
  )
  expect_identical(set_image_opacity(image, 1), image)
  expect_identical(image_matrix(set_image_opacity(image, 0))[1], pixel(255, 128, 10, 0))
})

test_that("the pixel black with alpha 128 (R's NA) is handled like any other", {
  black <- native_image(matrix(pixel(0, 0, 0), nrow = 1))
  half <- set_image_opacity(black, 0.5)
  expect_identical(image_matrix(half)[1], pixel(0, 0, 0, 128))
  expect_true(is.na(image_matrix(half)[1])) # the same bits as NA
  expect_identical(image_matrix(adjust_image(half, invert = TRUE, grayscale = FALSE))[1], pixel(255, 255, 255, 128))
  expect_identical(image_matrix(set_image_opacity(half, 0.5))[1], pixel(0, 0, 0, 64))
  red <- native_image(matrix(pixel(255, 0, 0), nrow = 1))
  expect_identical(image_matrix(set_image_opacity(red, 0.5))[1], pixel(255, 0, 0, 128))
})

test_that("figure_image() cuts, shrinks and adjusts once, and says what it shows", {
  d <- fixture_dataset()
  s <- figure_settings(
    view = list(crop = list(x_min = 0, x_max = 100, y_min = 100, y_max = 200)),
    style = list(invert = TRUE)
  )
  image <- figure_image(d, s, width_px = 50)
  expect_identical(names(image), c("image", "area", "invert", "grayscale", "interpolate"))
  expect_identical(dim(image$image), c(50L, 50L))
  expect_identical(image$area, list(x_min = 0, x_max = 100, y_min = 100, y_max = 200))
  expect_true(image$invert)
  expect_false(image$grayscale)
  # the top-left corner of the image, inverted
  corner <- image_matrix(d$image$image)[2, 2]
  expect_identical(image_matrix(image$image)[1, 1], bitwXor(corner, 16777215L))
})
