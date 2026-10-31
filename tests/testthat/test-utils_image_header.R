test_that("image_header() reads type and size of PNG, JPEG and TIFF", {
  for (f in c(png = "image.png", jpeg = "image.jpg", tiff = "image.tif")) {
    h <- image_header(test_path("fixtures", f))
    expect_identical(h$width, 200)
    expect_identical(h$height, 200)
  }
  expect_identical(image_header(test_path("fixtures", "image.png"))$format, "png")
  expect_identical(image_header(test_path("fixtures", "image.jpg"))$format, "jpeg")
  expect_identical(image_header(test_path("fixtures", "image.tif"))$format, "tiff")
})

test_that("image_header() reads width and height the right way round", {
  # A made-up 30 x 20 px picture (wider than high) in each format.
  pic <- magick::image_blank(30, 20, "orange")
  for (fmt in c("png", "jpeg", "tiff")) {
    path <- withr::local_tempfile(fileext = paste0(".", fmt))
    magick::image_write(pic, path, format = fmt)
    h <- image_header(path)
    expect_identical(c(h$width, h$height), c(30, 20), info = fmt)
  }
})

test_that("image_header() returns NULL for other files and NA sizes for cut-off files", {
  expect_null(image_header(test_path("fixtures", "features.csv")))

  cut <- withr::local_tempfile(fileext = ".png")
  writeBin(readBin(test_path("fixtures", "image.png"), "raw", 12), cut)
  h <- image_header(cut)
  expect_identical(h$format, "png")
  expect_true(is.na(h$width))

  cut <- withr::local_tempfile(fileext = ".jpg")
  writeBin(readBin(test_path("fixtures", "image.jpg"), "raw", 30), cut)
  expect_true(is.na(image_header(cut)$width))

  cut <- withr::local_tempfile(fileext = ".tif")
  writeBin(readBin(test_path("fixtures", "image.tif"), "raw", 8), cut)
  expect_true(is.na(image_header(cut)$width))
})
