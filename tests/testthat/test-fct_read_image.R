test_that("read_image() reads a PNG into a nativeRaster", {
  res <- read_image(test_path("fixtures", "image.png"))
  expect_s3_class(res$image, "nativeRaster")
  expect_identical(dim(res$image), c(200L, 200L))
  expect_identical(res$width, 200L)
  expect_identical(res$height, 200L)
  expect_identical(res$format, "png")
  expect_identical(nrow(res$messages), 0L)
})

test_that("read_image() gives TIFF the same compact format and the same pixels as PNG", {
  png <- read_image(test_path("fixtures", "image.png"))
  tif <- read_image(test_path("fixtures", "image.tif"))
  expect_s3_class(tif$image, "nativeRaster")
  expect_identical(tif$format, "tiff")
  expect_identical(attributes(tif$image), attributes(png$image))
  expect_identical(unclass(tif$image), unclass(png$image))
})

test_that("read_image() reads JPEG, with a calm note that PNG is sharper", {
  png <- read_image(test_path("fixtures", "image.png"))
  jpg <- read_image(test_path("fixtures", "image.jpg"))
  expect_s3_class(jpg$image, "nativeRaster")
  expect_identical(dim(jpg$image), c(200L, 200L))
  expect_identical(jpg$format, "jpeg")
  expect_identical(jpg$messages$level, "note")
  expect_match(jpg$messages$text, "PNG")

  # JPEG is lossy, so pixels are only close: compare the red channel.
  red <- function(x) bitwAnd(as.integer(x), 255L)
  expect_lt(mean(abs(red(jpg$image) - red(png$image))), 5)
})

test_that("read_image() checks the pixel limit before loading the image", {
  local_mocked_bindings(
    readPNG = function(...) stop("the image was loaded"),
    .package = "png"
  )
  lim <- upload_limits()
  lim$image_pixels <- 30000
  expect_error(
    read_image(test_path("fixtures", "image.png"), limits = lim),
    class = "roiprot_problem"
  )
  msg <- tryCatch(
    read_image(test_path("fixtures", "image.png"), limits = lim),
    roiprot_problem = conditionMessage
  )
  expect_match(msg, "200 \u00d7 200 pixels (0.04 million)", fixed = TRUE)
  expect_match(msg, "about 2\u00d7 smaller", fixed = TRUE)
})

test_that("read_image() stops calmly on large, wrong or damaged files", {
  lim <- upload_limits()
  lim$image_mb <- 0.0001
  expect_error(
    read_image(test_path("fixtures", "image.png"), limits = lim),
    "This image is 1 MB; the limit is 0.0001 MB"
  )

  expect_error(
    read_image(test_path("fixtures", "features.csv")),
    "not a PNG, JPEG or TIFF image", class = "roiprot_problem"
  )

  cut <- withr::local_tempfile(fileext = ".png")
  writeBin(readBin(test_path("fixtures", "image.png"), "raw", 100), cut)
  expect_error(read_image(cut), "could not be read", class = "roiprot_problem")
})
