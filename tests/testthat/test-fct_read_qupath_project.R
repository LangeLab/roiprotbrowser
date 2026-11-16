test_that("read_qupath_project() reads image name, full size and pixel size", {
  res <- read_qupath_project(test_path("fixtures", "project.qpproj"))
  expect_identical(
    res$images,
    data.frame(
      name = "made_up_slide.czi - TR1",
      width = 4000, height = 4000,
      pixel_width_um = 0.225, pixel_height_um = 0.225
    )
  )
  expect_identical(nrow(res$messages), 0L)
})

test_that("read_qupath_project() never keeps folder paths", {
  for (f in c("project.qpproj", "project_two_images.qpproj")) {
    res <- read_qupath_project(test_path("fixtures", f))
    text <- c(unlist(res$images), unlist(res$messages))
    expect_false(any(grepl("made/up|file:", text)), info = f)
    expect_false(any(grepl("/", text, fixed = TRUE)), info = f)
  }
})

test_that("read_qupath_project() lists several images, with a missing pixel size as NA", {
  res <- read_qupath_project(test_path("fixtures", "project_two_images.qpproj"))
  expect_identical(res$images$name, c("made_up_slide.czi - TR1", "made_up_slide_2.czi - TR1"))
  expect_identical(res$images$width, c(4000, 3000))
  expect_identical(res$images$height, c(4000, 2000))
  expect_identical(res$images$pixel_width_um, c(0.225, NA))

  expect_identical(res$messages$level, c("note", "warning"))
  expect_match(res$messages$text[1], "2 images")
  expect_match(res$messages$text[2], "made_up_slide_2.czi - TR1", fixed = TRUE)
  expect_match(res$messages$text[2], "scale bar")
})

test_that("read_qupath_project() finds fields by name, wherever they are", {
  # A made-up future layout: fields moved and new ones added.
  project <- list(
    version = "9.9",
    images = list(list(
      imageName = "made_up.tif",
      server = list(info = list(
        height = 300, width = 500, extra = list(width = 1),
        pixelCalibration = list(
          pixelWidth = list(value = 450, unit = "nm"),
          pixelHeight = list(value = 0.0005, unit = "mm")
        )
      ))
    ))
  )
  path <- withr::local_tempfile(fileext = ".qpproj")
  jsonlite::write_json(project, path, auto_unbox = TRUE)
  res <- read_qupath_project(path)
  expect_identical(res$images$width, 500)
  expect_identical(res$images$height, 300)
  expect_equal(res$images$pixel_width_um, 0.45)
  expect_equal(res$images$pixel_height_um, 0.5)
})

test_that("read_qupath_project() warns when the file has no image sizes", {
  path <- withr::local_tempfile(fileext = ".qpproj")
  jsonlite::write_json(list(version = "0.7.0", images = list()), path, auto_unbox = TRUE)
  res <- read_qupath_project(path)
  expect_identical(nrow(res$images), 0L)
  expect_identical(res$messages$level, "warning")
  expect_match(res$messages$text, "downsample factor")

  jsonlite::write_json(
    list(images = list(list(imageName = "a.tif"))), path, auto_unbox = TRUE
  )
  res <- read_qupath_project(path)
  expect_identical(res$images$width, NA_real_)
  expect_match(res$messages$text, "no size", all = FALSE)
})

test_that("read_qupath_project() stops calmly on large or wrong files", {
  lim <- upload_limits()
  lim$qpproj_mb <- 0.0001
  expect_error(
    read_qupath_project(test_path("fixtures", "project.qpproj"), limits = lim),
    "the limit is 0.0001 MB", class = "roiprot_problem"
  )
  expect_error(
    read_qupath_project(test_path("fixtures", "features.csv")),
    "could not be read as a QuPath project file", class = "roiprot_problem"
  )
})
