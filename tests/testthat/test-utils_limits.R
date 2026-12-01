test_that("upload_limits() has every upload limit", {
  lim <- upload_limits()
  expect_identical(lim$image_pixels, 100e6)
  expect_identical(lim$image_mb, 300)
  expect_identical(lim$geojson_mb, 50)
  expect_identical(lim$qpproj_mb, 10)
  expect_identical(lim$table_mb, 200)
  expect_identical(lim$spatialdata_mb, 1024)
  expect_identical(lim$saved_mb, 1100)
})

test_that("Shiny's upload limit leaves room for the largest upload (saved work with a SpatialData file)", {
  expect_identical(max_request_bytes(upload_limits()), 1101 * 1024^2)
})

test_that("check_file_size() passes small files and stops with advice on large ones", {
  path <- test_path("fixtures", "features.csv")
  expect_silent(check_file_size(path, 1, "This table", "Do this."))

  expect_error(
    check_file_size(path, 0.0001, "This table", "Please remove columns."),
    class = "roiprot_problem"
  )
  expect_error(
    check_file_size(path, 0.0001, "This table", "Please remove columns."),
    "This table is 1 MB; the limit is 0.0001 MB. Please remove columns.",
    fixed = TRUE
  )
  expect_error(
    check_file_size(test_path("fixtures", "nothing-here.csv"), 1, "This table", ""),
    "could not be found"
  )
  empty <- withr::local_tempfile(fileext = ".csv")
  file.create(empty)
  expect_error(
    check_file_size(empty, 1, "This table", ""),
    "This table is empty. Please export it again", class = "roiprot_problem"
  )
})

test_that("each kind of upload has its limit, name and advice", {
  kinds <- upload_kinds()
  expect_named(kinds, c("image", "rois", "project", "table", "metadata", "spatialdata", "saved"))
  for (k in kinds) {
    expect_true(k$limit %in% names(upload_limits()))
    expect_match(k$what, "^This ")
    expect_match(k$advice, "\\.$")
  }
  expect_error(
    check_upload_size(test_path("fixtures", "features.csv"), "table", list(table_mb = 0.0001)),
    "This feature data file is 1 MB; the limit is 0.0001 MB. Please remove the columns", class = "roiprot_problem"
  )
  expect_identical(
    text_too_large("This image", 400.2, 300, "Do this."),
    "This image is 401 MB; the limit is 300 MB. Do this."
  )
})
