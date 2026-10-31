test_that("upload_limits() has every upload limit", {
  lim <- upload_limits()
  expect_identical(lim$image_pixels, 100e6)
  expect_identical(lim$image_mb, 300)
  expect_identical(lim$geojson_mb, 50)
  expect_identical(lim$qpproj_mb, 10)
  expect_identical(lim$table_mb, 200)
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
})

test_that("format_count() and format_examples() make short readable text", {
  expect_identical(format_count(100e6), "100,000,000")
  expect_identical(format_count(4000), "4,000")
  expect_identical(format_examples(c("a", "b", "c", "d")), "a, b, c")
  expect_identical(format_examples("a"), "a")
})
