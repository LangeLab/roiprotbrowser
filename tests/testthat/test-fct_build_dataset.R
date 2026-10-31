fixture_paths <- function() {
  list(
    image = test_path("fixtures", "image.png"),
    rois = test_path("fixtures", "rois.geojson"),
    project = test_path("fixtures", "project.qpproj"),
    table = test_path("fixtures", "features.csv")
  )
}

test_that("build_dataset() turns the four files into one aligned, matched dataset", {
  f <- fixture_paths()
  d <- build_dataset(f$image, f$rois, f$project, f$table)
  expect_s3_class(d, "roiprot_dataset")
  expect_identical(
    names(d),
    c(
      "image", "rois", "features", "column_types", "id", "scale", "matching",
      "not_linked", "needs", "messages"
    )
  )
  expect_identical(d$needs, character())

  expect_s3_class(d$image$image, "nativeRaster")
  expect_identical(c(d$image$width, d$image$height), c(200L, 200L))

  expect_identical(d$rois$id, paste0("roi_", 1:6))
  expect_equal(as.numeric(sf::st_bbox(d$rois)), c(20, 20, 170, 180))

  expect_identical(nrow(d$features), 6L)
  expect_identical(d$features$Vim, c(3.2, 4.7, NA, 2.1, 5.5, NA))
  expect_identical(d$column_types[["Grade"]], "category")

  expect_identical(d$id[c("source", "column", "status")], list(source = "name", column = "ROI", status = "found"))
  expect_identical(d$scale$status, "ok")
  expect_identical(d$scale$factor_x, 20)
  expect_false("messages" %in% names(d$scale))
  expect_identical(d$matching$rows_without_roi, "roi_7")
})

test_that("build_dataset() collects all messages, readers' first", {
  f <- fixture_paths()
  d <- build_dataset(f$image, f$rois, f$project, f$table)
  m <- d$messages
  expect_identical(names(m), c("level", "text"))
  expect_true(all(m$level == "note"))
  expect_match(m$text[1], "QuPath measurements") # from read_rois()
  expect_match(m$text[2], "may share a name") # from read_feature_table()
  expect_true(any(grepl("^ROI ID taken from annotation name", m$text)))
  expect_true(any(grepl("^Image scale from the QuPath project file", m$text)))
  expect_true(any(grepl("roi_6", m$text)))
})

test_that("build_dataset() takes reader results as well as file paths", {
  f <- fixture_paths()
  p <- fixture_parts()
  expect_equal(
    build_dataset(p$image, p$rois, p$project, p$table),
    build_dataset(f$image, f$rois, f$project, f$table)
  )
})

test_that("build_dataset() stops with the problem of a part that could not be read", {
  p <- fixture_parts()
  failed <- read_safely(read_image(test_path("fixtures", "not_there.png")))
  expect_error(
    build_dataset(failed, p$rois),
    "This image could not be found. Please upload it again.", fixed = TRUE
  )
  expect_error(build_dataset(p$image, list(x = 1)), class = "roiprot_problem")
})

test_that("build_dataset() passes the ROI ID choices made by hand", {
  p <- fixture_parts()
  d <- build_dataset(p$image, p$rois, p$project, p$table, id_source = "class", id_column = "ROI")
  expect_identical(d$id$source, "class")
  expect_identical(d$id$status, "set by hand")
})

test_that("build_dataset() needs a choice when the ROI ID is not clear", {
  p <- fixture_parts()
  p$rois$rois$class <- paste0("sample_", 1:6)
  p$table$table$Sample <- paste0("sample_", c(1:5, 7))
  p$table$column_types[["Sample"]] <- "category"
  d <- build_dataset(p$image, p$rois, p$project, p$table)
  expect_identical(d$needs, "roi_id")
  expect_identical(d$rois$id, rep(NA_character_, 6))
  # QuPath measurements belong to the ROIs, so they are there already
  expect_identical(names(d$features), c("Area \u00b5m^2 (QuPath)", "Cells inside (QuPath)"))
  # the scale does not depend on the ID
  expect_equal(as.numeric(sf::st_bbox(d$rois)), c(20, 20, 170, 180))
  expect_named(d$id$options, c("source", "column", "rois_with_id", "ids_matched", "rois_matched"))

  d <- build_dataset(p$image, p$rois, p$project, p$table, id_source = "class")
  expect_identical(d$needs, character())
  expect_identical(d$id$column, "Sample")
})

test_that("build_dataset() without a project file needs a typed factor", {
  p <- fixture_parts()
  d <- build_dataset(p$image, p$rois, table = p$table)
  expect_identical(d$needs, "scale")
  expect_identical(d$scale$status, "type factor")
  # not aligned yet: still in full-resolution pixels
  expect_equal(as.numeric(sf::st_bbox(d$rois)), as.numeric(sf::st_bbox(p$rois$rois)))
  expect_true(any(grepl("Please type the downscale factor", d$messages$text)))

  d <- build_dataset(p$image, p$rois, table = p$table, downscale = 20)
  expect_identical(d$needs, character())
  expect_identical(d$scale$pixel_width_um, NA_real_)
  expect_equal(as.numeric(sf::st_bbox(d$rois)), c(20, 20, 170, 180))
})

test_that("build_dataset() uses the project image given by name", {
  p <- fixture_parts()
  project <- read_qupath_project(test_path("fixtures", "project_two_images.qpproj"))
  d <- build_dataset(p$image, p$rois, project, p$table)
  expect_identical(d$needs, "scale")
  expect_identical(d$scale$status, "choose image")

  d <- build_dataset(p$image, p$rois, project, p$table, image_name = "made_up_slide.czi - TR1")
  expect_identical(d$needs, character())
  expect_equal(d$scale$pixel_width_um, 4.5)
})

test_that("build_dataset() does not align ROIs on a cropped image", {
  p <- fixture_parts()
  d <- build_dataset(fake_image(150, 200), p$rois, p$project, p$table)
  expect_identical(d$needs, "scale")
  expect_identical(d$scale$status, "does not fit")
  expect_true(any(grepl("may be cropped", d$messages$text[d$messages$level == "warning"])))
  expect_equal(as.numeric(sf::st_bbox(d$rois)), as.numeric(sf::st_bbox(p$rois$rois)))
})

test_that("build_dataset() warns when ROIs reach outside the image", {
  p <- fixture_parts()
  d <- build_dataset(p$image, p$rois, table = p$table, downscale = 15)
  warning <- d$messages$text[d$messages$level == "warning"]
  expect_identical(warning, paste(
    "3 ROIs lie partly outside the image (roi_3, roi_5, roi_6). The image may be",
    "cropped, or the downscale factor may be wrong."
  ))
})

test_that("build_dataset() works with QuPath measurements and no table", {
  p <- fixture_parts()
  d <- build_dataset(p$image, p$rois, p$project)
  expect_identical(d$id$status, "no table")
  expect_identical(d$rois$id, paste0("roi_", 1:6))
  expect_identical(ncol(d$features), 2L)
  expect_false("warning" %in% d$messages$level)

  # no table and no measurements: nothing to show yet
  p$rois$measurements <- data.frame(row.names = 1:6)
  d <- build_dataset(p$image, p$rois, p$project)
  expect_identical(ncol(d$features), 0L)
  expect_true(any(grepl("There are no features to show yet", d$messages$text)))
})

test_that("build_dataset() lists annotations without an ID with the lines and points", {
  p <- fixture_parts()
  extra <- read_rois(test_path("fixtures", "rois_extra.geojson"))
  d <- build_dataset(p$image, extra, p$project, p$table, id_source = "name", id_column = "ROI")
  expect_identical(
    d$not_linked,
    data.frame(
      name = c(NA, "line_1", NA), class = c(NA, NA, "point_1"),
      type = c("no ID", "line", "point")
    )
  )
})

test_that("build_dataset() applies column types set by hand", {
  p <- fixture_parts()
  d <- build_dataset(p$image, p$rois, p$project, p$table, column_types = c(Vim = "category"))
  expect_identical(d$column_types[["Vim"]], "category")
  expect_identical(d$features$Vim, c("3.2", "4.7", NA, "2.1", "5.5", NA))
})

test_that("print() gives a short summary of the dataset", {
  p <- fixture_parts()
  d <- build_dataset(p$image, p$rois, p$project, p$table)
  out <- capture.output(print(d))
  expect_identical(out[1], "ROI dataset")
  expect_match(out, "Image: 200 \u00d7 200 px (png)", fixed = TRUE, all = FALSE)
  expect_match(out, "ROIs: 6; ROI ID from annotation name, table column \"ROI\"", fixed = TRUE, all = FALSE)
  expect_match(out, "Features: 6 number, 1 category", fixed = TRUE, all = FALSE)
  expect_match(out, "20\u00d7 smaller than full size; 4.5 \u00b5m per image pixel", fixed = TRUE, all = FALSE)
  expect_false(any(grepl("Still needed", out)))

  d <- build_dataset(p$image, p$rois, table = p$table)
  out <- capture.output(print(d))
  expect_match(out, "Still needed: the image scale", fixed = TRUE, all = FALSE)
})

# ---- number or category -------------------------------------------------------------

test_that("set_column_types() switches numbers to categories and back", {
  p <- fixture_parts()
  d <- build_dataset(p$image, p$rois, p$project, p$table)
  d2 <- set_column_types(d, c(Gls = "category"))
  expect_identical(d2$column_types[["Gls"]], "category")
  expect_identical(d2$features$Gls, c("12.5", "8.1", "15", NA, "10.3", NA))
  expect_identical(nrow(d2$messages), nrow(d$messages))

  d3 <- set_column_types(d2, list(Gls = "number"))
  expect_identical(d3$features$Gls, d$features$Gls)
  expect_identical(d3$column_types, d$column_types)
})

test_that("set_column_types() keeps text columns as categories, with a warning", {
  p <- fixture_parts()
  d <- set_column_types(build_dataset(p$image, p$rois, p$project, p$table), c(Grade = "number"))
  expect_identical(d$column_types[["Grade"]], "category")
  expect_identical(utils::tail(d$messages, 1), new_messages("warning", paste(
    "The column \"Grade\" has values that are not numbers (e.g. low, high),",
    "so it stays a category."
  )), ignore_attr = TRUE)
})

test_that("set_column_types() reports columns that are not there, and stops on bad types", {
  p <- fixture_parts()
  d <- build_dataset(p$image, p$rois, p$project, p$table)
  d2 <- set_column_types(d, c(Gls = "category", Missing = "number"))
  expect_identical(d2$column_types[["Gls"]], "category")
  expect_identical(
    utils::tail(d2$messages$text, 1),
    "1 column is not in the data, so its type was not changed (Missing)."
  )
  expect_error(set_column_types(d, c(Gls = "text")), class = "roiprot_problem")
  expect_error(set_column_types(d, "number"), class = "roiprot_problem")
})
