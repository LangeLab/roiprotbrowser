test_that("read_rois() reads QuPath annotations with name, class and shape", {
  res <- read_rois(test_path("fixtures", "rois.geojson"))
  rois <- res$rois
  expect_s3_class(rois, "sf")
  expect_identical(rois$name, paste0("roi_", 1:6))
  expect_identical(rois$class, paste0("roi_", 1:6))
  expect_true(all(sf::st_geometry_type(rois) == "POLYGON"))
  expect_true(is.na(sf::st_crs(rois)))
})

test_that("read_rois() keeps coordinates as in the file (full-resolution pixels)", {
  rois <- read_rois(test_path("fixtures", "rois.geojson"))$rois
  expect_equal(
    as.numeric(sf::st_bbox(rois[1, ])), c(400, 400, 1000, 1000)
  )
  # roi_4 has decimal coordinates
  expect_equal(
    as.numeric(sf::st_bbox(rois[4, ])), c(420.75, 1800.25, 1380.25, 2800.75)
  )
})

test_that("read_rois() keeps holes and ROIs with several parts", {
  rois <- read_rois(test_path("fixtures", "rois.geojson"))$rois
  roi_3 <- sf::st_geometry(rois)[[3]]
  expect_length(roi_3, 2) # outline + hole
  expect_equal(as.numeric(sf::st_area(rois[3, ])), 1000 * 1000 - 400 * 400)

  extra <- read_rois(test_path("fixtures", "rois_extra.geojson"))$rois
  roi_8 <- sf::st_geometry(extra)[[1]]
  expect_s3_class(roi_8, "MULTIPOLYGON")
  expect_length(roi_8, 2) # two parts
  expect_length(roi_8[[2]], 2) # the second part has a hole
  expect_equal(as.numeric(sf::st_area(extra[1, ])), 400^2 + 600^2 - 200^2)
})

test_that("read_rois() turns QuPath measurements into features named '... (QuPath)'", {
  res <- read_rois(test_path("fixtures", "rois.geojson"))
  m <- res$measurements
  expect_s3_class(m, "data.frame")
  expect_identical(names(m), c("Area \u00b5m^2 (QuPath)", "Cells inside (QuPath)"))
  expect_identical(nrow(m), 6L)
  expect_identical(m[["Cells inside (QuPath)"]], c(112, 48, 203, 77, 340, 15))
  expect_equal(m[["Area \u00b5m^2 (QuPath)"]][1], 600 * 600 * 0.225^2)

  expect_identical(res$messages$level, "note")
  expect_match(res$messages$text, "2 QuPath measurements")
  expect_match(res$messages$text, "Area \u00b5m^2, Cells inside", fixed = TRUE)
})

test_that("read_rois() fills in missing measurements and keeps annotations without an ID", {
  res <- read_rois(test_path("fixtures", "rois_extra.geojson"))
  expect_identical(res$rois$name, c("roi_8", NA))
  expect_identical(res$rois$class, c("roi_8", NA))
  expect_identical(res$measurements[["Area \u00b5m^2 (QuPath)"]], c(24300, NA))
})

test_that("read_rois() lists lines and points apart, and leaves out detections", {
  res <- read_rois(test_path("fixtures", "rois_extra.geojson"))
  expect_identical(
    res$not_drawn,
    data.frame(name = c("line_1", NA), class = c(NA, "point_1"), type = c("line", "point"))
  )
  expect_false("cell" %in% res$rois$class)

  texts <- res$messages$text
  expect_true(any(grepl("1 detection", texts)))
  expect_true(any(grepl("2 annotations are lines or points (line_1, point_1)", texts, fixed = TRUE)))
  expect_true(all(res$messages$level == "note"))
})

test_that("read_rois() also reads a plain list of features (no FeatureCollection)", {
  json <- jsonlite::read_json(test_path("fixtures", "rois.geojson"))
  path <- withr::local_tempfile(fileext = ".geojson")
  jsonlite::write_json(json$features, path, auto_unbox = TRUE, digits = NA)
  res <- read_rois(path)
  expect_identical(res$rois$name, paste0("roi_", 1:6))
})

test_that("read_rois() stops calmly on large, wrong or empty files", {
  lim <- upload_limits()
  lim$geojson_mb <- 0.0001
  expect_error(
    read_rois(test_path("fixtures", "rois.geojson"), limits = lim),
    "This ROI file is 1 MB; the limit is 0.0001 MB", class = "roiprot_problem"
  )
  expect_error(
    read_rois(test_path("fixtures", "features.csv")),
    "could not be read as GeoJSON", class = "roiprot_problem"
  )
  expect_error(
    read_rois(test_path("fixtures", "project.qpproj")),
    "has no ROIs", class = "roiprot_problem"
  )

  json <- jsonlite::read_json(test_path("fixtures", "rois_extra.geojson"))
  json$features <- json$features[3:4] # only the line and the point
  path <- withr::local_tempfile(fileext = ".geojson")
  jsonlite::write_json(json, path, auto_unbox = TRUE, digits = NA)
  expect_error(read_rois(path), "only lines or points", class = "roiprot_problem")

  json$features <- jsonlite::read_json(test_path("fixtures", "rois_extra.geojson"))$features[5]
  jsonlite::write_json(json, path, auto_unbox = TRUE, digits = NA)
  expect_error(read_rois(path), "only detections", class = "roiprot_problem")
})

test_that("read_rois() warns about shapes it cannot read and keeps the rest", {
  json <- jsonlite::read_json(test_path("fixtures", "rois.geojson"))
  # a ring that is not closed (the last point is not the first)
  json$features[[2]]$geometry <- list(
    type = "Polygon", coordinates = list(list(c(0, 0), c(10, 0), c(10, 10)))
  )
  path <- withr::local_tempfile(fileext = ".geojson")
  jsonlite::write_json(json, path, auto_unbox = TRUE, digits = NA)
  res <- read_rois(path)
  expect_identical(res$rois$name, paste0("roi_", c(1, 3:6)))
  expect_identical(res$not_drawn$type, "unreadable")
  expect_identical(res$messages$level[1], "warning")
  expect_match(res$messages$text[1], "1 ROI shape could not be read (roi_2)", fixed = TRUE)
})
