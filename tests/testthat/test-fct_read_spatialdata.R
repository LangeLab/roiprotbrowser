test_that("read_spatialdata() reads image, ROIs and table from the main test file", {
  res <- read_spatialdata(sd_fixture())

  # image: the sharpest level (800 px) fits the limit
  expect_s3_class(res$image$image, "nativeRaster")
  expect_identical(c(res$image$width, res$image$height), c(800, 800))
  expect_identical(res$image$format, "spatialdata")
  expect_identical(res$spatialdata$level, "s0")
  expect_identical(res$spatialdata$image_names, "image")

  # ROIs: full-resolution pixels (400 to 3,600) in pixels of the 800 px level
  expect_s3_class(res$rois$rois, "sf")
  expect_identical(res$rois$rois$name, paste0("roi_", 1:6))
  expect_true(all(is.na(res$rois$rois$class)))
  expect_equal(as.numeric(sf::st_bbox(res$rois$rois)), c(80, 80, 680, 720))
  # roi_3 keeps its hole, roi_4 its decimals
  expect_length(sf::st_geometry(res$rois$rois)[[3]], 2)
  expect_equal(sf::st_coordinates(res$rois$rois[4, ])[1, 1:2], c(X = 612.5 / 5, Y = 1800.25 / 5))
  expect_identical(nrow(res$rois$measurements), 6L)
  expect_identical(nrow(res$rois$not_drawn), 0L)

  # table: as features.csv, with the ROI ID in the instance key's column
  csv <- read_feature_table(test_path("fixtures", "features.csv"))$table
  expect_identical(res$table$id_column, "roi_id")
  expect_identical(res$table$format, "spatialdata")
  expect_identical(res$table$table$roi_id, csv$ROI)
  for (f in c("Gls", "Gls.1", "Vim", "Actb")) expect_equal(res$table$table[[f]], csv[[f]])
  expect_identical(res$table$table$Grade, csv$Grade)
  expect_identical(unname(res$table$column_types[c("Gls", "Grade")]), c("number", "category"))

  # scale: no length unit, so no pixel size
  expect_identical(res$scale[c("full_width", "full_height", "factor_x", "factor_y")], list(
    full_width = 800, full_height = 800, factor_x = 1, factor_y = 1
  ))
  expect_true(is.na(res$scale$pixel_width_um))
  expect_identical(res$scale$coordinate_system, "global")
})

test_that("read_spatialdata() gives the image's pixels the right way round", {
  res <- read_spatialdata(sd_fixture())
  png <- sd_channels(read_image(test_path("fixtures", "image.png"))$image)
  got <- sd_channels(res$image$image)
  # the 800 px level is image.png enlarged 4x with the nearest pixel
  every4 <- seq(1, 800, by = 4)
  for (ch in names(png)) expect_identical(got[[ch]][every4, every4], png[[ch]])
})

test_that("read_spatialdata() takes a smaller level when the sharpest is over the limit", {
  lim <- upload_limits()
  lim$image_pixels <- 50000
  res <- read_spatialdata(sd_fixture(), limits = lim)
  expect_identical(res$spatialdata$level, "s2")
  expect_identical(c(res$image$width, res$image$height), c(200, 200))
  expect_identical(c(res$scale$factor_x, res$scale$factor_y), c(4, 4))
  expect_identical(res$scale$full_width, 800)
  # the ROIs stay in pixels of the sharpest level, as QuPath's are
  expect_equal(as.numeric(sf::st_bbox(res$rois$rois)), c(80, 80, 680, 720))
})

test_that("read_spatialdata() stops when even the smallest level is over the limit", {
  lim <- upload_limits()
  lim$image_pixels <- 1000
  msg <- tryCatch(read_spatialdata(sd_fixture(), limits = lim), roiprot_problem = conditionMessage)
  expect_match(msg, "smallest level of this image is 200 \u00d7 200 pixels", fixed = TRUE)
})

test_that("read_spatialdata() reads zarr format 2, a grey image, row numbers as IDs and a sparse table", {
  res <- read_spatialdata(sd_fixture("spatialdata_v2"))
  expect_identical(c(res$image$width, res$image$height), c(200, 200))
  png <- sd_channels(read_image(test_path("fixtures", "image.png"))$image)
  grey <- round((png$red + png$green + png$blue) / 3)
  got <- sd_channels(res$image$image)
  for (ch in names(got)) expect_equal(got[[ch]], grey)

  # the shapes' IDs are Python's row numbers from 0; the table's are the same
  expect_identical(res$rois$rois$name, as.character(0:5))
  expect_identical(res$table$table$roi_id, c(as.character(0:4), "99"))
  expect_equal(as.numeric(sf::st_bbox(res$rois$rois)), c(20, 20, 170, 180))

  # the sparse table has the same values (missing values stay missing)
  csv <- read_feature_table(test_path("fixtures", "features.csv"))$table
  for (f in c("Gls", "Gls.1", "Vim", "Actb")) expect_equal(res$table$table[[f]], csv[[f]])
})

test_that("read_spatialdata() reads the pixel size, a shifted image, channels, circles and obs numbers", {
  res <- read_spatialdata(sd_fixture("spatialdata_variants"))
  texts <- c(res$image$messages$text, res$rois$messages$text)
  # the matrix's columns (the ones log2 changes), not the obs number Cells
  expect_identical(res$table$matrix_columns, c("Gls", "Gls.1", "Vim", "Actb"))

  # two images: the first is shown, with a note
  expect_identical(res$spatialdata$image_names, c("fluo", "overview"))
  expect_identical(res$spatialdata$image_name, "fluo")
  expect_true(any(grepl("2 images (fluo, overview)", texts, fixed = TRUE)))

  # 4 channels: the first in grey; 16-bit values stretched
  expect_identical(res$spatialdata$channels, c("DAPI", "CD3", "PHOX2B", "GD2"))
  expect_true(any(grepl("4 channels; the first (DAPI) is shown in grey", texts, fixed = TRUE)))
  expect_true(any(grepl("shown from black to white", texts, fixed = TRUE)))
  png <- sd_channels(read_image(test_path("fixtures", "image.png"))$image)
  red <- png$red[, 101:200] * 257
  stretched <- round((red - min(red)) / (max(red) - min(red)) * 255)
  expect_equal(sd_channels(res$image$image)$red, stretched)

  # micrometers: 20 full-resolution px of 0.225 um per image pixel
  expect_identical(res$scale$unit, "micrometer")
  expect_equal(c(res$scale$pixel_width_um, res$scale$pixel_height_um), c(4.5, 4.5))
  expect_identical(c(res$image$width, res$image$height), c(100, 200))

  # circles at the ROIs' centers, moved by the image's shift (2,000 px):
  # roi_3's center (2,900, 900) is at (45, 45), radius 150 / 20 = 7.5
  expect_identical(res$rois$rois$name, paste0("roi_", 1:5))
  expect_true(any(grepl("5 ROIs are drawn as circles", texts, fixed = TRUE)))
  box <- as.numeric(sf::st_bbox(res$rois$rois[3, ]))
  expect_equal(box, c(45 - 7.5, 45 - 7.5, 45 + 7.5, 45 + 7.5), tolerance = 0.01)

  # a whole-number obs column is a number feature
  expect_identical(res$table$table$Cells, c(112L, 40L, 87L, 23L, 150L, 9L))
  expect_identical(res$table$column_types[["Cells"]], "number")
})

test_that("read_spatialdata() reads another image when it is chosen", {
  res <- read_spatialdata(sd_fixture("spatialdata_variants"), image_name = "overview")
  expect_identical(res$spatialdata$image_name, "overview")
  expect_identical(c(res$image$width, res$image$height), c(100, 100))
  expect_equal(res$scale$pixel_width_um, 9)
  # 3 channels: no note on channels
  expect_false(any(grepl("channels", res$image$messages$text)))
  # roi_3's center (2,900, 900) / 40
  box <- as.numeric(sf::st_bbox(res$rois$rois[3, ]))
  expect_equal(box, c(72.5 - 3.75, 22.5 - 3.75, 72.5 + 3.75, 22.5 + 3.75), tolerance = 0.01)

  res <- read_spatialdata(sd_fixture("spatialdata_variants"), image_name = "nope")
  expect_identical(res$spatialdata$image_name, "fluo")
  expect_true(any(grepl("no image \"nope\"", res$image$messages$text, fixed = TRUE)))
})

test_that("read_spatialdata() finds the .zarr folder also when its contents are zipped", {
  zip_path <- sd_changed_zip(function(folder) NULL, top = TRUE)
  res <- read_spatialdata(zip_path)
  expect_identical(res$rois$rois$name, paste0("roi_", 1:6))
})

test_that("read_spatialdata() stops calmly for files it cannot use", {
  problem <- function(path) tryCatch(read_spatialdata(path), roiprot_problem = conditionMessage)

  expect_match(problem(test_path("fixtures", "image.png")), "could not be opened as a .zip")

  csv_zip <- file.path(withr::local_tempdir(), "table.zip")
  zip::zip(csv_zip, "features.csv", root = test_path("fixtures"))
  expect_match(problem(csv_zip), "has no SpatialData folder")

  no_table <- sd_changed_zip(function(folder) unlink(file.path(folder, "tables"), recursive = TRUE))
  expect_match(problem(no_table), "has no table. The app needs all three", fixed = TRUE)

  # the table annotates "rois", which is not there any more
  renamed <- sd_changed_zip(function(folder) {
    file.rename(file.path(folder, "shapes", "rois"), file.path(folder, "shapes", "other"))
  })
  expect_match(problem(renamed), "None of this file's tables (table) is linked to its ROI shapes (other)", fixed = TRUE)

  edit_shape_transform <- function(edit, env = parent.frame()) {
    sd_changed_zip(env = env, function(folder) {
      file <- file.path(folder, "shapes", "rois", "zarr.json")
      meta <- jsonlite::read_json(file, simplifyVector = FALSE)
      meta$attributes$coordinateTransformations[[1]] <- edit(meta$attributes$coordinateTransformations[[1]])
      jsonlite::write_json(meta, file, auto_unbox = TRUE)
    })
  }
  elsewhere <- edit_shape_transform(function(t) {
    t$output$name <- "other"
    t
  })
  expect_match(problem(elsewhere), "not placed in the same coordinate system")

  rotated <- edit_shape_transform(function(t) {
    t$type <- "affine"
    t$affine <- list(list(0, -1, 0), list(1, 0, 0), list(0, 0, 1))
    t
  })
  expect_match(problem(rotated), "rotated")
})

test_that("read_spatialdata() reads an affine transform without rotation", {
  scaled <- sd_changed_zip(function(folder) {
    file <- file.path(folder, "shapes", "rois", "zarr.json")
    meta <- jsonlite::read_json(file, simplifyVector = FALSE)
    t <- meta$attributes$coordinateTransformations[[1]]
    t$type <- "affine"
    t$affine <- list(list(2, 0, 10), list(0, 2, 20), list(0, 0, 1))
    meta$attributes$coordinateTransformations[[1]] <- t
    jsonlite::write_json(meta, file, auto_unbox = TRUE)
  })
  res <- read_spatialdata(scaled)
  # x' = 2x + 10, then into the image's pixels (/ 5)
  expect_equal(as.numeric(sf::st_bbox(res$rois$rois))[1:2], c((2 * 400 + 10) / 5, (2 * 400 + 20) / 5))
})

test_that("read_spatialdata() unzips only names that stay inside its folder", {
  expect_identical(
    sd_safe_names(c("a.zarr/zarr.json", "../evil", "a/../../evil", "/etc/passwd", "C:/x", "a\\b", "a..b/c")),
    c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE)
  )
})

test_that("read_spatialdata() checks the upload size first", {
  lim <- upload_limits()
  lim$spatialdata_mb <- 0.01
  msg <- tryCatch(read_spatialdata(sd_fixture(), limits = lim), roiprot_problem = conditionMessage)
  expect_match(msg, "This SpatialData file is 1 MB; the limit is 0.01 MB", fixed = TRUE)
})
