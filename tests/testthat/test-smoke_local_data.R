# Local smoke check on the real files in local-data/.
#
# The real data is unpublished. This file only runs on the author's computer
# (it is skipped when local-data/ is missing, e.g. during devtools::check()).
# It finds files by type, never by name, makes no snapshots, and prints only
# pass/fail, counts and timings: never file names, ROI or feature names,
# values, or the readers' message texts (they can quote names).

local_data <- test_path("..", "..", "local-data")

real_files <- function(pattern) {
  files <- list.files(local_data, pattern = pattern, ignore.case = TRUE, full.names = TRUE)
  empty <- file.size(files) == 0
  if (any(empty)) message(sprintf("smoke: %d empty file(s) of this type skipped", sum(empty)))
  files[!empty]
}

smoke_read <- function(reader, path) {
  seconds <- system.time(res <- read_safely(reader(path)))[["elapsed"]]
  levels <- table(factor(res$messages$level, levels = message_levels))
  list(
    res = res,
    seconds = seconds,
    counts = sprintf("%d notes, %d warnings, %d problems", levels[["note"]], levels[["warning"]], levels[["problem"]])
  )
}

test_that("smoke: real images are read and match their header size", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  files <- real_files("\\.(png|jpe?g|tiff?)$")
  skip_if(length(files) == 0, "no real images")
  for (i in seq_along(files)) {
    s <- smoke_read(read_image, files[i])
    header <- image_header(files[i])
    expect_false("problem" %in% s$res$messages$level)
    expect_s3_class(s$res$image, "nativeRaster")
    expect_identical(c(s$res$width, s$res$height), as.integer(c(header$width, header$height)))
    message(sprintf(
      "smoke image %d: %.1f million pixels, read in %.2f s; %s",
      i, header$width * header$height / 1e6, s$seconds, s$counts
    ))
    rm(s)
    gc()
  }
})

test_that("smoke: real ROI files are read", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  files <- real_files("\\.geojson$")
  skip_if(length(files) == 0, "no real GeoJSON files")
  for (i in seq_along(files)) {
    s <- smoke_read(read_rois, files[i])
    expect_false("problem" %in% s$res$messages$level)
    expect_s3_class(s$res$rois, "sf")
    expect_gt(nrow(s$res$rois), 0)
    expect_identical(nrow(s$res$measurements), nrow(s$res$rois))
    holes <- sum(vapply(sf::st_geometry(s$res$rois), function(g) {
      if (inherits(g, "POLYGON")) length(g) > 1 else any(lengths(g) > 1)
    }, logical(1)))
    message(sprintf(
      paste(
        "smoke ROI file %d: %d ROIs (%d with a hole, %d in several parts),",
        "%d not drawn, %d QuPath measurements, read in %.2f s; %s"
      ),
      i, nrow(s$res$rois), holes, sum(sf::st_geometry_type(s$res$rois) == "MULTIPOLYGON"),
      nrow(s$res$not_drawn), ncol(s$res$measurements), s$seconds, s$counts
    ))
  }
})

test_that("smoke: real QuPath project files are read, with no folder paths kept", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  files <- real_files("\\.qpproj$")
  skip_if(length(files) == 0, "no real project files")
  for (i in seq_along(files)) {
    s <- smoke_read(read_qupath_project, files[i])
    images <- s$res$images
    expect_false("problem" %in% s$res$messages$level)
    expect_gt(nrow(images), 0)
    expect_false(anyNA(images[c("width", "height", "pixel_width_um")]))
    text <- c(unlist(images), unlist(s$res$messages))
    expect_false(any(grepl("file:|/|\\\\", text)))
    message(sprintf(
      "smoke project file %d: %d images, all with size and pixel size: %s, read in %.2f s; %s",
      i, nrow(images), !anyNA(images[c("width", "height", "pixel_width_um")]), s$seconds, s$counts
    ))
  }
})

test_that("smoke: real feature tables are read", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  files <- real_files("\\.(csv|tsv|txt)$")
  skip_if(length(files) == 0, "no real tables")
  for (i in seq_along(files)) {
    s <- smoke_read(read_feature_table, files[i])
    types <- s$res$column_types
    expect_false("problem" %in% s$res$messages$level)
    expect_gt(nrow(s$res$table), 0)
    expect_gt(sum(types == "number"), 0)
    message(sprintf(
      "smoke table %d: %d rows, %d number and %d category columns, %.1f%% missing, read in %.2f s; %s",
      i, nrow(s$res$table), sum(types == "number"), sum(types == "category"),
      100 * mean(is.na(s$res$table)), s$seconds, s$counts
    ))
  }
})

test_that("smoke: a dataset is built from the real files, and the ROIs line up", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  images <- real_files("\\.(png|jpe?g|tiff?)$")
  rois_files <- real_files("\\.geojson$")
  projects <- real_files("\\.qpproj$")
  tables <- real_files("\\.(csv|tsv|txt)$")
  skip_if(length(images) == 0 || length(rois_files) == 0, "no real image or GeoJSON file")
  rois <- read_rois(rois_files[1])
  project <- if (length(projects) > 0) read_qupath_project(projects[1])
  table <- if (length(tables) > 0) read_feature_table(tables[1])
  for (i in seq_along(images)) {
    image <- read_image(images[i])
    seconds <- system.time(d <- build_dataset(image, rois, project, table))[["elapsed"]]
    # several project images: use the one whose shape fits (names are not printed)
    if (identical(d$scale$status, "choose image")) {
      for (name in project$images$name) {
        try_d <- build_dataset(image, rois, project, table, image_name = name)
        if (try_d$scale$status == "ok") {
          d <- try_d
          break
        }
      }
    }
    expect_false("problem" %in% d$messages$level)
    expect_identical(d$needs, character())
    expect_identical(d$scale$status, "ok")
    expect_true(factors_agree(d$scale$factor_x, d$scale$factor_y, d$image$width, d$image$height))
    outside <- rois_outside(d$rois, d$image$width, d$image$height)
    expect_identical(length(outside), 0L)
    expect_identical(nrow(d$features), nrow(d$rois))
    levels <- table(factor(d$messages$level, levels = message_levels))
    message(sprintf(
      paste(
        "smoke dataset %d: ROI ID %s, scale %s (width and height agree: %s), %d of %d ROIs",
        "with a table row, %d table rows without an ROI, %d ROIs outside the image,",
        "%d features, built in %.2f s; %d notes, %d warnings"
      ),
      i, d$id$status, d$scale$status,
      isTRUE(factors_agree(d$scale$factor_x, d$scale$factor_y, d$image$width, d$image$height)),
      sum(!is.na(d$rois$id)) - length(d$matching$rois_without_row), nrow(d$rois),
      length(d$matching$rows_without_roi), length(outside), ncol(d$features), seconds,
      levels[["note"]], levels[["warning"]]
    ))
    rm(image, d)
    gc()
  }
})
