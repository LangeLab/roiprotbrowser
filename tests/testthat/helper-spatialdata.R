# Made-up SpatialData test files: see fixtures/README.md.

sd_fixture <- function(name = "spatialdata") {
  test_path("fixtures", paste0(name, ".zarr.zip"))
}

# A copy of a SpatialData test file, changed by `change(folder)` (the
# unzipped .zarr folder), zipped again. `top = TRUE` zips the folder's
# contents, without the folder itself.
sd_changed_zip <- function(change, name = "spatialdata", top = FALSE, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  zip::unzip(sd_fixture(name), exdir = dir)
  folder <- file.path(dir, paste0(name, ".zarr"))
  change(folder)
  out <- file.path(withr::local_tempdir(.local_envir = env), "changed.zip")
  if (top) {
    zip::zip(out, files = list.files(folder, all.files = TRUE, no.. = TRUE), root = folder)
  } else {
    zip::zip(out, files = basename(folder), root = dir)
  }
  out
}

# The red, green and blue values of a nativeRaster, as three matrices
sd_channels <- function(image) {
  v <- as.integer(image)
  lapply(c(red = 0L, green = 8L, blue = 16L), function(shift) {
    matrix(bitwAnd(bitwShiftR(v, shift), 255L), nrow = nrow(image), ncol = ncol(image), byrow = TRUE)
  })
}
