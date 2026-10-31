# =============================================================================
# Makes the small MADE-UP test files in tests/testthat/fixtures/.
# Nothing here comes from real data; only the file layouts copy QuPath's.
#
# Run from the package folder:  source("dev/make_fixtures.R")
# Packages: jsonlite, png
# =============================================================================

out_dir <- "tests/testthat/fixtures"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# ---- the made-up scale -------------------------------------------------------
# Full-resolution image: 4,000 x 4,000 px at 0.225 um per pixel.
# The PNG is a 20x downscale: 200 x 200 px.
FULL_W <- 4000
FULL_H <- 4000
PIXEL_UM <- 0.225
DOWNSCALE <- 20

# ---- ROI shapes (full-resolution pixels, y counted from the top) -------------
# Each ROI is a list of rings: the first ring is the outline, any further
# rings are holes. Rings are closed (last point = first point).
ring <- function(...) {
  m <- matrix(c(...), ncol = 2, byrow = TRUE)
  rbind(m, m[1, ])
}

rois <- list(
  roi_1 = list(ring(400, 400, 400, 1000, 1000, 1000, 1000, 400)),
  roi_2 = list(ring(1400, 1000, 1700, 400, 2000, 1000)),
  # roi_3 has a hole in the middle
  roi_3 = list(
    ring(2400, 400, 2400, 1400, 3400, 1400, 3400, 400),
    ring(2700, 700, 3100, 700, 3100, 1100, 2700, 1100)
  ),
  # roi_4 has decimal coordinates, like real QuPath exports
  roi_4 = list(ring(
    612.5, 1800.25, 420.75, 2350.5, 900.5, 2800.75, 1380.25, 2350.5, 1190.5, 1800.25
  )),
  roi_5 = list(ring(1800, 1900, 1800, 2700, 3400, 2700, 3400, 1900)),
  # roi_6 has no row in features.csv
  roi_6 = list(ring(800, 3100, 800, 3600, 3200, 3600, 3200, 3100))
)

ring_area <- function(m) {
  n <- nrow(m) - 1
  abs(sum(m[1:n, 1] * m[2:(n + 1), 2] - m[2:(n + 1), 1] * m[1:n, 2])) / 2
}
roi_area_um2 <- function(rings) {
  px <- ring_area(rings[[1]]) - sum(vapply(rings[-1], ring_area, numeric(1)))
  px * PIXEL_UM^2
}

class_colors <- list(
  roi_1 = c(242, 160, 36), roi_2 = c(52, 152, 219), roi_3 = c(46, 204, 113),
  roi_4 = c(155, 89, 182), roi_5 = c(231, 76, 60), roi_6 = c(149, 165, 166)
)
cells_inside <- c(roi_1 = 112, roi_2 = 48, roi_3 = 203, roi_4 = 77, roi_5 = 340, roi_6 = 15)
ids <- c(
  "0f6b1c2e-1111-4a8e-9c01-000000000001", "0f6b1c2e-1111-4a8e-9c01-000000000002",
  "0f6b1c2e-1111-4a8e-9c01-000000000003", "0f6b1c2e-1111-4a8e-9c01-000000000004",
  "0f6b1c2e-1111-4a8e-9c01-000000000005", "0f6b1c2e-1111-4a8e-9c01-000000000006"
)

features <- lapply(seq_along(rois), function(i) {
  nm <- names(rois)[i]
  list(
    type = "Feature",
    id = ids[i],
    geometry = list(
      type = "Polygon",
      coordinates = lapply(rois[[nm]], function(m) unname(split(m, row(m))))
    ),
    properties = list(
      objectType = "annotation",
      name = nm,
      # in QuPath the ROI ID can be the name or the class; here both are set
      classification = list(name = nm, color = class_colors[[nm]]),
      measurements = list(
        "Area µm^2" = round(roi_area_um2(rois[[nm]]), 2),
        "Cells inside" = unname(cells_inside[nm])
      )
    )
  )
})

jsonlite::write_json(
  list(type = "FeatureCollection", features = features),
  file.path(out_dir, "rois.geojson"),
  auto_unbox = TRUE, pretty = TRUE, digits = NA
)

# ---- feature table -----------------------------------------------------------
# ROIs as rows. roi_6 is missing; roi_7 has no shape. Gls and Gls.1 look like
# a repeated column name. Some values are missing (empty or NA).
writeLines(c(
  "ROI,Gls,Gls.1,Vim,Actb,Grade",
  "roi_1,12.5,11.9,3.2,101.4,low",
  "roi_2,8.1,,4.7,98.2,high",
  "roi_3,15.0,14.2,NA,110.9,high",
  "roi_4,,9.8,2.1,95.0,",
  "roi_5,10.3,10.1,5.5,NA,low",
  "roi_7,7.7,7.5,1.9,90.3,low"
), file.path(out_dir, "features.csv"))

# ---- image (PNG, 200 x 200 = full size / 20) ---------------------------------
# Dark background with brighter shapes where the ROIs are, so a misaligned
# overlay is easy to spot by eye.
inside <- function(x, y, m) {
  # even-odd rule
  n <- nrow(m) - 1
  hit <- FALSE
  for (k in 1:n) {
    x1 <- m[k, 1]; y1 <- m[k, 2]; x2 <- m[k + 1, 1]; y2 <- m[k + 1, 2]
    if ((y1 > y) != (y2 > y) && x < (x2 - x1) * (y - y1) / (y2 - y1) + x1) hit <- !hit
  }
  hit
}

img_w <- FULL_W / DOWNSCALE
img_h <- FULL_H / DOWNSCALE
img <- array(0.08, dim = c(img_h, img_w, 3))
for (nm in names(rois)) {
  col <- class_colors[[nm]] / 255
  for (r in seq_len(img_h)) {
    for (cc in seq_len(img_w)) {
      # centre of this PNG pixel, in full-resolution pixels
      x <- (cc - 0.5) * DOWNSCALE
      y <- (r - 0.5) * DOWNSCALE
      rings <- rois[[nm]]
      in_roi <- inside(x, y, rings[[1]]) &&
        !any(vapply(rings[-1], function(h) inside(x, y, h), logical(1)))
      if (in_roi) img[r, cc, ] <- 0.35 + 0.5 * col
    }
  }
}
png::writePNG(img, file.path(out_dir, "image.png"))

# ---- QuPath project file (same layout as QuPath 0.7.0) -----------------------
levels <- lapply(c(1, 2, 4, 8), function(d) {
  list(downsample = d, width = floor(FULL_W / d), height = floor(FULL_H / d))
})
empty_object <- structure(list(), names = character(0))

qpproj <- list(
  version = "0.7.0",
  createTimestamp = 1767225600000,
  modifyTimestamp = 1767225600000,
  uri = "file:/made/up/path/project.qpproj",
  lastID = 1,
  images = list(list(
    serverBuilder = list(
      builderType = "uri",
      providerClassName = "qupath.lib.images.servers.bioformats.BioFormatsServerBuilder",
      uri = "file:/made/up/path/made_up_slide.czi",
      args = c("--series", "0"),
      metadata = list(
        name = "made_up_slide.czi - TR1",
        width = FULL_W,
        height = FULL_H,
        sizeZ = 1,
        sizeT = 1,
        channelType = "DEFAULT",
        isRGB = FALSE,
        pixelType = "UINT16",
        levels = levels,
        channels = list(
          list(name = "DAPI", color = -16735745),
          list(name = "Marker A (AF568)", color = -16711936),
          list(name = "Marker B (AF647)", color = -65516)
        ),
        maxValue = 16383,
        pixelCalibration = list(
          pixelWidth = list(value = PIXEL_UM, unit = "µm"),
          pixelHeight = list(value = PIXEL_UM, unit = "µm"),
          zSpacing = list(value = 1.0, unit = "z-slice"),
          timeUnit = "SECONDS",
          timepoints = list()
        ),
        magnification = 20.0,
        preferredTileWidth = 1024,
        preferredTileHeight = 1024
      )
    ),
    entryID = 1,
    randomizedName = "0f6b1c2e-2222-4a8e-9c01-000000000001",
    imageName = "made_up_slide.czi - TR1",
    metadata = empty_object,
    tags = list()
  ))
)

jsonlite::write_json(
  qpproj, file.path(out_dir, "project.qpproj"),
  auto_unbox = TRUE, pretty = TRUE, digits = NA
)

message("Made-up fixtures written to ", out_dir)
