# =============================================================================
# Makes the small MADE-UP test files in tests/testthat/fixtures/.
# Nothing here comes from real data; only the file layouts copy QuPath's.
#
# Run from the package folder:  source("dev/make_fixtures.R")
# Packages: jsonlite, png, magick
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

# ---- extra ROI cases (rois_extra.geojson) ------------------------------------
# Cases the main file does not have: an ROI in two parts (one part with a
# hole), an annotation with no name and no class (like a tissue outline), a
# line and a point annotation, and a detection (e.g. a cell), which is not an
# annotation. roi_8 has only one of the two measurements.
annotation <- function(geometry, name = NULL, class = NULL, measurements = NULL,
                       object_type = "annotation") {
  properties <- list(objectType = object_type)
  properties$name <- name
  if (!is.null(class)) properties$classification <- list(name = class, color = c(200, 0, 0))
  properties$measurements <- measurements
  list(type = "Feature", geometry = geometry, properties = properties)
}
rings_json <- function(rings) lapply(rings, function(m) unname(split(m, row(m))))

extra <- list(
  annotation(
    list(type = "MultiPolygon", coordinates = list(
      rings_json(list(ring(200, 200, 200, 600, 600, 600, 600, 200))),
      rings_json(list(
        ring(1000, 200, 1000, 800, 1600, 800, 1600, 200),
        ring(1200, 400, 1400, 400, 1400, 600, 1200, 600)
      ))
    )),
    name = "roi_8", class = "roi_8", measurements = list("Area µm^2" = 24300)
  ),
  annotation(
    list(type = "Polygon", coordinates = rings_json(list(ring(50, 50, 50, 3950, 3950, 3950, 3950, 50))))
  ),
  annotation(
    list(type = "LineString", coordinates = list(c(100, 100), c(900, 1500))),
    name = "line_1"
  ),
  annotation(list(type = "Point", coordinates = c(2000, 2000)), class = "point_1"),
  annotation(
    list(type = "Polygon", coordinates = rings_json(list(ring(300, 300, 300, 320, 320, 320)))),
    class = "cell", object_type = "detection"
  )
)

jsonlite::write_json(
  list(type = "FeatureCollection", features = extra),
  file.path(out_dir, "rois_extra.geojson"),
  auto_unbox = TRUE, pretty = TRUE, digits = NA
)

# ---- feature table -----------------------------------------------------------
# ROIs as rows. roi_6 is missing; roi_7 has no shape. Gls and Gls.1 look like
# a repeated column name. Some values are missing (empty or NA).
table_rows <- list(
  c("ROI", "Gls", "Gls.1", "Vim", "Actb", "Grade"),
  c("roi_1", "12.5", "11.9", "3.2", "101.4", "low"),
  c("roi_2", "8.1", "", "4.7", "98.2", "high"),
  c("roi_3", "15.0", "14.2", "NA", "110.9", "high"),
  c("roi_4", "", "9.8", "2.1", "95.0", ""),
  c("roi_5", "10.3", "10.1", "5.5", "NA", "low"),
  c("roi_7", "7.7", "7.5", "1.9", "90.3", "low")
)
writeLines(vapply(table_rows, paste, "", collapse = ","), file.path(out_dir, "features.csv"))

# The same table with a semicolon and decimal commas (as Excel saves it in
# many European languages), and with tabs.
decimal_comma <- function(r) sub("^([0-9]+)\\.([0-9]+)$", "\\1,\\2", r)
writeLines(
  vapply(table_rows, function(r) paste(decimal_comma(r), collapse = ";"), ""),
  file.path(out_dir, "features_semicolon.csv")
)
writeLines(vapply(table_rows, paste, "", collapse = "\t"), file.path(out_dir, "features.tsv"))

# Two columns with exactly the same name, and one column with no name.
writeLines(c(
  "ROI,Gls,Gls,",
  "roi_1,12.5,11.9,1",
  "roi_2,8.1,7.7,2"
), file.path(out_dir, "features_same_names.csv"))

# ---- Spectronaut protein report (made-up values) -------------------------------
# The layout of Spectronaut's default protein report: one row per protein,
# four PG. columns, then one PG.Quantity column per sample, named
# "[n] <run name>.d.PG.Quantity". The ROI name is a piece of the run name.
# roi_1 to roi_5 have a sample; roi_6 has none. "roi_10" matches no ROI (it
# is not roi_1); "roi_2_roi_3" has two ROI names. Missing values are NaN.
# Two proteins share the gene Gls; one has no gene; Vim has two genes; Actb
# has a 0 (no log2 value). Windows line endings, as Spectronaut writes them.
sn_samples <- c("roi_1", "roi_2", "roi_3", "roi_4", "roi_5", "roi_10", "roi_2_roi_3")
sn_columns <- sprintf(
  "[%d] 20260101_XX_madeup_IF_%s_Slot1-%d_1_%d.d.PG.Quantity",
  seq_along(sn_samples), sn_samples, seq_along(sn_samples), 1000 + seq_along(sn_samples)
)
sn_proteins <- list(
  c("P00001;P00001-2", "Gls", "Glutaminase;Isoform 2 of Glutaminase", "GLS_MOUSE"),
  c("P00002", "Gls", "Glutaminase, other form", "GLS2_MOUSE"),
  c("P00003", "", "Uncharacterized protein", "P00003_MOUSE"),
  c("P00004", "Vim;Vim2", "Vimentin", "VIME_MOUSE"),
  c("P00005", "Actb", "Actin, cytoplasmic 1", "ACTB_MOUSE")
)
sn_values <- list(
  c("100", "200", "400", "NaN", "50", "10", "20"),
  c("10.5", "NaN", "20.25", "40", "80", "1", "2"),
  c("NaN", "NaN", "NaN", "8", "NaN", "3", "4"),
  c("1024", "512", "256", "128", "64", "32", "16"),
  c("0", "2", "4", "8", "16", "32", "64")
)
sn_lines <- c(
  paste(c("PG.ProteinGroups", "PG.Genes", "PG.ProteinDescriptions", "PG.ProteinNames", sn_columns), collapse = "\t"),
  vapply(seq_along(sn_proteins), function(i) paste(c(sn_proteins[[i]], sn_values[[i]]), collapse = "\t"), "")
)
writeBin(charToRaw(paste0(paste(sn_lines, collapse = "\r\n"), "\r\n")), file.path(out_dir, "spectronaut_report.tsv"))

# ---- Spectronaut precursor report, long layout (made-up values) ----------------
# The layout of a Spectronaut report at precursor level, as exported in the
# lab: one row per precursor and run, the run in R.FileName (no "[n]" and no
# ".d"), the protein's columns, PG.Quantity (the protein's value, repeated on
# each of its precursors' rows) and EG.TotalQuantity (Settings) (the
# precursor's). 5 runs, roi_1 to roi_5; roi_6 has none.
# Gls (P00001) has LMEGEESR twice at charge 2: once plain, once with an
# oxidized M, so their names are shared and get the modified sequence.
# Gls (P00002) shares the gene with P00001. Vim has LLEGEESR at charges 2 and
# 3. Actb's precursor is NaN in roi_3 and has no row in roi_4.
pr_runs <- sprintf("20260101_XX_madeup_IF_roi_%d_Slot2-%d_1_%d", 1:5, 1:5, 2000 + 1:5)
pr_precursors <- data.frame(
  group = c("P00001;P00001-2", "P00001;P00001-2", "P00002", "P00004", "P00004", "P00005"),
  gene = c("Gls", "Gls", "Gls", "Vim;Vim2", "Vim;Vim2", "Actb"),
  name = c("GLS_MOUSE", "GLS_MOUSE", "GLS2_MOUSE", "VIME_MOUSE", "VIME_MOUSE", "ACTB_MOUSE"),
  description = c(
    "Glutaminase;Isoform 2 of Glutaminase", "Glutaminase;Isoform 2 of Glutaminase", "Glutaminase, other form",
    "Vimentin", "Vimentin", "Actin, cytoplasmic 1"
  ),
  sequence = c("LMEGEESR", "LMEGEESR", "VSDAAGK", "LLEGEESR", "LLEGEESR", "AGFAGDDAPR"),
  modified = c("_LMEGEESR_", "_LM[Oxidation (M)]EGEESR_", "_VSDAAGK_", "_LLEGEESR_", "_LLEGEESR_", "_AGFAGDDAPR_"),
  charge = c(2, 2, 2, 2, 3, 2)
)
# one value per precursor (rows) and run (columns); NA: no row in that run
pr_values <- rbind(
  c(50, 60, 70, 80, 90),
  c(5, 6, 7, 8, 9),
  c(30, 30, 30, 30, 30),
  c(1024, 512, 256, 128, 64),
  c(100, 50, 25, 12.5, 6.25),
  c(16, 32, NaN, NA, 128)
)
# the protein's value: its highest precursor in that run
pr_protein <- function(run) {
  v <- pr_values[, run]
  sapply(pr_precursors$group, function(g) {
    x <- v[pr_precursors$group == g & !is.na(v) & !is.nan(v)]
    if (length(x) == 0) NaN else max(x)
  })
}
pr_header <- c(
  "R.Condition", "R.FileName", "PG.Genes", "PG.ProteinAccessions", "PG.ProteinDescriptions", "PG.ProteinGroups",
  "PG.ProteinNames", "PG.Qvalue", "PG.Quantity", "PEP.StrippedSequence", "EG.ModifiedSequence", "EG.Qvalue",
  "EG.IsImputed", "EG.TotalQuantity (Settings)", "FG.Charge"
)
pr_lines <- paste(pr_header, collapse = "\t")
for (run in seq_along(pr_runs)) {
  protein <- pr_protein(run)
  for (i in seq_len(nrow(pr_precursors))) {
    if (is.na(pr_values[i, run]) && !is.nan(pr_values[i, run])) next
    p <- pr_precursors[i, ]
    pr_lines <- c(pr_lines, paste(c(
      "tumor", pr_runs[run], p$gene, p$group, p$description, p$group, p$name, "0.001",
      format(protein[[i]]), p$sequence, p$modified, "0.0005", "False", format(pr_values[i, run]), p$charge
    ), collapse = "\t"))
  }
}
writeBin(
  charToRaw(paste0(paste(pr_lines, collapse = "\r\n"), "\r\n")),
  file.path(out_dir, "spectronaut_precursor_report.tsv")
)

# ---- feature metadata table (CSV) --------------------------------------------
# Results of a made-up analysis, one row per protein of the Spectronaut
# reports (#21). P00003 has no row; P99999 matches no protein. Two rows
# share the gene Gls, so the protein group matches more rows than the gene.
# Vim's gene is the first of "Vim;Vim2". Actb's fold change is missing.
metadata_rows <- list(
  c("Protein group", "Gene", "log2 fold change", "p-value", "Pathway"),
  c("P00001;P00001-2", "Gls", "1.5", "0.001", "Glutamine metabolism"),
  c("P00002", "Gls", "-0.3", "0.4", "Glutamine metabolism"),
  c("P00004", "Vim", "2.1", "0.03", "Cytoskeleton"),
  c("P00005", "Actb", "", "0.06", "Cytoskeleton"),
  c("P99999", "Notaprot", "1.0", "0.01", "")
)
writeLines(vapply(metadata_rows, paste, "", collapse = ","), file.path(out_dir, "feature_metadata.csv"))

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

# The same picture as JPEG (lossy, so pixels differ a little) and as TIFF
# (lossless, so pixels are the same as in the PNG).
picture <- magick::image_read(file.path(out_dir, "image.png"))
magick::image_write(picture, file.path(out_dir, "image.jpg"), format = "jpeg", quality = 90)
magick::image_write(
  picture, file.path(out_dir, "image.tif"), format = "tiff", compression = "LZW"
)

# ---- QuPath project file (same layout as QuPath 0.7.0) -----------------------
empty_object <- structure(list(), names = character(0))

# One image entry of a project file. Each entry also stores the image's
# folder path (`uri`); the app must never keep it.
project_image <- function(name, width, height, pixel_um, pixel_unit, entry_id) {
  levels <- lapply(c(1, 2, 4, 8), function(d) {
    list(downsample = d, width = floor(width / d), height = floor(height / d))
  })
  list(
    serverBuilder = list(
      builderType = "uri",
      providerClassName = "qupath.lib.images.servers.bioformats.BioFormatsServerBuilder",
      uri = paste0("file:/made/up/path/", sub(" - .*", "", name)),
      args = c("--series", "0"),
      metadata = list(
        name = name,
        width = width,
        height = height,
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
          pixelWidth = list(value = pixel_um, unit = pixel_unit),
          pixelHeight = list(value = pixel_um, unit = pixel_unit),
          zSpacing = list(value = 1.0, unit = "z-slice"),
          timeUnit = "SECONDS",
          timepoints = list()
        ),
        magnification = 20.0,
        preferredTileWidth = 1024,
        preferredTileHeight = 1024
      )
    ),
    entryID = entry_id,
    randomizedName = sprintf("0f6b1c2e-2222-4a8e-9c01-%012d", entry_id),
    imageName = name,
    metadata = empty_object,
    tags = list()
  )
}

project_file <- function(images) {
  list(
    version = "0.7.0",
    createTimestamp = 1767225600000,
    modifyTimestamp = 1767225600000,
    uri = "file:/made/up/path/project.qpproj",
    lastID = length(images),
    images = images
  )
}

jsonlite::write_json(
  project_file(list(
    project_image("made_up_slide.czi - TR1", FULL_W, FULL_H, PIXEL_UM, "µm", 1)
  )),
  file.path(out_dir, "project.qpproj"),
  auto_unbox = TRUE, pretty = TRUE, digits = NA
)

# Two images. The second has no pixel size: QuPath then writes 1 "px".
jsonlite::write_json(
  project_file(list(
    project_image("made_up_slide.czi - TR1", FULL_W, FULL_H, PIXEL_UM, "µm", 1),
    project_image("made_up_slide_2.czi - TR1", 3000, 2000, 1, "px", 2)
  )),
  file.path(out_dir, "project_two_images.qpproj"),
  auto_unbox = TRUE, pretty = TRUE, digits = NA
)

message("Made-up fixtures written to ", out_dir)
