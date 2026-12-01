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
      "image", "rois", "features", "column_types", "measurements", "feature_keys", "feature_labels", "table",
      "id", "scale", "matching",
      "not_linked", "spatialdata", "metadata", "needs", "messages"
    )
  )
  expect_null(d$metadata)
  expect_identical(d$measurements, c("Area \u00b5m^2 (QuPath)", "Cells inside (QuPath)"))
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
  expect_null(d$spatialdata)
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

  # the column on its own answers it too: the app does not ask again
  d <- build_dataset(p$image, p$rois, p$project, p$table, id_column = "Sample")
  expect_identical(d$needs, character())
  expect_identical(d$id$source, "class")
  expect_identical(d$id$status, "set by hand")
})

test_that("build_dataset() without a project file needs a typed factor", {
  p <- fixture_parts()
  d <- build_dataset(p$image, p$rois, table = p$table)
  expect_identical(d$needs, "scale")
  expect_identical(d$scale$status, "type factor")
  # not aligned yet: still in full-resolution pixels
  expect_equal(as.numeric(sf::st_bbox(d$rois)), as.numeric(sf::st_bbox(p$rois$rois)))
  expect_true(any(grepl("Please type the downsample factor", d$messages$text)))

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
    "cropped, or the downsample factor may be wrong."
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
  expect_match(out, "ROIs: 6; ROI ID from annotation name, feature data column \"ROI\"", fixed = TRUE, all = FALSE)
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

# ---- Spectronaut report ----------------------------------------------------------

spectronaut_dataset <- function(...) {
  parts <- fixture_parts()
  parts$table <- read_feature_table(test_path("fixtures", "spectronaut_report.tsv"))
  build_dataset(parts$image, parts$rois, parts$project, parts$table, ...)
}

test_that("build_dataset() links each sample of a Spectronaut report to its ROI", {
  d <- spectronaut_dataset()
  expect_identical(d$id$column, "Spectronaut sample")
  expect_identical(d$id$source, "name")
  expect_identical(d$rois$id, paste0("roi_", 1:6))
  expect_identical(d$features$Vim, c(1024, 512, 256, 128, 64, NA))
  expect_identical(d$matching$rois_without_row, "roi_6")
  # reported by the sample's name: roi_10 is no ROI, roi_2_roi_3 has two
  expect_identical(d$matching$rows_without_roi, c(
    "20260101_XX_madeup_IF_roi_10_Slot1-6_1_1006", "20260101_XX_madeup_IF_roi_2_roi_3_Slot1-7_1_1007"
  ))
  expect_true(any(grepl("1 sample name has the names of more than one ROI", d$messages$text, fixed = TRUE)))
  expect_identical(d$table$format, "spectronaut")
  expect_identical(d$table$feature_names, "genes")
})

test_that("build_dataset() names the proteins from the chosen column, with the same keys", {
  genes <- spectronaut_dataset()
  groups <- spectronaut_dataset(feature_names = "groups")
  proteins <- c("P00001", "P00002", "P00003", "P00004", "P00005")
  expect_identical(names(groups$features)[1:5], proteins)
  expect_identical(groups$features$P00004, genes$features$Vim)
  expect_identical(unname(groups$feature_keys[1:5]), unname(genes$feature_keys[1:5]))
  expect_identical(genes$feature_keys[["Vim"]], "protein:P00004")
  # QuPath measurements keep their names as keys
  expect_identical(genes$feature_keys[["Cells inside (QuPath)"]], "Cells inside (QuPath)")
  expect_identical(
    renamed_features(genes$feature_keys, groups$feature_keys),
    c("Gls (P00001;P00001-2)" = "P00001", "Gls (P00002)" = "P00002", Vim = "P00004", Actb = "P00005")
  )
  # no dataset now (e.g. the switch turned to files not uploaded yet): nothing renamed
  expect_length(renamed_features(genes$feature_keys, NULL), 0)
  expect_length(renamed_features(NULL, NULL), 0)
})

test_that("build_dataset() labels each protein with its gene and protein group", {
  d <- spectronaut_dataset()
  expect_identical(d$feature_labels[["Vim"]], "Vim \u00b7 P00004")
  expect_identical(d$feature_labels[["Gls (P00002)"]], "Gls \u00b7 P00002")
  expect_identical(d$feature_labels[["P00003"]], "P00003")
  expect_identical(spectronaut_dataset(feature_names = "names")$feature_labels[["VIME_MOUSE"]], "VIME_MOUSE \u00b7 Vim \u00b7 P00004")
  choices <- feature_choices(d)
  expect_identical(choices[["Vim \u00b7 P00004"]], "Vim")
  expect_identical(choices[["Cells inside (QuPath)"]], "Cells inside (QuPath)")
})

test_that("build_dataset() shows log2 values of a Spectronaut report when asked", {
  d <- spectronaut_dataset(log2 = TRUE)
  expect_identical(d$features$Vim, c(10, 9, 8, 7, 6, NA))
  # 0 has no log2 value
  expect_identical(d$features$Actb[1:3], c(NA, 1, 2))
  expect_true(d$table$log2)
  expect_true(any(grepl("1 value is 0 or less", d$messages$text, fixed = TRUE)))
})

test_that("feature_names and log2 do not change a wide table", {
  d <- do.call(build_dataset, c(fixture_parts(), list(feature_names = "groups", log2 = TRUE)))
  expect_identical(d$features$Vim[1], 3.2)
  expect_identical(d$table$format, "wide")
  expect_identical(d$feature_keys[["Vim"]], "Vim")
})

test_that("build_dataset() says the ROI IDs of a Spectronaut report are in the sample names", {
  d <- spectronaut_dataset()
  expect_true(any(d$messages$text ==
    "ROI ID taken from annotation name (the class is the same): 5 of 6 ROIs found in the sample names of the Spectronaut report."))
  expect_output(print(d), "ROI ID from annotation name, found in the sample names", fixed = TRUE)
  parts <- fixture_parts()
  parts$rois$rois$name <- paste0("other_", seq_len(nrow(parts$rois$rois)))
  parts$table <- read_feature_table(test_path("fixtures", "spectronaut_report.tsv"))
  d <- build_dataset(parts$image, parts$rois, parts$project, parts$table, id_source = "name")
  expect_true(any(grepl("None of the ROIs' annotation names are part of the sample names", d$messages$text, fixed = TRUE)))
})

# ---- Spectronaut report with several quantities (#33) --------------------------

precursor_dataset <- function(...) {
  parts <- fixture_parts()
  parts$table <- read_feature_table(test_path("fixtures", "spectronaut_precursor_report.tsv"))
  build_dataset(parts$image, parts$rois, parts$project, parts$table, ...)
}

test_that("build_dataset() shows the chosen quantity, with its features and its note", {
  proteins <- precursor_dataset()
  expect_identical(proteins$table$quantity, "PG.Quantity")
  expect_identical(proteins$features$Vim, c(1024, 512, 256, 128, 64, NA))
  expect_length(proteins$table$quantity_choices, 2)

  d <- precursor_dataset(quantity = "EG.TotalQuantity (Settings)")
  expect_identical(d$table$quantity, "EG.TotalQuantity (Settings)")
  expect_identical(d$features[["Vim \u00b7 LLEGEESR/3+"]], c(100, 50, 25, 12.5, 6.25, NA))
  expect_identical(d$feature_keys[["Vim \u00b7 LLEGEESR/3+"]], "precursor:P00004|_LLEGEESR_|3")
  expect_identical(d$feature_labels[["Vim \u00b7 LLEGEESR/3+"]], "Vim \u00b7 LLEGEESR/3+ \u00b7 P00004")
  expect_true(any(startsWith(d$messages$text, "Spectronaut precursor report: 6 precursors (EG.TotalQuantity (Settings))")))
  expect_false(any(grepl("4 proteins", d$messages$text, fixed = TRUE)))
  expect_output(print(d), "Table: Spectronaut report; EG.TotalQuantity (Settings); named from PG.Genes", fixed = TRUE)
  # protein groups first: the label adds the gene
  groups <- precursor_dataset(quantity = "EG.TotalQuantity (Settings)", feature_names = "groups")
  expect_identical(groups$feature_labels[["P00004 \u00b7 LLEGEESR/3+"]], "P00004 \u00b7 LLEGEESR/3+ \u00b7 Vim")
  expect_identical(groups$feature_keys[["P00004 \u00b7 LLEGEESR/3+"]], d$feature_keys[["Vim \u00b7 LLEGEESR/3+"]])
  # log2 works on precursors too
  logged <- precursor_dataset(quantity = "EG.TotalQuantity (Settings)", log2 = TRUE)
  expect_identical(logged$features[["Vim \u00b7 LLEGEESR/2+"]][1:5], c(10, 9, 8, 7, 6))
})

test_that("a quantity the report does not have gives the first one", {
  d <- precursor_dataset(quantity = "PG.IBAQ")
  expect_identical(d$table$quantity, "PG.Quantity")
  expect_identical(spectronaut_dataset(quantity = "EG.TotalQuantity (Settings)")$table$quantity, "PG.Quantity")
})

# ---- Spectronaut PTM site report (#40) ------------------------------------------

ptm_dataset <- function(file = "spectronaut_ptm_report.tsv", ...) {
  parts <- fixture_parts()
  parts$table <- read_feature_table(test_path("fixtures", file))
  build_dataset(parts$image, parts$rois, parts$project, parts$table, ...)
}

test_that("build_dataset() gives one feature per site of a PTM report, keyed and labeled", {
  d <- ptm_dataset()
  expect_identical(d$table$quantity, "PTM.Quantity")
  expect_identical(d$id$status, "found")
  expect_identical(d$features[["Vim S72 M2"]], c(10, NA, 5, NA, NA, NA))
  expect_identical(d$feature_keys[["Vim S72 M2"]], "site:P00004_S72_M2_2")
  expect_identical(d$feature_labels[["Vim S72 M2"]], "Vim S72 M2 · P00004")
  expect_output(print(d), "Table: Spectronaut report; PTM.Quantity; named from PG.Genes", fixed = TRUE)
  # named by protein instead: the same keys, and the label adds the gene
  groups <- ptm_dataset(feature_names = "groups")
  expect_identical(groups$feature_labels[["P00004-2 S72"]], "P00004-2 S72 · Vim")
  expect_identical(groups$feature_keys[["P00004-2 S72"]], d$feature_keys[["Vim S72 (P00004-2)"]])
  # the proteins of the same report
  proteins <- ptm_dataset(quantity = "PG.Quantity")
  expect_identical(proteins$features$Vim, c(1000, 800, 600, NA, NA, NA))
  # the pivot layout has no genes: named by the site's protein
  pivot <- ptm_dataset("spectronaut_ptm_pivot_report.tsv")
  expect_identical(pivot$table$feature_names, "groups")
  expect_identical(pivot$features[["P00005 M44"]], c(8, 16, 32, NA, NA, NA))
  expect_output(print(pivot), "named from PTM.ProteinId", fixed = TRUE)
})

# ---- SpatialData ---------------------------------------------------------------

test_that("build_dataset() makes the same dataset from a SpatialData file as from the QuPath files", {
  f <- fixture_paths()
  qupath <- build_dataset(f$image, f$rois, f$project, f$table)
  # the v2 test file: a 200 px image, as image.png, and the same values
  d <- build_dataset(spatialdata = sd_fixture("spatialdata_v2"))
  expect_s3_class(d, "roiprot_dataset")
  expect_identical(c(d$image$width, d$image$height), c(200, 200))
  # same shapes in the same place (the IDs are Python's row numbers here)
  expect_equal(sf::st_geometry(d$rois), sf::st_geometry(qupath$rois), ignore_attr = TRUE)
  expect_identical(d$rois$id, as.character(0:5))
  for (f in c("Gls", "Gls.1", "Vim", "Actb", "Grade")) expect_identical(d$features[[f]], qupath$features[[f]])
  expect_identical(d$matching$rois_without_row, "5")
  expect_identical(d$matching$rows_without_roi, "99")
  expect_identical(d$needs, character())
})

test_that("build_dataset() takes the ROI ID from the SpatialData file, never as a choice", {
  d <- build_dataset(spatialdata = sd_fixture(), id_source = "class", id_column = "Grade")
  expect_identical(d$id[c("source", "column", "status")], list(source = "name", column = "roi_id", status = "found"))
  expect_identical(d$rois$id, paste0("roi_", 1:6))
  expect_true(any(d$messages$text == "ROI ID from the SpatialData file: 5 of 6 ROIs have a row in the table (column \"roi_id\")."))
  expect_identical(d$table$format, "spatialdata")
  expect_identical(d$spatialdata$image_name, "image")
  expect_output(print(d), "ROI ID from the SpatialData file, table column \"roi_id\"", fixed = TRUE)
  expect_output(print(d), "SpatialData: image \"image\", level s0", fixed = TRUE)
})

test_that("build_dataset() takes a SpatialData file's scale, and a typed pixel size over it", {
  d <- build_dataset(spatialdata = sd_fixture())
  expect_identical(d$scale[c("status", "source", "factor_x", "full_width")], list(
    status = "ok", source = "spatialdata", factor_x = 1, full_width = 800
  ))
  expect_true(is.na(d$scale$pixel_width_um))
  expect_true(any(grepl("does not give the pixel size (its unit is \"unit\")", d$messages$text, fixed = TRUE)))
  # ROIs: full-resolution 400 to 3,600 px, / 5, y flipped in the 800 px image
  expect_equal(as.numeric(sf::st_bbox(d$rois)), c(80, 800 - 720, 680, 800 - 80))

  # a smaller level: 4 times smaller, so a typed pixel size of 1.125 um
  # (the sharpest level's) is 4.5 um per image pixel
  lim <- upload_limits()
  lim$image_pixels <- 50000
  small <- build_dataset(spatialdata = sd_fixture(), pixel_size_um = 1.125, limits = lim)
  expect_identical(c(small$image$width, small$scale$factor_x), c(200, 4))
  expect_equal(small$scale$pixel_width_um, 4.5)
  expect_true(any(grepl("4\u00d7 smaller than the full-size image; pixel size typed by hand, so one image pixel is 4.5 \u00b5m", small$messages$text, fixed = TRUE)))
  expect_equal(as.numeric(sf::st_bbox(small$rois)), c(20, 20, 170, 180))

  # micrometers in the file
  v <- build_dataset(spatialdata = sd_fixture("spatialdata_variants"))
  expect_equal(v$scale$pixel_width_um, 4.5)
  expect_true(any(grepl("so one image pixel is 4.5 \u00b5m", v$messages$text, fixed = TRUE)))
  # the image covers only the right half: three ROIs reach outside it
  expect_true(any(grepl("3 ROIs lie partly outside the image (roi_1, roi_2, roi_4). The image may be cropped, or the file's transforms may be wrong.", v$messages$text, fixed = TRUE)))
})

test_that("build_dataset() reads the SpatialData image chosen by name", {
  d <- build_dataset(spatialdata = sd_fixture("spatialdata_variants"), image_name = "overview")
  expect_identical(d$spatialdata$image_name, "overview")
  expect_identical(d$scale$image_name, "overview")
  expect_identical(c(d$image$width, d$image$height), c(100, 100))
  expect_equal(d$scale$pixel_width_um, 9)
  expect_false(any(grepl("outside the image", d$messages$text)))
})

test_that("build_dataset() takes a read SpatialData file, and stops on one that could not be read", {
  sd <- read_spatialdata(sd_fixture())
  d <- build_dataset(spatialdata = sd)
  expect_identical(d$rois$id, paste0("roi_", 1:6))
  expect_error(build_dataset(spatialdata = list(a = 1)), "the SpatialData file", class = "roiprot_problem")
  failed <- list(messages = new_messages("problem", "This file could not be opened as a .zip."))
  expect_error(build_dataset(spatialdata = failed), "could not be opened", class = "roiprot_problem")
  expect_error(build_dataset(), "the image", class = "roiprot_problem")
})

test_that("build_dataset() shows log2 values of a SpatialData file's matrix, after a pseudo count", {
  f <- sd_fixture("spatialdata_variants")
  plain <- build_dataset(spatialdata = f)
  d <- build_dataset(spatialdata = f, log2 = TRUE)
  # the matrix's values: log2(value + 1); the obs number Cells as it is
  for (name in c("Gls", "Gls.1", "Vim", "Actb")) expect_equal(d$features[[name]], log2(plain$features[[name]] + 1))
  expect_identical(d$features$Cells, plain$features$Cells)
  expect_identical(d$table[c("log2", "pseudo_count")], list(log2 = TRUE, pseudo_count = 1))
  expect_identical(plain$table[c("log2", "pseudo_count")], list(log2 = FALSE, pseudo_count = NA_real_))
  expect_output(print(d), "Table: log2 values of the matrix, pseudo count 1", fixed = TRUE)
  expect_false(any(grepl("log2", capture.output(print(plain)))))
  # another pseudo count, 0 too
  expect_equal(build_dataset(spatialdata = f, log2 = TRUE, pseudo_count = 0.5)$features$Vim, log2(plain$features$Vim + 0.5))
  expect_equal(build_dataset(spatialdata = f, log2 = TRUE, pseudo_count = 0)$features$Vim, log2(plain$features$Vim))
  # not a number of 0 or more: a calm problem
  expect_error(build_dataset(spatialdata = f, log2 = TRUE, pseudo_count = -1), "pseudo count", class = "roiprot_problem")
  expect_error(build_dataset(spatialdata = f, log2 = TRUE, pseudo_count = NA_real_), "pseudo count", class = "roiprot_problem")
})

test_that("a value still 0 or less after the pseudo count has no log2: missing, with a note", {
  table <- list(
    table = data.frame(id = c("a", "b", "c"), x = c(0, -2, 3), area = c(0, 1, 2)),
    messages = new_messages(), matrix_columns = "x"
  )
  none <- spatialdata_log2(table, TRUE, 0)
  expect_identical(none$table$x, c(NA, NA, log2(3)))
  expect_identical(none$table$area, c(0, 1, 2))
  expect_identical(none$messages$text, "2 values are 0 or less, so they have no log2 value and are shown as missing.")
  one <- spatialdata_log2(table, TRUE, 1)
  expect_equal(one$table$x, c(0, NA, 2))
  expect_identical(
    one$messages$text,
    "1 value is -1 or less, so with the pseudo count of 1 it has no log2 value and is shown as missing."
  )
  # unticked: the values as they are, whatever the pseudo count
  expect_identical(spatialdata_log2(table, FALSE, 5)$table, table$table)
})
