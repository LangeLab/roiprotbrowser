test_that("without the image and the ROI file there is no dataset yet, only a note", {
  p <- fixture_parts()
  for (parts in list(list(), p["image"], p[c("rois", "table")])) {
    built <- app_dataset(parts)
    expect_null(built$dataset)
    expect_identical(built$messages, new_messages("note", text_upload_needed()))
  }
})

test_that("the dataset is built from the uploaded parts, with its messages", {
  built <- app_dataset(fixture_parts())
  expect_s3_class(built$dataset, "roiprot_dataset")
  expect_identical(built$messages, built$dataset$messages)
  expect_identical(built$dataset$needs, character())
})

test_that("the project file and the table are optional", {
  p <- fixture_parts()
  built <- app_dataset(p[c("image", "rois")])
  expect_s3_class(built$dataset, "roiprot_dataset")
  expect_true("scale" %in% built$dataset$needs)
  expect_identical(built$dataset$id$status, "no table")
})

test_that("choices made in the app are used", {
  p <- fixture_parts()
  built <- app_dataset(p, list(id_source = "class", id_column = "ROI"))
  expect_identical(built$dataset$id[c("source", "column", "status")], list(source = "class", column = "ROI", status = "set by hand"))

  built <- app_dataset(p[c("image", "rois", "table")], list(downscale = 20, pixel_size_um = 0.225))
  expect_identical(built$dataset$scale$status, "ok")
  expect_identical(built$dataset$scale$source, "typed")
  expect_equal(built$dataset$scale$pixel_width_um, 4.5)

  p2 <- p
  p2$project <- read_qupath_project(test_path("fixtures", "project_two_images.qpproj"))
  built <- app_dataset(p2, list(image_name = p2$project$images$name[1]))
  expect_identical(built$dataset$scale$status, "ok")
})

test_that("a typed value that cannot be used is a problem message, and the figure goes on without it", {
  p <- fixture_parts()
  built <- app_dataset(p[c("image", "rois", "table")], list(id_source = "class", downscale = -2))
  expect_s3_class(built$dataset, "roiprot_dataset")
  expect_true("scale" %in% built$dataset$needs)
  # the ROI ID choice is kept: only the typed values are left out
  expect_identical(built$dataset$id$source, "class")
  problem <- built$messages[built$messages$level == "problem", ]
  expect_identical(nrow(problem), 1L)
  expect_match(problem$text, "The figure is shown without this choice for now.", fixed = TRUE)
})

test_that("a choice that cannot be used at all is left out too", {
  p <- fixture_parts()
  built <- app_dataset(p, list(id_column = "Nope"))
  expect_identical(built$dataset$id$status, "found")
  expect_match(built$messages$text[built$messages$level == "problem"], "no column \"Nope\"", fixed = TRUE)
})

test_that("features switched between number and category are used; unknown ones are left out quietly", {
  p <- fixture_parts()
  built <- app_dataset(p, list(column_types = list(Vim = "category", Nope = "number")))
  expect_identical(built$dataset$column_types[["Vim"]], "category")
  expect_type(built$dataset$features$Vim, "character")
  expect_false(any(grepl("Nope", built$messages$text)))

  # a category with text values stays a category, with a warning
  built <- app_dataset(p, list(column_types = list(Grade = "number")))
  expect_identical(built$dataset$column_types[["Grade"]], "category")
  expect_true(any(built$messages$level == "warning" & grepl("Grade", built$messages$text)))
})

test_that("rename_features() gives renamed features their new names", {
  renamed <- c(Vim = "P00004", Actb = "P00005")
  expect_identical(rename_features(c("Vim", "Other", NA), renamed), c("P00004", "Other", NA))
  expect_identical(
    rename_features(list(Vim = 1, Other = 2), renamed, names_of = TRUE),
    list(P00004 = 1, Other = 2)
  )
  expect_identical(rename_features(list(), renamed, names_of = TRUE), list())
  expect_identical(rename_features("Vim", character()), "Vim")
})

test_that("app_dataset() passes the Spectronaut choices on", {
  parts <- fixture_parts()
  parts$table <- read_feature_table(test_path("fixtures", "spectronaut_report.tsv"))
  d <- app_dataset(parts, list(feature_names = "groups", log2 = TRUE))$dataset
  expect_identical(d$features$P00004[1], 10)
})

test_that("app_dataset() passes the quantity on", {
  parts <- fixture_parts()
  parts$table <- read_feature_table(test_path("fixtures", "spectronaut_precursor_report.tsv"))
  d <- app_dataset(parts, list(quantity = "EG.TotalQuantity (Settings)"))$dataset
  expect_identical(d$table$quantity, "EG.TotalQuantity (Settings)")
  expect_true("Vim \u00b7 LLEGEESR/2+" %in% names(d$features))
})

test_that("a feature metadata table is linked, with its ID column chosen by hand or by the app (#21)", {
  p <- fixture_parts()
  p$table <- read_feature_table(test_path("fixtures", "spectronaut_report.tsv"))
  p$metadata <- read_feature_metadata(test_path("fixtures", "feature_metadata.csv"))
  built <- app_dataset(p)
  expect_identical(built$dataset$metadata$id_column, "Protein group")
  expect_true(any(grepl("Feature metadata: the column \"Protein group\" matched 4 of 5", built$messages$text, fixed = TRUE)))

  built <- app_dataset(p, list(metadata_column = "Gene"))
  expect_identical(built$dataset$metadata[c("id_column", "status")], list(id_column = "Gene", status = "set by hand"))

  # a column the table does not have: the app chooses, with a problem
  built <- app_dataset(p, list(metadata_column = "Nope"))
  expect_identical(built$dataset$metadata$id_column, "Protein group")
  expect_match(built$messages$text[built$messages$level == "problem"], "no column \"Nope\"", fixed = TRUE)

  # with a SpatialData file too, by the feature names
  sd <- read_spatialdata(sd_fixture())
  sd$path <- sd_fixture()
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("Feature,p-value", "Vim,0.03", "Actb,0.5"), path)
  built <- app_dataset(list(spatialdata = sd, metadata = read_feature_metadata(path), source = "spatialdata"))
  expect_identical(built$dataset$metadata$by, "name")
  expect_identical(built$dataset$metadata$values["Vim", "p-value"], 0.03)
})

test_that("log2 and the pseudo count are used for a SpatialData file; a bad pseudo count is left out", {
  sd <- read_spatialdata(sd_fixture("spatialdata_variants"))
  built <- app_dataset(list(spatialdata = sd), list(log2 = TRUE, pseudo_count = 0.5))
  expect_identical(built$dataset$table[c("log2", "pseudo_count")], list(log2 = TRUE, pseudo_count = 0.5))
  # a negative one: log2 stays, with the usual pseudo count, and a problem
  built <- app_dataset(list(spatialdata = sd), list(log2 = TRUE, pseudo_count = -1))
  expect_identical(built$dataset$table[c("log2", "pseudo_count")], list(log2 = TRUE, pseudo_count = 1))
  expect_true(any(built$messages$level == "problem" & grepl("pseudo count needs to be a number of 0 or more", built$messages$text)))
})
