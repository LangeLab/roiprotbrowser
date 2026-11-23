metadata_fixture_dataset <- function(table = "spectronaut_report.tsv", metadata = test_path("fixtures", "feature_metadata.csv"), ...) {
  f <- function(name) test_path("fixtures", name)
  build_dataset(f("image.png"), f("rois.geojson"), f("project.qpproj"), f(table), metadata = metadata, ...)
}

test_that("feature_table() is NULL without feature metadata", {
  f <- function(name) test_path("fixtures", name)
  expect_null(feature_table(build_dataset(f("image.png"), f("rois.geojson"), f("project.qpproj"), f("features.csv"))))
})

test_that("feature_table() has one row per feature: the name, the uploaded columns, then gene and protein group", {
  ft <- feature_table(metadata_fixture_dataset())
  expect_identical(
    names(ft$table),
    c("Feature", "Protein group (your table)", "Gene (your table)", "log2 fold change", "p-value", "Pathway", "Gene", "Protein group")
  )
  # the QuPath measurements are left out
  expect_identical(ft$features, c("Gls (P00001;P00001-2)", "Gls (P00002)", "P00003", "Vim", "Actb"))
  expect_identical(ft$table$Feature, ft$features)
  expect_identical(ft$table$`p-value`, c(0.001, 0.4, NA, 0.03, 0.06))
  # the report's own gene and protein group, as in the report
  expect_identical(ft$table$Gene, c("Gls", "Gls", NA, "Vim;Vim2", "Actb"))
  expect_identical(ft$table$`Protein group`[1], "P00001;P00001-2")
  expect_identical(ft$types[["p-value"]], "number")
  expect_identical(ft$types[["Pathway"]], "text")
  expect_identical(ft$types[["Gene"]], "text")
  # shown at first: not the ID column, nor the uploaded columns the table has itself
  expect_identical(ft$shown, c("Feature", "log2 fold change", "p-value", "Pathway", "Gene", "Protein group"))
})

test_that("for a wide table the feature table has the name and the uploaded columns, the ID column hidden", {
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("Name,p-value", "Vim,0.2", "Gls,0.01"), path)
  f <- function(name) test_path("fixtures", name)
  ft <- feature_table(build_dataset(f("image.png"), f("rois.geojson"), f("project.qpproj"), f("features.csv"), metadata = path))
  expect_identical(names(ft$table), c("Feature", "Name", "p-value"))
  expect_identical(ft$features, c("Gls", "Gls.1", "Vim", "Actb", "Grade"))
  expect_identical(ft$shown, c("Feature", "p-value"))
})

test_that("feature_table_columns() keeps the table's order, with the feature names always", {
  ft <- feature_table(metadata_fixture_dataset())
  expect_identical(feature_table_columns(ft), ft$shown)
  expect_identical(feature_table_columns(ft, c("Gene", "p-value")), c("Feature", "p-value", "Gene"))
  expect_identical(feature_table_columns(ft, character()), "Feature")
})

test_that("the feature table follows a precursor quantity", {
  ft <- feature_table(metadata_fixture_dataset("spectronaut_precursor_report.tsv", quantity = "EG.TotalQuantity (Settings)"))
  expect_identical(ft$table$`p-value`[ft$features == "Vim \u00b7 LLEGEESR/3+"], 0.03)
  expect_identical(ft$table$Gene[ft$features == "Vim \u00b7 LLEGEESR/3+"], "Vim;Vim2")
})
