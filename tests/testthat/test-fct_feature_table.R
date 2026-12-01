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
    c("Feature", "Protein group (feature metadata)", "Gene (feature metadata)", "log2 fold change", "p-value", "Pathway", "Gene", "Protein group")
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

test_that("for a wide table the Filter features table has the name and the uploaded columns, the ID column hidden", {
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

test_that("the Filter features table follows a precursor quantity", {
  ft <- feature_table(metadata_fixture_dataset("spectronaut_precursor_report.tsv", quantity = "EG.TotalQuantity (Settings)"))
  expect_identical(ft$table$`p-value`[ft$features == "Vim \u00b7 LLEGEESR/3+"], 0.03)
  expect_identical(ft$table$Gene[ft$features == "Vim \u00b7 LLEGEESR/3+"], "Vim;Vim2")
})

test_that("filter_features() keeps the features for which every condition holds (#21)", {
  m <- metadata_fixture_dataset()$metadata
  pass <- function(...) names(which(filter_features(m, list(...))))
  expect_identical(pass(filter_condition("p-value", "below", 0.05)), c("Gls (P00001;P00001-2)", "Vim"))
  # strict: 0.03 is not below 0.03
  expect_identical(pass(filter_condition("p-value", "below", 0.03)), "Gls (P00001;P00001-2)")
  expect_identical(pass(filter_condition("p-value", "above", 0.05)), c("Gls (P00002)", "Actb"))
  # both directions: 1.5, -0.3 and 2.1 are further from 0 than 0.2; Actb has no value
  expect_identical(
    pass(filter_condition("log2 fold change", "further", 0.2)),
    c("Gls (P00001;P00001-2)", "Gls (P00002)", "Vim")
  )
  expect_identical(pass(filter_condition("log2 fold change", "further", -1)), c("Gls (P00001;P00001-2)", "Vim"))
  expect_identical(pass(filter_condition("Pathway", "is", "Cytoskeleton")), c("Vim", "Actb"))
  expect_identical(pass(filter_condition("Pathway", "is", c("Cytoskeleton", "Glutamine metabolism"))), c("Gls (P00001;P00001-2)", "Gls (P00002)", "Vim", "Actb"))
  # all must hold
  expect_identical(pass(filter_condition("p-value", "below", 0.05), filter_condition("Pathway", "is", "Cytoskeleton")), "Vim")
  # P00003 (no row) and the QuPath measurements never pass a condition; all pass without one
  expect_false(any(filter_features(m, list(filter_condition("p-value", "above", -1)))[c("P00003", "Area \u00b5m^2 (QuPath)")]))
  expect_true(all(filter_features(m, list())))
})

test_that("conditions that cannot be used are left out", {
  m <- metadata_fixture_dataset()$metadata
  ok <- filter_condition("p-value", "below", 0.05)
  bad <- list(
    filter_condition("Nope", "below", 1), filter_condition("Pathway", "below", 1),
    filter_condition("p-value", "is", "a"), filter_condition("p-value", "below", NA_real_),
    filter_condition("Pathway", "is", character()), filter_condition("p-value", "between", 1)
  )
  expect_identical(usable_conditions(m, c(list(ok), bad)), list(ok))
  expect_identical(usable_conditions(NULL, list(ok)), list())
  expect_true(all(filter_features(m, bad)))
})

test_that("a condition in words", {
  expect_identical(condition_text(filter_condition("p-value", "below", 0.05)), "p-value below 0.05")
  expect_identical(condition_text(filter_condition("p-value", "below", 1e-5)), "p-value below 0.00001")
  expect_identical(condition_text(filter_condition("logFC", "further", 1)), "logFC further from 0 than 1")
  expect_identical(condition_text(filter_condition("logFC", "above", -0.5)), "logFC above -0.5")
  expect_identical(condition_text(filter_condition("Pathway", "is", "Immune")), "Pathway is Immune")
  expect_identical(condition_text(filter_condition("Pathway", "is", c("A", "B"))), "Pathway is A or B")
  expect_identical(condition_text(filter_condition("Pathway", "is", c("A", "B", "C", "D", "E"))), "Pathway is A, B, C or 2 more")
})

test_that("feature_table_filter() keeps the rows that pass", {
  d <- metadata_fixture_dataset()
  ft <- feature_table(d)
  expect_identical(feature_table_filter(ft, NULL), ft)
  expect_null(feature_table_filter(NULL, c(a = TRUE)))
  kept <- feature_table_filter(ft, filter_features(d$metadata, list(filter_condition("p-value", "below", 0.05))))
  expect_identical(kept$features, c("Gls (P00001;P00001-2)", "Vim"))
  expect_identical(kept$table$Feature, kept$features)
  expect_identical(rownames(kept$table), c("1", "2"))
  expect_identical(kept$shown, ft$shown)
})

test_that("the line after adding to the batch list warns for many figures", {
  expect_identical(text_added_to_batch(1), "The filtered feature is in the batch export, under Export (\"Download as zip\" makes one figure each).")
  expect_match(text_added_to_batch(264), "^The 264 filtered features are in the batch export")
  expect_match(text_added_to_batch(264), "the zip can take several minutes.", fixed = TRUE)
  expect_false(grepl("minutes", text_added_to_batch(50)))
})

test_that("write_feature_table() writes the rows given, in order, with all columns", {
  ft <- feature_table(metadata_fixture_dataset())
  path <- withr::local_tempfile(fileext = ".csv")
  write_feature_table(ft, c(4L, 1L), path)
  # a byte order mark first, for spreadsheet programs
  expect_identical(readBin(path, "raw", 3), as.raw(c(0xef, 0xbb, 0xbf)))
  back <- utils::read.csv(path, check.names = FALSE, fileEncoding = "UTF-8-BOM", na.strings = "")
  expect_identical(names(back), names(ft$table))
  expect_identical(back$Feature, c("Vim", "Gls (P00001;P00001-2)"))
  expect_identical(back$`p-value`, c(0.03, 0.001))
  expect_identical(back$Gene, c("Vim;Vim2", "Gls"))

  write_feature_table(ft, NULL, path)
  back <- utils::read.csv(path, check.names = FALSE, fileEncoding = "UTF-8-BOM", na.strings = "")
  expect_identical(back$Feature, ft$features)
  # a missing value is an empty cell
  expect_true(is.na(back$`log2 fold change`[back$Feature == "Actb"]))
  expect_identical(feature_table_file_name(as.Date("2026-11-23")), "roiprot-features-2026-11-23.csv")
})
