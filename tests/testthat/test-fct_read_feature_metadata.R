# The made-up files, with a Spectronaut report as the table
metadata_dataset <- function(table = "spectronaut_report.tsv", metadata = "feature_metadata.csv", ...) {
  f <- function(name) test_path("fixtures", name)
  build_dataset(
    f("image.png"), f("rois.geojson"), f("project.qpproj"), f(table),
    metadata = if (is.character(metadata) && !file.exists(metadata)) f(metadata) else metadata, ...
  )
}

# A metadata table written to a temporary CSV file
metadata_file <- function(lines, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  writeLines(lines, path)
  path
}

test_that("read_feature_metadata() reads number and text columns as they are", {
  res <- read_feature_metadata(test_path("fixtures", "feature_metadata.csv"))
  expect_identical(names(res$table), c("Protein group", "Gene", "log2 fold change", "p-value", "Pathway"))
  expect_identical(
    res$column_types,
    c(`Protein group` = "text", Gene = "text", `log2 fold change` = "number", `p-value` = "number", Pathway = "text")
  )
  expect_identical(res$table$`p-value`, c(0.001, 0.4, 0.03, 0.06, 0.01))
  expect_identical(which(is.na(res$table$`log2 fold change`)), 4L)
  expect_identical(which(is.na(res$table$Pathway)), 5L)
  expect_identical(nrow(res$messages), 0L)
})

test_that("read_feature_metadata() reads tabs and semicolons with decimal commas", {
  csv <- read_feature_metadata(metadata_file(c("Gene,p-value", "Vim,0.03", "Actb,0.5")))
  tsv <- read_feature_metadata(metadata_file(c("Gene\tp-value", "Vim\t0.03", "Actb\t0.5")))
  semicolon <- read_feature_metadata(metadata_file(c("Gene;p-value", "Vim;0,03", "Actb;0,5")))
  expect_identical(tsv, csv)
  expect_identical(semicolon, csv)
})

test_that("read_feature_metadata() tells apart repeated column names, with a note", {
  res <- read_feature_metadata(metadata_file(c("Gene,p,p", "Vim,0.03,0.04")))
  expect_identical(names(res$table), c("Gene", "p", "p.1"))
  expect_identical(res$messages$level, "note")
  expect_match(res$messages$text, "exactly the same name (p)", fixed = TRUE)
})

test_that("read_feature_metadata() stops with a calm problem for a table it cannot use", {
  expect_error(read_feature_metadata(metadata_file("Gene\nVim\nActb")), "at least one more column", class = "roiprot_problem")
  expect_error(read_feature_metadata(metadata_file("Gene,p-value")), "no rows", class = "roiprot_problem")
  expect_error(
    read_feature_metadata(metadata_file(c("Gene,p-value", "Vim,0.03")), limits = utils::modifyList(upload_limits(), list(metadata_mb = 1e-6))),
    "This feature metadata table is", class = "roiprot_problem"
  )
  expect_identical(upload_kinds()$metadata$limit, "metadata_mb")
})

test_that("build_dataset() links a metadata table to a report's proteins by protein group", {
  d <- metadata_dataset()
  m <- d$metadata
  features <- names(d$features)
  expect_identical(rownames(m$values), features)
  expect_identical(m$id_column, "Protein group")
  expect_identical(m$by, "groups")
  expect_identical(m$status, "found")
  # the protein group matches 4 rows; the gene only 3, as two rows share Gls
  expect_identical(m$options$column, c("Protein group", "Gene", "Pathway"))
  expect_identical(m$options$rows_matched, c(4L, 3L, 0L))
  expect_identical(
    m$values[c("Gls (P00001;P00001-2)", "Gls (P00002)", "Vim", "Actb"), "p-value"],
    c(0.001, 0.4, 0.03, 0.06)
  )
  # no row: P00003, and the QuPath measurements, which are not counted
  expect_true(all(is.na(m$values["P00003", ])))
  expect_identical(m$features_without_row, "P00003")
  expect_identical(m$rows_without_feature, "P99999")
  expect_identical(m$column_types[["Pathway"]], "text")

  texts <- d$messages$text
  expect_true(any(texts == paste(
    "Feature metadata: the column \"Protein group\" matched 4 of 5 features,",
    "by protein group (PG.ProteinGroups)."
  )))
  expect_true(any(texts == "1 feature metadata row matches no feature (P99999). It is left out."))
  expect_true(any(texts == "1 of 5 features has no row in the feature metadata table, so its metadata is empty."))
  expect_true(all(d$messages$level[grepl("metadata", texts)] == "note"))
})

test_that("the metadata stays with its protein when the names or the quantity change", {
  by_groups <- metadata_dataset(feature_names = "groups")
  expect_identical(by_groups$metadata$values["P00004", "Gene"], "Vim")
  expect_identical(by_groups$metadata$by, "groups")

  # a precursor gets the row of its protein group
  d <- metadata_dataset("spectronaut_precursor_report.tsv", quantity = "EG.TotalQuantity (Settings)")
  v <- d$metadata$values
  expect_identical(v["Vim · LLEGEESR/2+", "p-value"], 0.03)
  expect_identical(v["Vim · LLEGEESR/3+", "p-value"], 0.03)
  expect_identical(v["Gls · VSDAAGK/2+", "p-value"], 0.4)
  expect_true(any(grepl("Each precursor gets the row of its protein group.", d$messages$text, fixed = TRUE)))
})

test_that("a metadata table keyed by gene matches the first gene, whatever the names", {
  path <- metadata_file(c("Gene,p-value", "vim ,0.03", "Actb,0.5", "Notaprot,0.1"))
  d <- metadata_dataset(metadata = path, feature_names = "groups")
  m <- d$metadata
  expect_identical(m$id_column, "Gene")
  expect_identical(m$by, "genes")
  # "vim " matches Vim;Vim2, its spaces and case ignored, with a note
  expect_identical(m$values["P00004", "p-value"], 0.03)
  expect_identical(m$values["P00005", "p-value"], 0.5)
  expect_identical(m$case_ignored, "P00004")
  expect_true(any(d$messages$text ==
    "1 feature matches the feature metadata table only when upper and lower case are ignored (e.g. vim and Vim)."))
  expect_identical(m$rows_without_feature, "Notaprot")
})

test_that("a gene in the table more than once: the first row is used, with a note", {
  path <- metadata_file(c("Gene,p-value", "Gls,0.01", "Gls,0.9", "Vim,0.03"))
  d <- metadata_dataset(metadata = path)
  m <- d$metadata
  expect_identical(m$values[c("Gls (P00001;P00001-2)", "Gls (P00002)"), "p-value"], c(0.01, 0.01))
  expect_identical(m$duplicate_ids, "Gls")
  # the second Gls row is a repeat, not a row without a feature
  expect_identical(m$rows_without_feature, character())
  expect_true(any(d$messages$text == "1 ID is in the feature metadata table more than once (Gls). The first row is used."))
})

test_that("a metadata table for a wide table is matched by the feature names", {
  path <- metadata_file(c("Feature,Direction,p-value", "gls,up,0.01", "Vim,down,0.2", "Grade,,0.5"))
  f <- function(name) test_path("fixtures", name)
  d <- build_dataset(f("image.png"), f("rois.geojson"), f("project.qpproj"), f("features.csv"), metadata = path)
  m <- d$metadata
  expect_identical(m$id_column, "Feature")
  expect_identical(m$by, "name")
  expect_identical(m$values[c("Gls", "Gls.1", "Vim", "Grade"), "p-value"], c(0.01, NA, 0.2, 0.5))
  expect_identical(m$features_without_row, c("Gls.1", "Actb"))
  expect_true(any(d$messages$text == "Feature metadata: the column \"Feature\" matched 3 of 5 features, by feature name."))
})

test_that("the ID column can be chosen by hand", {
  d <- metadata_dataset(metadata_column = "Gene")
  m <- d$metadata
  expect_identical(m$id_column, "Gene")
  expect_identical(m$by, "genes")
  expect_identical(m$status, "set by hand")
  expect_identical(m$options$column, "Gene")
  expect_true(any(grepl("the column set by hand, \"Gene\" matched", d$messages$text, fixed = TRUE)))
  expect_error(metadata_dataset(metadata_column = "Nope"), "no column \"Nope\"", class = "roiprot_problem")
})

test_that("a metadata table that matches nothing, or has no text column, warns calmly", {
  none <- metadata_dataset(metadata = metadata_file(c("Gene,p-value", "Notaprot,0.1")))
  expect_identical(none$metadata$id_column, "Gene")
  expect_true(all(is.na(none$metadata$values$`p-value`)))
  expect_true(any(none$messages$level == "warning" & grepl("None of the feature metadata table's rows", none$messages$text)))

  numbers <- metadata_dataset(metadata = metadata_file(c("ID,p-value", "1,0.1")))
  expect_identical(numbers$metadata$status, "no column")
  expect_true(is.na(numbers$metadata$id_column))
  expect_identical(nrow(numbers$metadata$values), ncol(numbers$features))
  expect_true(any(numbers$messages$level == "warning" & grepl("no text column", numbers$messages$text)))
})

test_that("build_dataset() takes a metadata table already read, and prints it", {
  read <- read_feature_metadata(test_path("fixtures", "feature_metadata.csv"))
  d <- metadata_dataset(metadata = read)
  expect_identical(d$metadata$values, metadata_dataset()$metadata$values)
  expect_output(
    print(d),
    "Feature metadata: 5 columns; column \"Protein group\" matched 4 of 5 features, by protein group (PG.ProteinGroups)",
    fixed = TRUE
  )
})
