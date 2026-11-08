test_that("read_feature_table() reads a CSV with names kept as they are", {
  res <- read_feature_table(test_path("fixtures", "features.csv"))
  tab <- res$table
  expect_s3_class(tab, "data.frame")
  expect_false(inherits(tab, "data.table"))
  expect_identical(names(tab), c("ROI", "Gls", "Gls.1", "Vim", "Actb", "Grade"))
  expect_identical(tab$ROI, c(paste0("roi_", 1:5), "roi_7"))
  expect_identical(tab$Gls, c(12.5, 8.1, 15.0, NA, 10.3, 7.7))
})

test_that("read_feature_table() detects number and category columns", {
  res <- read_feature_table(test_path("fixtures", "features.csv"))
  expect_identical(
    res$column_types,
    c(ROI = "category", Gls = "number", Gls.1 = "number", Vim = "number",
      Actb = "number", Grade = "category")
  )
  expect_type(res$table$Grade, "character")
})

test_that("read_feature_table() reads empty cells and NA as missing", {
  tab <- read_feature_table(test_path("fixtures", "features.csv"))$table
  expect_identical(which(is.na(tab$Gls)), 4L)
  expect_identical(which(is.na(tab$Gls.1)), 2L)
  expect_identical(which(is.na(tab$Vim)), 3L)
  expect_identical(which(is.na(tab$Actb)), 5L)
  expect_identical(which(is.na(tab$Grade)), 4L)
})

test_that("read_feature_table() reads semicolons with decimal commas, and tabs", {
  csv <- read_feature_table(test_path("fixtures", "features.csv"))
  expect_identical(read_feature_table(test_path("fixtures", "features_semicolon.csv")), csv)
  expect_identical(read_feature_table(test_path("fixtures", "features.tsv")), csv)
})

test_that("read_feature_table() keeps repeated-looking names, with a calm note", {
  res <- read_feature_table(test_path("fixtures", "features.csv"))
  expect_identical(res$messages$level, "note")
  expect_identical(
    res$messages$text,
    "Good to know: 2 features may share a name (e.g. Gls and Gls.1). They are kept as separate features."
  )
})

test_that("read_feature_table() tells apart exactly repeated names and names empty columns", {
  res <- read_feature_table(test_path("fixtures", "features_same_names.csv"))
  expect_identical(names(res$table), c("ROI", "Gls", "Gls.1", "V4"))
  expect_identical(res$table$Gls.1, c(11.9, 7.7))
  texts <- res$messages$text
  expect_true(all(res$messages$level == "note"))
  expect_true(any(grepl("exactly the same name (Gls)", texts, fixed = TRUE)))
  expect_true(any(grepl("1 column has no name; it is called V4.", texts, fixed = TRUE)))
})

test_that("read_feature_table() warns when it reads only part of a table", {
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("ROI,a,b", "r1,1,2", "r2,3,4,5", "r3,6,7"), path)
  res <- read_feature_table(path)
  expect_identical(nrow(res$table), 1L)
  expect_identical(res$messages$level, "warning")
  expect_match(res$messages$text, "only up to line 3", fixed = TRUE)
})

test_that("read_feature_table() stops calmly on large, wrong or empty tables", {
  lim <- upload_limits()
  lim$table_mb <- 0.0001
  expect_error(
    read_feature_table(test_path("fixtures", "features.csv"), limits = lim),
    "This table is 1 MB; the limit is 0.0001 MB", class = "roiprot_problem"
  )
  expect_error(
    read_feature_table(test_path("fixtures", "image.png")),
    "could not be read", class = "roiprot_problem"
  )

  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("ROI", "r1", "r2"), path)
  expect_error(read_feature_table(path), "at least one feature column", class = "roiprot_problem")
  writeLines("ROI,a,b", path)
  expect_error(read_feature_table(path), "no rows", class = "roiprot_problem")
})

test_that("read_feature_table() reads each format with its own reader", {
  expect_identical(names(table_readers), c("wide", "spectronaut"))
  expect_error(read_feature_table(test_path("fixtures", "features.csv"), format = "nope"))
})

# ---- Spectronaut protein report ------------------------------------------------

test_that("read_feature_table() finds a Spectronaut report and turns it around", {
  res <- read_feature_table(test_path("fixtures", "spectronaut_report.tsv"))
  expect_identical(res$format, "spectronaut")
  expect_identical(res$id_column, "Spectronaut sample")
  tab <- res$table
  expect_identical(
    names(tab),
    c("Spectronaut sample", "Gls (P00001;P00001-2)", "Gls (P00002)", "P00003", "Vim", "Actb")
  )
  expect_identical(tab[["Spectronaut sample"]][1:2], c(
    "20260101_XX_madeup_IF_roi_1_Slot1-1_1_1001", "20260101_XX_madeup_IF_roi_2_Slot1-2_1_1002"
  ))
  expect_identical(nrow(tab), 7L)
  expect_identical(tab$Vim, c(1024, 512, 256, 128, 64, 32, 16))
  expect_identical(unname(res$column_types[-1]), rep("number", 5))
  expect_identical(res$proteins$genes, c("Gls", "Gls", NA, "Vim;Vim2", "Actb"))
})

test_that("read_feature_table() reads NaN in a Spectronaut report as missing", {
  tab <- read_feature_table(test_path("fixtures", "spectronaut_report.tsv"))$table
  expect_identical(which(is.na(tab$P00003)), c(1L, 2L, 3L, 5L))
  expect_false(any(is.nan(tab$P00003)))
})

test_that("read_feature_table() says what it read from a Spectronaut report", {
  res <- read_feature_table(test_path("fixtures", "spectronaut_report.tsv"))
  expect_identical(res$messages$level, "note")
  expect_identical(res$messages$text, paste(
    "Spectronaut protein report: 5 proteins in 7 samples. Each sample is linked to the ROI",
    "whose name is part of the sample's name. 1 column is not used (PG.ProteinDescriptions)."
  ))
})

test_that("a wide table stays wide, and a table that is not a report cannot be read as one", {
  expect_identical(read_feature_table(test_path("fixtures", "features.csv"))$format, "wide")
  expect_error(
    read_feature_table(test_path("fixtures", "features.csv"), format = "spectronaut"),
    "not a Spectronaut protein report", class = "roiprot_problem"
  )
})

test_that("spectronaut_sample_names() takes off the number, the quantity and the raw file ending", {
  expect_identical(
    spectronaut_sample_names(c("[1] run_a.d.PG.Quantity", "[12] run_b.raw.PG.Quantity", "run_c.PG.Quantity")),
    c("run_a", "run_b", "run_c")
  )
})

test_that("spectronaut_feature_names() names proteins from the chosen column", {
  proteins <- read_feature_table(test_path("fixtures", "spectronaut_report.tsv"))$proteins
  expect_identical(
    spectronaut_feature_names(proteins, "groups"),
    c("P00001", "P00002", "P00003", "P00004", "P00005")
  )
  expect_identical(
    spectronaut_feature_names(proteins, "names"),
    c("GLS_MOUSE", "GLS2_MOUSE", "P00003_MOUSE", "VIME_MOUSE", "ACTB_MOUSE")
  )
  # the first gene; the protein group when there is none or the name is shared
  expect_identical(
    spectronaut_feature_names(proteins),
    c("Gls (P00001;P00001-2)", "Gls (P00002)", "P00003", "Vim", "Actb")
  )
})

test_that("spectronaut_name_choices() offers only the columns a report has", {
  proteins <- data.frame(groups = c("P1", "P2"), genes = c("A", NA), names = c(NA, NA))
  expect_identical(
    spectronaut_name_choices(proteins),
    c("Gene names (PG.Genes)" = "genes", "Protein groups (PG.ProteinGroups)" = "groups")
  )
})
