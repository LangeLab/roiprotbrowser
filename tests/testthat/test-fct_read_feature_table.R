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
    "This feature data file is 1 MB; the limit is 0.0001 MB", class = "roiprot_problem"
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
    "not a Spectronaut report the app can read", class = "roiprot_problem"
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

# ---- Spectronaut report, long layout, several quantities (#33) ---------------

test_that("read_feature_table() finds a long Spectronaut report and reads each quantity", {
  res <- read_feature_table(test_path("fixtures", "spectronaut_precursor_report.tsv"))
  expect_identical(res$format, "spectronaut")
  expect_identical(names(res$quantities), c("PG.Quantity", "EG.TotalQuantity (Settings)"))
  expect_identical(
    spectronaut_quantity_choices(res$quantities),
    c("Proteins: PG.Quantity" = "PG.Quantity", "Precursors: EG.TotalQuantity (Settings)" = "EG.TotalQuantity (Settings)")
  )
  # PG.Quantity first: one column per protein, as in a protein report
  expect_identical(res$quantity, "PG.Quantity")
  expect_identical(names(res$table), c("Spectronaut sample", "Gls (P00001;P00001-2)", "Gls (P00002)", "Vim", "Actb"))
  expect_identical(res$table[["Spectronaut sample"]][1], "20260101_XX_madeup_IF_roi_1_Slot2-1_1_2001")
  expect_identical(res$table$Vim, c(1024, 512, 256, 128, 64))
  # NaN in roi_3, no row in roi_4: both missing
  expect_identical(res$table$Actb, c(16, 32, NA, NA, 128))
  expect_identical(unname(res$column_types[-1]), rep("number", 4))
})

test_that("a precursor is named by its gene, sequence and charge; a shared name gets the modified sequence", {
  q <- read_feature_table(test_path("fixtures", "spectronaut_precursor_report.tsv"))$quantities[["EG.TotalQuantity (Settings)"]]
  expect_identical(q$level, "precursor")
  expect_identical(names(q$table), c(
    "Spectronaut sample",
    "Gls \u00b7 LMEGEESR/2+ (_LMEGEESR_)", "Gls \u00b7 LMEGEESR/2+ (_LM[Oxidation (M)]EGEESR_)",
    "Gls \u00b7 VSDAAGK/2+", "Vim \u00b7 LLEGEESR/2+", "Vim \u00b7 LLEGEESR/3+", "Actb \u00b7 AGFAGDDAPR/2+"
  ))
  expect_identical(q$table[["Vim \u00b7 LLEGEESR/3+"]], c(100, 50, 25, 12.5, 6.25))
  expect_identical(q$proteins$key[5], "precursor:P00004|_LLEGEESR_|3")
  expect_identical(
    spectronaut_feature_names(q$proteins, "groups")[4:5],
    c("P00004 \u00b7 LLEGEESR/2+", "P00004 \u00b7 LLEGEESR/3+")
  )
})

test_that("read_feature_table() says what it read from a report with several quantities", {
  res <- read_feature_table(test_path("fixtures", "spectronaut_precursor_report.tsv"))
  expect_identical(res$messages$text, c(
    paste(
      "Spectronaut precursor report: 4 proteins (PG.Quantity) in 5 samples. Each sample is linked to the ROI",
      "whose name is part of the sample's name. 6 columns are not used (R.Condition, PG.ProteinAccessions,",
      "PG.ProteinDescriptions and 3 more)."
    ),
    paste(
      "The report has 2 quantities: PG.Quantity for proteins and EG.TotalQuantity (Settings) for precursors.",
      "Choose the one that colors the ROIs with Quantity, below your files."
    )
  ))
  expect_match(res$read_texts[["EG.TotalQuantity (Settings)"]], "6 precursors (EG.TotalQuantity (Settings)) in 5 samples", fixed = TRUE)
})

test_that("a pivot report with several quantities offers each, and a report with one offers none", {
  path <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c(
    "PG.ProteinGroups\tPG.Genes\t[1] run_roi_1.d.PG.Quantity\t[2] run_roi_2.d.PG.Quantity\t[1] run_roi_1.d.PG.IBAQ\t[2] run_roi_2.d.PG.IBAQ\t[1] run_roi_1.d.PG.Qvalue",
    "P1\tVim\t10\t20\t1\t2\t0.01",
    "P2\tActb\t30\tNaN\t3\t4\t0.01"
  ), path)
  res <- read_feature_table(path)
  expect_identical(names(res$quantities), c("PG.Quantity", "PG.IBAQ"))
  expect_identical(res$quantities$PG.IBAQ$table$Vim, c(1, 2))
  expect_identical(res$quantities$PG.IBAQ$table[["Spectronaut sample"]], c("run_roi_1", "run_roi_2"))
  expect_identical(res$table$Actb, c(30, NA))
  # a per-sample column that is not a quantity is not used, named once
  expect_match(res$messages$text[1], "1 column is not used (PG.Qvalue)", fixed = TRUE)
  one <- read_feature_table(test_path("fixtures", "spectronaut_report.tsv"))
  expect_identical(names(one$quantities), "PG.Quantity")
  expect_identical(nrow(one$messages), 1L)
})

test_that("PEP.Quantity gives one feature per peptide, named by its gene and sequence", {
  path <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c(
    "R.FileName\tPG.ProteinGroups\tPG.Genes\tPG.Quantity\tPEP.StrippedSequence\tPEP.Quantity\tEG.ModifiedSequence\tFG.Charge\tEG.TotalQuantity (Settings)",
    # one Vim peptide with two precursors: its PEP.Quantity is on both rows
    "run_roi_1\tP4\tVim\t1000\tLLEGEESR\t300\t_LLEGEESR_\t2\t200",
    "run_roi_1\tP4\tVim\t1000\tLLEGEESR\t300\t_LLEGEESR_\t3\t100",
    "run_roi_1\tP5\tActb\t50\tAGFAGDDAPR\t50\t_AGFAGDDAPR_\t2\t50",
    "run_roi_2\tP4\tVim\t800\tLLEGEESR\t240\t_LLEGEESR_\t2\t160",
    "run_roi_2\tP4\tVim\t800\tLLEGEESR\t240\t_LLEGEESR_\t3\t80"
  ), path)
  res <- read_feature_table(path)
  expect_identical(
    unname(spectronaut_quantity_choices(res$quantities)), c("PG.Quantity", "PEP.Quantity", "EG.TotalQuantity (Settings)")
  )
  q <- res$quantities$PEP.Quantity
  expect_identical(q$level, "peptide")
  expect_identical(names(q$table), c("Spectronaut sample", "Vim · LLEGEESR", "Actb · AGFAGDDAPR"))
  expect_identical(q$table[["Vim · LLEGEESR"]], c(300, 240))
  expect_identical(q$table[["Actb · AGFAGDDAPR"]], c(50, NA))
  expect_identical(q$proteins$key, c("peptide:P4|LLEGEESR", "peptide:P5|AGFAGDDAPR"))
  expect_match(res$messages$text[2], "PEP.Quantity for peptides", fixed = TRUE)
})

test_that("a precursor can be found by EG.PrecursorId, and modifications are taken off its sequence", {
  path <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c(
    "R.FileName\tPG.ProteinGroups\tPG.Genes\tEG.PrecursorId\tEG.TotalQuantity (Settings)",
    "run_roi_1\tP1\tVim\t_LM[Oxidation (M)]EK_.2\t5",
    "run_roi_2\tP1\tVim\t_LM[Oxidation (M)]EK_.2\t6"
  ), path)
  res <- read_feature_table(path)
  expect_identical(res$quantity, "EG.TotalQuantity (Settings)")
  expect_identical(names(res$table), c("Spectronaut sample", "Vim \u00b7 LMEK/2+"))
  expect_identical(strip_modifications(c("_M[Oxidation (M)]EK_", "_C(cam)AR_")), c("MEK", "CAR"))
})

# ---- Spectronaut PTM site report (#40) ------------------------------------------

test_that("a PTM pivot report, with no PG.ProteinGroups, is found and gives one feature per site", {
  res <- read_feature_table(test_path("fixtures", "spectronaut_ptm_pivot_report.tsv"))
  expect_identical(res$format, "spectronaut")
  expect_identical(res$quantity, "PTM.Quantity")
  expect_identical(res$quantities$PTM.Quantity$level, "site")
  # no genes: named by the site's protein; multiplicity only when more than 1
  expect_identical(names(res$table), c("Spectronaut sample", "P00004 S72", "P00004 S72 M2", "P00004-2 S72", "P00005 M44"))
  expect_identical(res$table[["Spectronaut sample"]], paste0("20260101_XX_madeup_IF_roi_", 1:3, "_Slot3-", 1:3))
  expect_identical(res$table[["P00004 S72"]], c(100, 50, NA))
  expect_identical(res$table[["P00004 S72 M2"]], c(10, NA, 5))
  expect_identical(res$proteins$key[2], "site:P00004_S72_M2_2")
  expect_identical(spectronaut_name_choices(res$proteins), c("Proteins (PTM.ProteinId)" = "groups"))
  expect_identical(res$messages$text, c(
    paste(
      "Spectronaut PTM report: 4 sites in 3 samples. Each sample is linked to the ROI",
      "whose name is part of the sample's name. 1 column is not used (PTM.FlankingRegion)."
    ),
    "Sites in the report: 3 Phospho (STY) and 1 Oxidation (M)."
  ))
})

test_that("a PTM long report shows its sites first, named by gene, with its proteins as a second quantity", {
  res <- read_feature_table(test_path("fixtures", "spectronaut_ptm_report.tsv"))
  expect_identical(
    spectronaut_quantity_choices(res$quantities),
    c("Proteins: PG.Quantity" = "PG.Quantity", "Sites: PTM.Quantity" = "PTM.Quantity")
  )
  expect_identical(res$quantity, "PTM.Quantity")
  # the same gene and site on two isoforms: the protein in brackets
  expect_identical(
    names(res$table),
    c("Spectronaut sample", "Vim S72 (P00004)", "Vim S72 (P00004-2)", "Vim S72 M2", "Actb M44")
  )
  # no row for a site in a run: missing
  expect_identical(res$table[["Vim S72 M2"]], c(10, NA, 5))
  expect_identical(res$quantities$PG.Quantity$table$Vim, c(1000, 800, 600))
  expect_identical(spectronaut_feature_names(res$proteins, "groups"), c("P00004 S72", "P00004-2 S72", "P00004 S72 M2", "P00005 M44"))
  expect_match(res$messages$text[1], "Spectronaut PTM report: 4 sites (PTM.Quantity) in 3 samples", fixed = TRUE)
  expect_match(res$messages$text[1], "PTM.SiteProbability", fixed = TRUE)
  expect_match(res$messages$text[2], "PG.Quantity for proteins and PTM.Quantity for sites", fixed = TRUE)
  expect_identical(res$messages$text[3], "Sites in the report: 3 Phospho (STY) and 1 Oxidation (M).")
})
