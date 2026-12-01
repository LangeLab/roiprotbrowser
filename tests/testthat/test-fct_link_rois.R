# ---- finding the ROI ID ----------------------------------------------------------

test_that("find_roi_id() takes the name when name and class are the same", {
  p <- fixture_parts()
  id <- find_roi_id(p$rois$rois, p$table$table)
  expect_identical(id$source, "name")
  expect_identical(id$column, "ROI")
  expect_identical(id$status, "found")
  expect_identical(id$messages$level, "note")
  expect_identical(
    id$messages$text,
    paste(
      "ROI ID taken from annotation name (the class is the same):",
      "5 of 6 ROIs matched the feature data column \"ROI\"."
    )
  )
})

test_that("find_roi_id() finds IDs that are only in the class", {
  p <- fixture_parts()
  rois <- p$rois$rois
  rois$name <- NA
  id <- find_roi_id(rois, p$table$table)
  expect_identical(id$source, "class")
  expect_identical(id$status, "found")
  expect_match(id$messages$text, "from annotation class: 5 of 6 ROIs", fixed = TRUE)

  # names that are set but do not match the table
  rois$name <- paste("Region", LETTERS[1:6])
  expect_identical(find_roi_id(rois, p$table$table)$source, "class")
})

test_that("find_roi_id() finds the ID column wherever it is in the table", {
  p <- fixture_parts()
  table <- p$table$table[c(2:6, 1)]
  id <- find_roi_id(p$rois$rois, table)
  expect_identical(id$column, "ROI")
})

test_that("find_roi_id() counts different IDs, not ROIs, so a shared class does not win", {
  p <- fixture_parts()
  rois <- p$rois$rois
  rois$class <- rep(c("Tumor", "Stroma"), 3)
  table <- p$table$table
  table$Region <- rep(c("Tumor", "Stroma"), 3)
  id <- find_roi_id(rois, table)
  expect_identical(id$source, "name")
  expect_identical(id$column, "ROI")
  expect_identical(
    id$options,
    data.frame(
      source = c("name", "class"), column = c("ROI", "Region"),
      rois_with_id = c(6L, 6L), ids_matched = c(5L, 2L), rois_matched = c(5L, 6L)
    )
  )
})

test_that("find_roi_id() asks when name and class match equally well", {
  p <- fixture_parts()
  rois <- p$rois$rois
  rois$class <- paste0("sample_", 1:6)
  table <- p$table$table
  table$Sample <- paste0("sample_", c(1:5, 7))
  id <- find_roi_id(rois, table)
  expect_identical(id$status, "needs a choice")
  expect_identical(id$source, NA_character_)
  expect_identical(id$column, NA_character_)
  expect_identical(id$messages$level, "warning")
  expect_match(id$messages$text, "both match the feature data equally well (5 of 6 ROIs)", fixed = TRUE)
})

test_that("find_roi_id() asks when neither name nor class matches well", {
  p <- fixture_parts()
  table <- p$table$table
  table$ROI <- c("roi_1", "roi_2", paste0("other_", 1:4))
  id <- find_roi_id(p$rois$rois, table)
  expect_identical(id$status, "needs a choice")
  expect_match(id$messages$text, "at best 2 of 6 ROIs have a row in it", fixed = TRUE)
})

test_that("find_roi_id() takes the name with no table if names are unique, else the class", {
  p <- fixture_parts()
  rois <- p$rois$rois
  id <- find_roi_id(rois)
  expect_identical(id$source, "name")
  expect_identical(id$column, NA_character_)
  expect_identical(id$status, "no table")
  expect_identical(
    id$messages$text,
    "ROI ID taken from annotation name (there is no feature data to match it with)."
  )

  rois$name <- c("a", "a", "b", "c", "d", "e")
  expect_identical(find_roi_id(rois)$source, "class")
  rois$name <- NA
  expect_identical(find_roi_id(rois)$source, "class")
})

test_that("find_roi_id() takes choices made by hand", {
  p <- fixture_parts()
  rois <- p$rois$rois
  table <- p$table$table

  id <- find_roi_id(rois, table, id_source = "class")
  expect_identical(id$source, "class")
  expect_identical(id$column, "ROI")
  expect_identical(id$status, "set by hand")
  expect_match(id$messages$text, "^ROI ID set by hand: taken from annotation class")

  # a poor choice made by hand is kept, with a warning
  id <- find_roi_id(rois, table, id_source = "name", id_column = "Grade")
  expect_identical(id$column, "Grade")
  expect_identical(id$status, "set by hand")
  expect_identical(id$messages$level, c("note", "warning"))
  expect_match(id$messages$text[2], "None of the ROI IDs match the feature data column \"Grade\"")

  # the ROI ID choice from a tie, made by hand
  rois$class <- paste0("sample_", 1:6)
  table$Sample <- paste0("sample_", c(1:5, 7))
  id <- find_roi_id(rois, table, id_source = "class")
  expect_identical(id$column, "Sample")
  expect_identical(id$status, "set by hand")
})

test_that("find_roi_id() keeps a column set by hand that matches few ROIs", {
  p <- fixture_parts()
  rois <- p$rois$rois
  table <- p$table$table
  table$Region <- c("roi_1", "roi_2", paste0("other_", 1:4))

  # 2 of 6 is under half, so on its own the app would ask; a column set by
  # hand is the answer, so it is taken and a warning says how few matched
  id <- find_roi_id(rois, table, id_column = "Region")
  expect_identical(id$status, "set by hand")
  expect_identical(id$column, "Region")
  expect_identical(id$source, "name")
  expect_identical(id$messages$level, c("note", "warning"))
  expect_identical(
    id$messages$text,
    c(
      paste(
        "ROI ID set by hand: taken from annotation name (the class is the same):",
        "2 of 6 ROIs matched the feature data column \"Region\"."
      ),
      paste(
        "Only 2 of 6 ROIs have a row in the feature data column \"Region\". Please check the column,",
        "and whether the ROI ID is the annotation name or the annotation class."
      )
    )
  )

  # the source still follows the column; the name wins when both match it
  # equally well
  rois$class <- c("roi_1", "roi_2", paste0("x_", 1:4))
  id <- find_roi_id(rois, table, id_column = "Region")
  expect_identical(id$status, "set by hand")
  expect_identical(id$source, "name")
  rois$class <- paste0("other_", 1:6)
  id <- find_roi_id(rois, table, id_column = "Region")
  expect_identical(id$source, "class")
})

test_that("find_roi_id() stops calmly on choices that cannot work", {
  p <- fixture_parts()
  expect_error(
    find_roi_id(p$rois$rois, p$table$table, id_source = "label"),
    class = "roiprot_problem"
  )
  expect_error(
    find_roi_id(p$rois$rois, p$table$table, id_column = "Not there"),
    "The feature data has no column \"Not there\"", fixed = TRUE
  )
  expect_error(find_roi_id(p$rois$rois, id_column = "ROI"), class = "roiprot_problem")
})

test_that("find_roi_id() matches number IDs with a number column", {
  p <- fixture_parts()
  rois <- p$rois$rois
  rois$name <- as.character(1:6)
  rois$class <- NA
  table <- p$table$table
  table$ROI <- c(1:5, 7L)
  id <- find_roi_id(rois, table)
  expect_identical(id$source, "name")
  expect_identical(id$column, "ROI")
})

# ---- matching ROIs and table rows ------------------------------------------------

link_fixture <- function(p, id = find_roi_id(p$rois$rois, p$table$table)) {
  link_rois(p$rois$rois, p$rois$measurements, p$table$table, p$table$column_types, id)
}

test_that("link_rois() gives one feature row per ROI, in ROI order", {
  p <- fixture_parts()
  res <- link_fixture(p)
  expect_identical(res$rois$id, paste0("roi_", 1:6))
  expect_identical(names(res$rois)[1], "id")
  f <- res$features
  expect_identical(nrow(f), 6L)
  expect_identical(
    names(f),
    c("Gls", "Gls.1", "Vim", "Actb", "Grade", "Area \u00b5m^2 (QuPath)", "Cells inside (QuPath)")
  )
  expect_identical(f$Gls, c(12.5, 8.1, 15.0, NA, 10.3, NA))
  expect_identical(f$Grade, c("low", "high", "high", NA, "low", NA))
  expect_identical(f[["Cells inside (QuPath)"]], c(112, 48, 203, 77, 340, 15))
  expect_identical(rownames(f), as.character(1:6))
  expect_identical(
    res$column_types,
    c(
      Gls = "number", Gls.1 = "number", Vim = "number", Actb = "number",
      Grade = "category", "Area \u00b5m^2 (QuPath)" = "number",
      "Cells inside (QuPath)" = "number"
    )
  )
})

test_that("link_rois() reports ROIs with no row and rows with no ROI", {
  p <- fixture_parts()
  res <- link_fixture(p)
  expect_identical(res$matching$rois_without_row, "roi_6")
  expect_identical(res$matching$rows_without_roi, "roi_7")
  expect_identical(res$messages$level, c("note", "note"))
  expect_identical(res$messages$text, c(
    "1 ROI has no row in the table (roi_6). It is drawn without values.",
    "1 table row has no ROI (roi_7). It is left out of the figure."
  ))
})

test_that("link_rois() ignores spaces and case, with a warning for case", {
  p <- fixture_parts()
  p$table$table$ROI <- c(" roi_1", "roi_2 ", "ROI_3", "Roi_4", "roi_5", "roi_7")
  id <- find_roi_id(p$rois$rois, p$table$table)
  expect_identical(id$status, "found")
  res <- link_fixture(p, id)
  expect_identical(res$features$Gls[1:5], c(12.5, 8.1, 15.0, NA, 10.3))
  expect_identical(res$matching$case_ignored, c("roi_3", "roi_4"))
  warning <- res$messages$text[res$messages$level == "warning"]
  expect_identical(warning, paste(
    "2 ROI IDs match the table only when upper and lower case are ignored",
    "(e.g. roi_3 and ROI_3). Please check that they are the same ROIs."
  ))
})

test_that("link_rois() reports duplicate IDs after ignoring case", {
  p <- fixture_parts()
  p$rois$rois$name[2] <- "ROI_1"
  p$table$table$ROI[3] <- "roi_1"
  id <- find_roi_id(p$rois$rois, p$table$table, id_source = "name")
  res <- link_fixture(p, id)
  expect_identical(res$matching$duplicate_roi_ids, "ROI_1")
  expect_identical(res$matching$duplicate_table_ids, "roi_1")
  texts <- res$messages$text[res$messages$level == "warning"]
  expect_true(any(grepl("Some ROIs share the same ID (ROI_1;", texts, fixed = TRUE)))
  expect_true(any(grepl("more than one row for some ROI IDs (roi_1;", texts, fixed = TRUE)))
  # the first table row is used for both ROIs
  expect_identical(res$features$Gls[1:2], c(12.5, 12.5))
})

test_that("link_rois() lists annotations without an ID", {
  p <- fixture_parts()
  extra <- read_rois(test_path("fixtures", "rois_extra.geojson"))
  id <- find_roi_id(extra$rois, p$table$table, id_source = "name", id_column = "ROI")
  res <- link_rois(extra$rois, extra$measurements, p$table$table, p$table$column_types, id)
  expect_identical(res$rois$id, c("roi_8", NA))
  expect_identical(res$matching$no_id, 2L)
  expect_true(any(grepl(
    "1 annotation has no annotation name, so it has no ROI ID (e.g. a tissue outline).",
    res$messages$text, fixed = TRUE
  )))
})

test_that("link_rois() adds a number to a QuPath measurement whose name is in the table", {
  p <- fixture_parts()
  p$table$table[["Cells inside (QuPath)"]] <- 1:6
  p$table$column_types[["Cells inside (QuPath)"]] <- "number"
  res <- link_fixture(p)
  expect_identical(
    tail(names(res$features), 3),
    c("Cells inside (QuPath)", "Area \u00b5m^2 (QuPath)", "Cells inside (QuPath).1")
  )
  expect_identical(res$features[["Cells inside (QuPath)"]], c(1:5, NA))
  expect_true(any(grepl("e.g. Cells inside (QuPath).1", res$messages$text, fixed = TRUE)))
})

test_that("link_rois() leaves features out until the ROI ID is chosen", {
  p <- fixture_parts()
  id <- list(source = NA_character_, column = NA_character_, status = "needs a choice")
  res <- link_fixture(p, id)
  expect_identical(res$rois$id, rep(NA_character_, 6))
  expect_identical(names(res$features), c("Area \u00b5m^2 (QuPath)", "Cells inside (QuPath)"))
  expect_identical(nrow(res$messages), 0L)
})

test_that("link_rois() works with no table (QuPath measurements only)", {
  p <- fixture_parts()
  id <- find_roi_id(p$rois$rois)
  res <- link_rois(p$rois$rois, p$rois$measurements, id = id)
  expect_identical(res$rois$id, paste0("roi_", 1:6))
  expect_identical(unname(res$column_types), c("number", "number"))
  expect_identical(nrow(res$messages), 0L)
})

# ---- a ROI ID as a piece of the table ID (Spectronaut report) -------------------

test_that("table_id_match() finds a ROI ID as a whole piece of a sample name", {
  m <- table_id_match(
    c("run_IF_roi_1_Slot1", "run_IF_ROI_10_Slot1", "run_roi_2_roi_3_x", "roi_4", "nothing", NA),
    c("roi_1", "roi_2", "roi_3", "roi_4"), "piece"
  )
  # "roi_1" is not in "roi_10"; two ROI names stand for none
  expect_identical(m$keys, c("roi_1", NA, NA, "roi_4", NA, NA))
  expect_identical(m$several, c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE))
  expect_identical(m$text, c("roi_1", NA, NA, "roi_4", NA, NA))
})

test_that("table_id_match() does not count a piece inside another one, and ignores case", {
  m <- table_id_match(c("run_Tumor_1_a", "run_tumor_b"), c("tumor", "tumor_1"), "piece")
  expect_identical(m$keys, c("tumor_1", "tumor"))
  expect_identical(m$text, c("Tumor_1", "tumor"))
  expect_identical(m$several, c(FALSE, FALSE))
})

test_that("table_id_match() finds ROI IDs with regular expression characters as they are", {
  m <- table_id_match(c("run_a.b_1", "run_axb_1", "run_(x)_2"), c("a.b", "(x)"), "piece")
  expect_identical(m$keys, c("a.b", NA, "(x)"))
})

test_that("table_id_match() compares exact IDs as before", {
  m <- table_id_match(c(" roi_1", "ROI_2", ""), c("roi_1", "roi_2"))
  expect_identical(m$keys, c("roi_1", "roi_2", NA))
  expect_identical(m$text, c("roi_1", "ROI_2", NA))
})
