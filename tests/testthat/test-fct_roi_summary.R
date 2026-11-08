# One ROI's details, for the popup on a click (#27). The made-up files:
# roi_1 to roi_5 have a table row (roi_7's row has no ROI), roi_6 has
# none; the table has 5 features (Grade is a category), and the GeoJSON
# adds two QuPath measurements, which are not counted or ranked.

# The made-up ROIs with a table of `n` number features f01, f02, ... (in
# roi_1, f01 has the lowest value and the last one the highest, the other
# way round in roi_2; the order of the columns is mixed) and a category
# feature. roi_3 to roi_5 have rows too, so the ROI ID is found.
many_features_dataset <- function(n = 25) {
  set.seed(1)
  columns <- sprintf("f%02d", sample(n))
  values <- as.integer(sub("f", "", columns))
  rows <- c(
    paste(c("ROI", columns, "Kind"), collapse = ","),
    paste(c("roi_1", values, "a"), collapse = ","),
    paste(c("roi_2", n + 1 - values, "b"), collapse = ","),
    vapply(3:5, function(i) paste(c(paste0("roi_", i), values * i, "c"), collapse = ","), "")
  )
  file <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  writeLines(rows, file)
  p <- fixture_parts()
  build_dataset(p$image, p$rois, p$project, file)
}

spectronaut_summary_dataset <- function(...) {
  parts <- fixture_parts()
  parts$table <- read_feature_table(test_path("fixtures", "spectronaut_report.tsv"))
  build_dataset(parts$image, parts$rois, parts$project, parts$table, ...)
}

test_that("roi_summary() counts the features with and without a value", {
  d <- fixture_dataset()
  s <- roi_summary(d, "roi_1")
  expect_identical(s$id, "roi_1")
  expect_true(s$in_table)
  expect_identical(c(s$n_features, s$n_values, s$n_missing), c(5L, 5L, 0L))
  expect_identical(s$n_measurements, 2L)
  # roi_2 has no Gls.1
  s <- roi_summary(d, "roi_2")
  expect_identical(c(s$n_values, s$n_missing), c(4L, 1L))
  expect_false("Gls.1" %in% c(s$highest$feature, s$lowest$feature))
  expect_identical(s$n_categories, 1L)
  expect_false(s$proteins)
  expect_false(s$log2)
})

test_that("roi_summary() gives the value of the feature shown and its place among the ROIs", {
  d <- fixture_dataset()
  # Vim: roi_1 3.2, roi_2 4.7, roi_4 2.1, roi_5 5.5 (roi_3 has none)
  s <- roi_summary(d, "roi_1", "Vim")$shown
  expect_identical(s$feature, "Vim")
  expect_identical(s$type, "number")
  expect_equal(s$value, 3.2)
  expect_identical(c(s$rank, s$of), c(3L, 4L))
  expect_identical(roi_summary(d, "roi_5", "Vim")$shown$rank, 1L)
  expect_identical(roi_summary(d, "roi_4", "Vim")$shown$rank, 4L)
  # no value: no place
  s <- roi_summary(d, "roi_3", "Vim")$shown
  expect_true(is.na(s$value))
  expect_true(is.na(s$rank))
  # no feature shown, or one not in the data
  expect_null(roi_summary(d, "roi_1")$shown)
  expect_null(roi_summary(d, "roi_1", "Nope")$shown)
})

test_that("roi_summary() gives tied ROIs the same, best place", {
  d <- fixture_dataset()
  d$features$Vim <- c(5, 5, 1, NA, 2, NA)
  expect_identical(roi_summary(d, "roi_1", "Vim")$shown$rank, 1L)
  expect_identical(roi_summary(d, "roi_2", "Vim")$shown$rank, 1L)
  expect_identical(roi_summary(d, "roi_5", "Vim")$shown$rank, 3L)
})

test_that("category features are not ranked", {
  d <- fixture_dataset()
  s <- roi_summary(d, "roi_1", "Grade")
  expect_identical(s$shown$type, "category")
  expect_identical(s$shown$value, "low")
  expect_true(is.na(s$shown$rank))
  expect_false("Grade" %in% c(s$highest$feature, s$lowest$feature))
})

test_that("roi_summary() lists the 10 highest and the 10 lowest number features, by the ROI's own values", {
  d <- many_features_dataset(25)
  s <- roi_summary(d, "roi_1")
  expect_identical(s$highest$feature, sprintf("f%02d", 25:16))
  expect_equal(s$highest$value, 25:16)
  expect_identical(s$lowest$feature, sprintf("f%02d", 1:10))
  expect_equal(s$lowest$value, 1:10)
  expect_false("Kind" %in% c(s$highest$feature, s$lowest$feature))
  # by this ROI's values, not by the other ROIs'
  s <- roi_summary(d, "roi_2")
  expect_identical(s$highest$feature[1], "f01")
  expect_identical(s$lowest$feature[1], "f25")
  # another number of features
  s <- roi_summary(d, "roi_1", n = 3)
  expect_identical(s$highest$feature, c("f25", "f24", "f23"))
  expect_identical(s$lowest$feature, c("f01", "f02", "f03"))
})

test_that("with few number features, none is listed twice", {
  # roi_1: Actb 101.4, Gls 12.5, Gls.1 11.9, Vim 3.2
  s <- roi_summary(fixture_dataset(), "roi_1", n = 3)
  expect_identical(s$highest$feature, c("Actb", "Gls", "Gls.1"))
  expect_identical(s$lowest$feature, "Vim")
  s <- roi_summary(fixture_dataset(), "roi_1")
  expect_identical(s$highest$feature, c("Actb", "Gls", "Gls.1", "Vim"))
  expect_identical(nrow(s$lowest), 0L)
})

test_that("the QuPath measurements are left out, unless there is no table", {
  s <- roi_summary(fixture_dataset(), "roi_1")
  expect_false(any(grepl("QuPath", c(s$highest$feature, s$lowest$feature))))
  # the feature shown is given whatever it is (cells: 112, 48, 203, 77,
  # 340, 15)
  expect_identical(roi_summary(fixture_dataset(), "roi_1", "Cells inside (QuPath)")$shown$rank, 3L)
  p <- fixture_parts()
  d <- build_dataset(p$image, p$rois, p$project)
  s <- roi_summary(d, "roi_1")
  expect_identical(c(s$n_features, s$n_measurements), c(2L, 0L))
  expect_identical(s$highest$feature, c("Area \u00b5m^2 (QuPath)", "Cells inside (QuPath)"))
})

test_that("an ROI without a table row says so", {
  s <- roi_summary(fixture_dataset(), "roi_6", "Vim")
  expect_false(s$in_table)
  expect_identical(c(s$n_values, s$n_missing), c(0L, 5L))
  expect_identical(nrow(s$highest), 0L)
  expect_true(is.na(s$shown$value))
})

test_that("an ID that no ROI has gives NULL", {
  d <- fixture_dataset()
  expect_null(roi_summary(d, "roi_7"))
  expect_null(roi_summary(d, NA_character_))
  expect_null(roi_summary(d, character()))
})

test_that("with log2 on, the values are log2 and the order is the same", {
  plain <- spectronaut_summary_dataset()
  logged <- spectronaut_summary_dataset(log2 = TRUE)
  id <- plain$rois$id[1]
  a <- roi_summary(plain, id, "Vim")
  b <- roi_summary(logged, id, "Vim")
  expect_true(b$log2)
  expect_equal(b$shown$value, log2(a$shown$value))
  expect_identical(b$shown$rank, a$shown$rank)
  # (a value of 0 has no log2, so it is missing then)
  proteins <- function(s) s$highest[s$highest$value > 0, ]
  expect_identical(proteins(b)$feature, proteins(a)$feature)
  expect_equal(proteins(b)$value, log2(proteins(a)$value))
})

test_that("roi_summary() says when every feature is a protein", {
  d <- spectronaut_summary_dataset()
  expect_true(roi_summary(d, d$rois$id[1])$proteins)
  expect_false(roi_summary(fixture_dataset(), "roi_1")$proteins)
})

test_that("the popup's texts read as planned", {
  expect_identical(text_roi_values(3210, 4749, proteins = TRUE), "Proteins with a value: 3,210 of 4,749 (32% missing)")
  expect_identical(text_roi_values(7, 7), "Features with a value: 7 of 7 (none missing)")
  expect_identical(text_roi_values(999, 1000), "Features with a value: 999 of 1,000 (under 1% missing)")
  expect_identical(text_roi_values(1, 1000), "Features with a value: 1 of 1,000 (over 99% missing)")
  shown <- list(feature = "Cd3e", type = "number", value = 15400, rank = 4L, of = 24L)
  expect_identical(text_roi_shown(shown), "Cd3e: 15,400, 4th highest of 24 ROIs")
  expect_identical(text_roi_shown(modifyList(shown, list(rank = 1L))), "Cd3e: 15,400, the highest of 24 ROIs")
  expect_identical(text_roi_shown(modifyList(shown, list(rank = 24L))), "Cd3e: 15,400, the lowest of 24 ROIs")
  expect_identical(text_roi_shown(modifyList(shown, list(rank = 1L, of = 1L))), "Cd3e: 15,400, the only ROI with a value")
  expect_identical(text_roi_shown(modifyList(shown, list(value = NA, rank = NA, of = NA))), "Cd3e: no value")
  expect_identical(text_roi_shown(list(feature = "Grade", type = "category", value = "low", rank = NA, of = NA)), "Grade: low")
  expect_identical(vapply(c(1, 2, 3, 4, 11, 12, 13, 21, 22, 101, 111), ordinal, ""),
                   c("1st", "2nd", "3rd", "4th", "11th", "12th", "13th", "21st", "22nd", "101st", "111th"))
  expect_identical(text_roi_list_title(10, "highest", proteins = TRUE), "The 10 highest proteins")
  expect_identical(text_roi_list_title(3, "lowest"), "The 3 lowest features")
  expect_identical(text_roi_lists_help(TRUE, 0), "Click a name to show it on the map.")
  expect_identical(text_roi_lists_help(FALSE, 0), "")
  expect_match(text_roi_lists_help(TRUE, 1, log2 = TRUE, n_measurements = 2), "not ranked.*QuPath.*log2")
  expect_identical(text_back_to("Cd3e"), "\u2190 Back to Cd3e")
})

test_that("the popup shows the counts, the feature shown and the lists with clickable names", {
  d <- fixture_dataset()
  html <- as.character(roi_details_modal(roi_summary(d, "roi_1", "Vim", n = 2), "figure-details_feature"))
  expect_match(html, "ROI roi_1", fixed = TRUE)
  expect_match(html, "Features with a value: 5 of 5 (none missing)", fixed = TRUE)
  expect_match(html, "QuPath measurements are not counted or ranked.", fixed = TRUE)
  expect_match(html, "Vim: 3.2, 3rd highest of 4 ROIs", fixed = TRUE)
  expect_match(html, "The 2 highest features", fixed = TRUE)
  expect_match(html, "data-feature-input=\"figure-details_feature\" data-feature=\"Vim\"", fixed = TRUE)
  expect_match(html, "Category features are not ranked.", fixed = TRUE)
  expect_match(html, "btn-close", fixed = TRUE)
  expect_no_match(html, "No values for this ROI", fixed = TRUE)
  html <- as.character(roi_details_modal(roi_summary(d, "roi_6", "Vim"), "x"))
  expect_match(html, "No values for this ROI in the table.", fixed = TRUE)
})
