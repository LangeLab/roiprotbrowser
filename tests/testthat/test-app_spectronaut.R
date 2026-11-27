# A Spectronaut protein report as the feature table (#18), in a headless
# browser with the made-up files. No screenshots or recorded values are
# kept: each test checks what the page shows.

upload_spectronaut <- function(app) {
  upload_fixtures(
    app, image = "image.png", rois = "rois.geojson", project = "project.qpproj", table = "spectronaut_report.tsv"
  )
}

# The text of the feature shown in the feature list.
shown_feature_label <- function(app) {
  app$get_js("document.querySelector('#figure-feature').parentElement.querySelector('.selectize-input .item').innerText")
}

test_that("a Spectronaut report is linked to the ROIs and its proteins are listed with their gene and group", {
  app <- start_app()
  upload_spectronaut(app)
  wait_for_figure_text(app, "Gls (P00001;P00001-2)")
  expect_match(app$get_text("#figure-messages"), "Spectronaut protein report: 5 proteins in 7 samples", fixed = TRUE)
  expect_identical(app$get_value(input = "dataset-feature_names"), "genes")
  # no table column to choose: the ROI names are found in the sample names
  expect_false(is_shown(app, "dataset-id_column"))
  expect_true(is_shown(app, "dataset-id_source"))
  expect_match(app$get_text("#figure-messages"), "found in the sample names of the Spectronaut report", fixed = TRUE)

  app$set_inputs(`figure-feature` = "Vim")
  app$wait_for_js("document.querySelector('#figure-feature').parentElement.querySelector('.selectize-input .item').innerText.includes('Vim')")
  expect_identical(shown_feature_label(app), "Vim · P00004")
  # 5 of the 6 ROIs have a sample (roi_6 has none)
  expect_identical(figure_roi_count(app), 6L)
})

test_that("other feature names keep the feature shown and its settings; log2 changes the values", {
  app <- start_app()
  upload_spectronaut(app)
  app$set_inputs(`figure-feature` = "Vim")
  open_section(app, "Colors")
  app$set_inputs(`figure-color_min` = 0, `figure-color_max` = 2000)
  open_section(app, "Legend and scale bar")
  app$set_inputs(`figure-legend_title` = "Vimentin")
  app$set_inputs(`figure-feature_type` = "category")
  app$set_inputs(`export-batch_features` = c("Vim", "Actb"))
  wait_for_settings(app, function(s) identical(s$legend_titles, list(Vim = "Vimentin")) && length(s$color_range) == 1)

  # protein groups: the same protein, under its new name, with its settings
  app$set_inputs(`dataset-feature_names` = "groups")
  wait_for_settings(app, function(s) identical(s$view$feature, "P00004"))
  s <- app$get_value(export = "figure-settings")
  expect_identical(s$color_range, list(P00004 = list(min = 0, max = 2000)))
  expect_identical(s$legend_titles, list(P00004 = "Vimentin"))
  wait_for_export_settings(app, function(s) identical(s$batch$features, c("P00004", "P00005")))
  app$wait_for_js("document.querySelector('#figure-feature').parentElement.querySelector('.selectize-input .item').innerText.includes('P00004')")
  expect_identical(shown_feature_label(app), "P00004 · Vim")
  expect_identical(app$get_value(input = "figure-feature_type"), "category")

  # log2: Vim's values 1024 to 64 become 10 to 6
  app$set_inputs(`figure-feature_type` = "number")
  app$set_inputs(`dataset-log2` = TRUE)
  app$wait_for_js("document.getElementById('figure-color_range_help').innerText.includes('6 to 10')")
  expect_identical(app$get_value(export = "figure-settings")$view$feature, "P00004")
})

test_that("a wide table still shows the table column with the ROI ID", {
  app <- start_app()
  upload_all_fixtures(app)
  app$wait_for_js("document.getElementById('figure-figure').querySelector('svg') !== null")
  expect_true(is_shown(app, "dataset-id_column"))
  expect_false(is_shown(app, "dataset-feature_names"))
})

test_that("a report with several quantities offers Quantity, and precursors can color the ROIs (#33)", {
  app <- start_app()
  upload_fixtures(
    app, image = "image.png", rois = "rois.geojson", project = "project.qpproj",
    table = "spectronaut_precursor_report.tsv"
  )
  wait_for_figure_text(app, "Gls (P00001;P00001-2)")
  expect_true(is_shown(app, "dataset-quantity"))
  expect_identical(app$get_value(input = "dataset-quantity"), "PG.Quantity")
  expect_match(app$get_text("#figure-messages"), "4 proteins (PG.Quantity) in 5 samples", fixed = TRUE)
  expect_match(app$get_text("#figure-messages"), "The report has 2 quantities", fixed = TRUE)

  app$set_inputs(`dataset-quantity` = "EG.TotalQuantity (Settings)")
  wait_for_figure_text(app, "Gls \u00b7 LMEGEESR/2+ (_LMEGEESR_)")
  expect_match(app$get_text("#figure-messages"), "6 precursors (EG.TotalQuantity (Settings)) in 5 samples", fixed = TRUE)
  app$set_inputs(`figure-feature` = "Vim \u00b7 LLEGEESR/3+")
  app$wait_for_js("document.querySelector('#figure-feature').parentElement.querySelector('.selectize-input .item').innerText.includes('LLEGEESR/3+')")
  expect_identical(shown_feature_label(app), "Vim \u00b7 LLEGEESR/3+ \u00b7 P00004")
  # "Feature names from" still works on precursors, keeping the one shown
  app$set_inputs(`dataset-feature_names` = "groups")
  wait_for_settings(app, function(s) identical(s$view$feature, "P00004 \u00b7 LLEGEESR/3+"))
})

test_that("a PTM report shows its sites first, and its proteins under Quantity (#40)", {
  app <- start_app()
  upload_fixtures(
    app, image = "image.png", rois = "rois.geojson", project = "project.qpproj",
    table = "spectronaut_ptm_report.tsv"
  )
  wait_for_figure_text(app, "Vim S72 (P00004)")
  expect_identical(app$get_value(input = "dataset-quantity"), "PTM.Quantity")
  expect_match(app$get_text("#figure-messages"), "Spectronaut PTM report: 4 sites (PTM.Quantity) in 3 samples", fixed = TRUE)
  expect_match(app$get_text("#figure-messages"), "Sites in the report: 3 Phospho (STY) and 1 Oxidation (M).", fixed = TRUE)
  app$set_inputs(`figure-feature` = "Vim S72 M2")
  app$wait_for_js("document.querySelector('#figure-feature').parentElement.querySelector('.selectize-input .item').innerText.includes('S72 M2')")
  expect_identical(shown_feature_label(app), "Vim S72 M2 \u00b7 P00004")

  app$set_inputs(`dataset-quantity` = "PG.Quantity")
  app$wait_for_js("document.getElementById('figure-messages').textContent.includes('2 proteins (PG.Quantity) in 3 samples')")
  wait_for_settings(app, function(s) identical(s$view$feature, "Vim"))
})

test_that("a report with one quantity does not show Quantity", {
  app <- start_app()
  upload_spectronaut(app)
  wait_for_figure_text(app, "Gls (P00001;P00001-2)")
  expect_false(is_shown(app, "dataset-quantity"))
  expect_true(is_shown(app, "dataset-feature_names"))
})

test_that("a new Quantity or Feature names from draws the figure once, never with no feature", {
  app <- start_app()
  upload_fixtures(
    app, image = "image.png", rois = "rois.geojson", project = "project.qpproj",
    table = "spectronaut_precursor_report.tsv"
  )
  wait_for_figure_text(app, "Gls (P00001;P00001-2)")
  app$wait_for_idle()

  # proteins to precursors: the field still has the protein's name for a moment
  before <- figure_renders(app)
  app$set_inputs(`dataset-quantity` = "EG.TotalQuantity (Settings)")
  wait_for_figure_text(app, "LMEGEESR")
  app$wait_for_idle()
  expect_identical(figure_features(app)[-seq_len(before)], "Gls \u00b7 LMEGEESR/2+ (_LMEGEESR_)")

  # a precursor picked, then its names from protein groups: the same one, renamed
  app$set_inputs(`figure-feature` = "Vim \u00b7 LLEGEESR/3+")
  wait_for_settings(app, function(s) identical(s$view$feature, "Vim \u00b7 LLEGEESR/3+"))
  app$wait_for_idle()
  before <- figure_renders(app)
  app$set_inputs(`dataset-feature_names` = "groups")
  wait_for_settings(app, function(s) identical(s$view$feature, "P00004 \u00b7 LLEGEESR/3+"))
  app$wait_for_idle()
  expect_identical(figure_features(app)[-seq_len(before)], "P00004 \u00b7 LLEGEESR/3+")

  # back to proteins
  before <- figure_renders(app)
  app$set_inputs(`dataset-quantity` = "PG.Quantity")
  wait_for_figure_text(app, "P00001")
  app$wait_for_idle()
  expect_identical(figure_features(app)[-seq_len(before)], "P00001")
})
