# Saving and reopening work in a headless browser, with the made-up files.
# No screenshots or recorded values are kept: each test saves work in one
# session, opens it in a new one, and checks what the page shows.

test_that("settings saved in one session come back in a new one, with the files uploaded after", {
  app <- start_app()
  upload_all_fixtures(app)
  saved <- change_everything(app)
  file <- app$get_download("save-save")
  expect_match(basename(file), "^roiprot-settings-\\d{4}-\\d{2}-\\d{2}\\.json$")
  app$stop()

  app <- start_app()
  app$upload_file(`save-open` = file)
  expect_match(app$get_text("#save-open_status"), "Please upload the files it was saved with", fixed = TRUE)
  for (name in c("image.png", "rois.geojson", "project.qpproj", "features.csv")) {
    expect_match(app$get_text("#save-open_status"), name, fixed = TRUE)
  }
  upload_all_fixtures(app)
  wait_for_export_settings(app, function(s) identical(s, saved))
  expect_match(app$get_text("#figure-messages"), "Your saved work is back", fixed = TRUE)
  expect_identical(app$get_text("#save-open_status"), "")
  expect_identical(app$get_value(input = "figure-feature"), "Vim")
  wait_for_figure_text(app, "Tumor A")
  expect_identical(app$get_value(input = "figure-color_min"), 0L)
  expect_app_state_back(app)
})

test_that("everything comes back in a new session from the zip alone", {
  app <- start_app()
  upload_all_fixtures(app)
  saved <- change_everything(app)
  app$set_inputs(`save-type` = "everything")
  file <- app$get_download("save-save")
  expect_match(basename(file), "^roiprot-work-\\d{4}-\\d{2}-\\d{2}\\.zip$")
  expect_setequal(zip::zip_list(file)$filename, c("settings.json", "image.png", "rois.geojson", "table.csv"))
  app$stop()

  app <- start_app()
  app$upload_file(`save-open` = file)
  wait_for_export_settings(app, function(s) identical(s, saved))
  expect_match(app$get_text("#figure-messages"), "Your saved work is back", fixed = TRUE)
  expect_gt(figure_roi_count(app), 0)
  for (field in c("image", "rois", "project", "table")) {
    expect_match(app$get_text(sprintf("#upload-%s_status", field)), "From your saved work", fixed = TRUE)
  }
  # the four files are in: their "You'll need" lines on "How to use" are ticked
  expect_identical(app$get_js("document.querySelectorAll('.roiprot-guide .roiprot-check li.roiprot-done').length"), 4L)
  # nothing changed since it was saved: no warning before closing the tab
  app$wait_for_idle()
  expect_false(app$get_js("window.roiprotUnsavedWork"))
  expect_app_state_back(app)

  # saved again from this session: the same files and settings
  app$set_inputs(`save-type` = "everything")
  again <- app$get_download("save-save")
  data_files <- function(zip_file) {
    entries <- zip::zip_list(zip_file)
    entries <- entries[entries$filename != "settings.json", ]
    sort(paste(entries$filename, entries$crc32))
  }
  expect_identical(data_files(again), data_files(file))
})

test_that("the marker and the units come back with saved work; work saved without them takes them away (#39, #42)", {
  markers <- function(app) app$get_js("document.querySelectorAll('#figure-figure svg [data-id]').length")
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  open_section(app, "Second feature")
  # saved first without a marker, for later
  wait_for_settings(app, function(s) identical(s$view$feature, "Vim"))
  # (named apart from the next one: the browser's file field takes no
  # second file of the same name)
  without <- file.path(withr::local_tempdir(), "without-marker.json")
  file.copy(app$get_download("save-save"), without)
  app$set_inputs(`figure-marker_feature` = "Gls")
  app$set_inputs(`figure-marker_shape` = "square", `figure-marker_size_pt` = 9)
  # the units too (#42)
  app$set_inputs(`figure-unit` = "log2 intensity", `figure-marker_unit` = "log2 ratio")
  wait_for_settings(app, function(s) {
    identical(s$view$marker_feature, "Gls") && s$style$marker_shape == "square" && s$style$marker_size_pt == 9 &&
      identical(s$view$unit, "log2 intensity") && identical(s$view$marker_unit, "log2 ratio")
  })
  saved <- app$get_value(export = "export-export_settings")
  with <- app$get_download("save-save")
  app$stop()

  app <- start_app()
  app$upload_file(`save-open` = with)
  upload_all_fixtures(app)
  wait_for_export_settings(app, function(s) identical(s, saved))
  expect_match(app$get_text("#figure-messages"), "Your saved work is back", fixed = TRUE)
  expect_identical(app$get_value(input = "figure-marker_feature"), "Gls")
  expect_identical(app$get_value(input = "figure-marker_shape"), "square")
  expect_identical(app$get_value(input = "figure-unit"), "log2 intensity")
  expect_identical(app$get_value(input = "figure-marker_unit"), "log2 ratio")
  # the figure has them: 4 ROIs with a Gls value, a square and its outline each
  app$wait_for_js("document.querySelectorAll('#figure-figure svg polygon[data-id]').length === 8")
  wait_for_figure_text(app, "log2 ratio")
  n <- markers(app)

  # the work saved without a marker (and without units) takes them away
  app$upload_file(`save-open` = without)
  wait_for_settings(app, function(s) is.na(s$view$marker_feature %||% NA) && is.na(s$view$unit %||% NA))
  app$wait_for_js(sprintf("document.querySelectorAll('#figure-figure svg [data-id]').length === %d", n - 8L))
  expect_identical(app$get_value(input = "figure-marker_feature"), "")
  expect_identical(app$get_value(input = "figure-unit"), "")
  expect_identical(app$get_value(input = "figure-marker_unit"), "")
})

test_that("a style file changes only the look", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-number_palette` = "magma", `figure-font` = "Liberation Serif", `figure-width_mm` = 120)
  app$set_inputs(`figure-label_font_size_pt` = 9, `figure-labels_show` = "id")
  # the legend's sizes are looks too (#44)
  app$set_inputs(`figure-legend_bar_length_mm` = 40, `figure-legend_text_size_pt` = 6)
  wait_for_settings(app, function(s) {
    s$style$width_mm == 120 && s$labels$font_size_pt == 9 && isTRUE(s$style$legend_bar_length_mm == 40) &&
      isTRUE(s$style$legend_text_size_pt == 6)
  })
  app$set_inputs(`save-type` = "style")
  file <- app$get_download("save-save")
  expect_match(basename(file), "^roiprot-style-")
  app$stop()

  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Actb")
  app$upload_file(`save-open` = file)
  wait_for_settings(app, function(s) {
    s$style$number_palette == "magma" && s$style$font == "Liberation Serif" && s$style$width_mm == 120 &&
      s$labels$font_size_pt == 9 && isTRUE(s$style$legend_bar_length_mm == 40)
  })
  expect_match(app$get_text("#save-open_status"), "The style is applied", fixed = TRUE)
  s <- app$get_value(export = "figure-settings")
  expect_identical(s$view$feature, "Actb")
  expect_identical(s$labels$show, "none")
  expect_equal(s$style$legend_text_size_pt, 6)
  expect_equal(app$get_value(input = "figure-legend_bar_length_mm"), 40)
  expect_true(is.na(s$style$legend_title_size_pt %||% NA))
})

test_that("a changed table gives a warning, and what does not fit is listed", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  wait_for_settings(app, function(s) identical(s$view$feature, "Vim"))
  file <- app$get_download("save-save")
  app$stop()

  # a new version of the table, without Vim, under the same name
  table <- utils::read.csv(test_path("fixtures", "features.csv"), check.names = FALSE)
  table$Vim <- NULL
  folder <- withr::local_tempdir()
  utils::write.csv(table, file.path(folder, "features.csv"), row.names = FALSE, na = "")

  app <- start_app()
  app$upload_file(`save-open` = file)
  upload_fixtures(app, image = "image.png", rois = "rois.geojson", project = "project.qpproj")
  app$upload_file(`upload-table` = file.path(folder, "features.csv"))
  app$wait_for_js("document.getElementById('figure-messages').innerText.includes('Not put back')")
  messages <- app$get_text("#figure-messages")
  expect_match(messages, "the feature data \"features.csv\" has changed", fixed = TRUE)
  expect_match(messages, "the feature shown (\"Vim\")", fixed = TRUE)
  expect_identical(app$get_value(input = "figure-feature"), "Gls")
})

test_that("a file that is not saved work gives a calm problem next to the field", {
  app <- start_app(function() {
    library(roiprotbrowser)
    run_app(upload_limits = list(saved_mb = 0.0001))
  })
  app$upload_file(`save-open` = test_path("fixtures", "rois.geojson"), wait_ = FALSE)
  app$wait_for_js("document.getElementById('save-open_status').innerText.includes('limit')")
  expect_match(
    app$get_text("#save-open_status"),
    "This saved work is 1 MB; the limit is 0.0001 MB. Please open the settings-only file instead",
    fixed = TRUE
  )
  expect_null(app$get_value(input = "save-open"))
  app$stop()

  app <- start_app()
  app$upload_file(`save-open` = test_path("fixtures", "features.csv"))
  expect_match(app$get_text("#save-open_status"), "Problem", fixed = TRUE)
  expect_match(app$get_text("#save-open_status"), "not saved work from the ROI Protein Browser", fixed = TRUE)
})

test_that("the warning before closing the tab is on after a change and off after saving", {
  app <- start_app()
  expect_false(wait_for_unsaved(app, FALSE))
  # files alone are not unsaved work: they are still on the user's computer
  upload_all_fixtures(app)
  expect_false(app$get_js("window.roiprotUnsavedWork"))

  app$set_inputs(`figure-number_palette` = "magma")
  expect_true(wait_for_unsaved(app, TRUE))
  # a style file does not keep the work with the data
  app$set_inputs(`save-type` = "style")
  app$get_download("save-save")
  app$wait_for_idle()
  expect_true(app$get_js("window.roiprotUnsavedWork"))
  app$set_inputs(`save-type` = "settings")
  file <- app$get_download("save-save")
  expect_false(wait_for_unsaved(app, FALSE))

  # changed, then changed back to what was saved
  app$set_inputs(`figure-feature` = "Vim")
  expect_true(wait_for_unsaved(app, TRUE))
  app$set_inputs(`figure-feature` = "Gls")
  expect_false(wait_for_unsaved(app, FALSE))
  app$stop()

  # work opened again, with nothing changed since: no warning
  app <- start_app()
  app$upload_file(`save-open` = file)
  upload_all_fixtures(app)
  wait_for_settings(app, function(s) s$style$number_palette == "magma")
  app$wait_for_idle()
  expect_false(app$get_js("window.roiprotUnsavedWork"))
  expect_false(app$get_value(export = "save-unsaved"))
  app$set_inputs(`figure-roi_opacity` = 0.5)
  expect_true(wait_for_unsaved(app, TRUE))
})
