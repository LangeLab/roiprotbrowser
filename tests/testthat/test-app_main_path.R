# The v1 run-through: the main path from start to end, as a user goes it,
# in a headless browser with the made-up files. Each part has its own,
# more detailed tests; this one checks that they work one after another.

test_that("main path: help, upload, pick a feature, change the style, export, save, reopen", {
  app <- start_app()
  expect_false(wait_for_unsaved(app, FALSE))

  # a first look at the help, then back to the figure
  app$click("open_help")
  app$wait_for_js("document.querySelector('.roiprot-help').offsetParent !== null")
  app$set_inputs(page = "figure")

  # upload: the figure appears with every ROI that has a table row
  upload_all_fixtures(app)
  app$wait_for_js("document.querySelectorAll('#figure-figure svg [data-id]').length > 0")
  expect_identical(app$get_value(input = "figure-feature"), "Gls")
  expect_match(app$get_text("#figure-messages"), "ROI ID taken from", fixed = TRUE)
  expect_false(app$get_js("window.roiprotUnsavedWork"))

  # pick a feature, change the style, labels, crop, size and export settings
  saved <- change_everything(app)
  expect_identical(saved$view$feature, "Vim")
  wait_for_figure_text(app, "Tumor A")
  expect_true(wait_for_unsaved(app, TRUE))

  # export: the figure as TIFF (the format chosen), and two features as a zip
  figure <- app$get_download("export-download")
  expect_identical(basename(figure), "Vim.tif")
  expect_identical(readBin(figure, "raw", 4), as.raw(c(0x49, 0x49, 0x2a, 0x00)))
  zip_file <- app$get_download("export-download_zip")
  expect_setequal(zip::zip_list(zip_file)$filename, c("Vim.tif", "Grade.tif"))
  expect_no_match(app$get_text("#export-messages"), "Problem", fixed = TRUE)
  expect_true(app$get_js("window.roiprotUnsavedWork"))

  # save everything: the work counts as saved
  app$set_inputs(`save-type` = "everything")
  work <- app$get_download("save-save")
  expect_false(wait_for_unsaved(app, FALSE))
  app$stop()

  # reopen in a new session from the zip alone: the same work, nothing to warn about
  app <- start_app()
  app$upload_file(`save-open` = work)
  wait_for_export_settings(app, function(s) identical(s, saved))
  expect_match(app$get_text("#figure-messages"), "Your saved work is back", fixed = TRUE)
  wait_for_figure_text(app, "Tumor A")
  expect_gt(figure_roi_count(app), 0)
  app$wait_for_idle()
  expect_false(app$get_js("window.roiprotUnsavedWork"))

  # the same figure comes out of the export again
  again <- app$get_download("export-download")
  expect_identical(basename(again), "Vim.tif")
  expect_identical(unname(tools::md5sum(again)), unname(tools::md5sum(figure)))
  expect_app_state_back(app)
})
