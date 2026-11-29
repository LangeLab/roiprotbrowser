# SpatialData input (#20): the switch above the upload fields, the one
# field, the image choice, the pixel size, and saved work with the file.

test_that("the switch shows the SpatialData field, and a SpatialData file makes the figure", {
  app <- start_app()
  # QuPath files first: their fields, not the SpatialData one
  expect_identical(app$get_value(input = "upload-source"), "qupath")
  expect_true(is_shown(app, "upload-image"))
  expect_false(is_shown(app, "upload-spatialdata"))

  app$set_inputs(`upload-source` = "spatialdata")
  expect_true(is_shown(app, "upload-spatialdata"))
  expect_false(is_shown(app, "upload-image"))
  expect_false(is_shown(app, "upload-table"))
  expect_match(app$get_text("#figure-messages"), "Upload the SpatialData file", fixed = TRUE)

  app$upload_file(`upload-spatialdata` = sd_fixture())
  app$wait_for_js("document.querySelectorAll('#figure-figure svg [data-id]').length > 0")
  expect_identical(figure_roi_count(app), 6L)
  expect_identical(app$get_value(input = "figure-feature"), "Gls")
  messages <- app$get_text("#figure-messages")
  expect_match(messages, "ROI ID from the SpatialData file: 5 of 6 ROIs", fixed = TRUE)
  expect_match(messages, "does not give the pixel size", fixed = TRUE)
  # the ROI ID comes from the file: no choice shown; no QuPath image picker
  expect_false(is_shown(app, "dataset-id_source"))
  expect_false(is_shown(app, "dataset-image_name"))

  # the pixel size can be typed (no downsample factor): the scale bar's message
  expect_match(app$get_text("#dataset-scale_by_hand"), "Type the pixel size", fixed = TRUE)
  app$click("dataset-scale_by_hand")
  expect_true(is_shown(app, "dataset-pixel_size_um"))
  expect_false(is_shown(app, "dataset-downscale"))
  app$set_inputs(`dataset-pixel_size_um` = 1.125)
  app$wait_for_js("document.getElementById('figure-messages').innerText.includes('pixel size typed by hand')")
  expect_match(app$get_text("#figure-messages"), "one image pixel is 1.12 µm", fixed = TRUE)

  # back to QuPath files: their fields, and no figure until they are in
  app$set_inputs(`upload-source` = "qupath")
  app$wait_for_js("document.getElementById('figure-messages').innerText.includes('Upload the image and the ROI file')")
  expect_true(is_shown(app, "upload-image"))
})

test_that("another image of a SpatialData file can be chosen", {
  app <- start_app()
  app$set_inputs(`upload-source` = "spatialdata")
  app$upload_file(`upload-spatialdata` = sd_fixture("spatialdata_variants"))
  app$wait_for_js("document.querySelectorAll('#figure-figure svg [data-id]').length > 0")
  messages <- app$get_text("#figure-messages")
  expect_match(messages, "Showing \"fluo\"; another can be chosen", fixed = TRUE)
  expect_match(messages, "the first (DAPI) is shown in grey", fixed = TRUE)
  expect_match(messages, "one image pixel is 4.5 µm", fixed = TRUE)

  expect_true(is_shown(app, "dataset-image_name"))
  expect_match(app$get_text("#dataset-image_name-label"), "Image in the SpatialData file", fixed = TRUE)
  expect_identical(app$get_value(input = "dataset-image_name"), "fluo")
  app$set_inputs(`dataset-image_name` = "overview")
  app$wait_for_js("document.getElementById('figure-messages').innerText.includes('one image pixel is 9 µm')")
  expect_no_match(app$get_text("#figure-messages"), "outside the image", fixed = TRUE)
  expect_equal(figure_image_size(app), c(100, 100))
})

test_that("Everything saves the SpatialData file, and opens again with it", {
  app <- start_app()
  app$set_inputs(`upload-source` = "spatialdata")
  app$upload_file(`upload-spatialdata` = sd_fixture("spatialdata_variants"))
  app$wait_for_js("document.querySelectorAll('#figure-figure svg [data-id]').length > 0")
  app$set_inputs(`dataset-image_name` = "overview")
  app$wait_for_js("document.getElementById('figure-messages').innerText.includes('one image pixel is 9 µm')")
  redraw_figure(app, `figure-feature` = "Vim")
  # the color range's help says the range (open sections are saved too)
  open_section(app, "Colors")
  app$set_inputs(`dataset-log2` = TRUE)
  app$set_inputs(`dataset-pseudo_count` = 0.5)
  app$wait_for_js("document.getElementById('figure-color_range_help').innerText.includes('1.379 to 2.585')")

  app$set_inputs(`save-type` = "everything")
  work <- app$get_download("save-save")
  expect_setequal(zip::zip_list(work)$filename, c("settings.json", "spatialdata.zarr.zip"))
  app$stop()

  # a new session starts with QuPath files; the zip turns the switch
  app <- start_app()
  app$upload_file(`save-open` = work)
  app$wait_for_js("document.getElementById('figure-messages').innerText.includes('Your saved work is back')")
  expect_identical(app$get_value(input = "upload-source"), "spatialdata")
  expect_identical(app$get_value(input = "figure-feature"), "Vim")
  expect_identical(app$get_value(input = "dataset-image_name"), "overview")
  expect_match(app$get_text("#figure-messages"), "one image pixel is 9 µm", fixed = TRUE)
  # log2 with its pseudo count
  expect_true(app$get_value(input = "dataset-log2"))
  expect_equal(app$get_value(input = "dataset-pseudo_count"), 0.5)
  app$wait_for_js("document.getElementById('figure-color_range_help').innerText.includes('1.379 to 2.585')")
})

test_that("a SpatialData file's values can be shown as log2, with a pseudo count", {
  app <- start_app()
  app$set_inputs(`upload-source` = "spatialdata")
  app$upload_file(`upload-spatialdata` = sd_fixture("spatialdata_variants"))
  app$wait_for_js("document.querySelectorAll('#figure-figure svg [data-id]').length > 0")
  # the box, unticked; the pseudo count only once it is ticked
  expect_true(is_shown(app, "dataset-log2"))
  expect_false(app$get_value(input = "dataset-log2"))
  expect_false(is_shown(app, "dataset-pseudo_count"))
  expect_false(is_shown(app, "dataset-feature_names"))
  # the color range's help says the range
  open_section(app, "Colors")
  app$wait_for_js("document.getElementById('figure-color_range_help').innerText.includes('8.1 to 15')")

  # Gls 8.1 to 15: log2(value + 1)
  app$set_inputs(`dataset-log2` = TRUE)
  expect_true(is_shown(app, "dataset-pseudo_count"))
  expect_equal(app$get_value(input = "dataset-pseudo_count"), 1)
  app$wait_for_js("document.getElementById('figure-color_range_help').innerText.includes('3.186 to 4')")
  # another pseudo count: log2(value + 0.5)
  app$set_inputs(`dataset-pseudo_count` = 0.5)
  app$wait_for_js("document.getElementById('figure-color_range_help').innerText.includes('3.104 to 3.954')")

  # unticked: the values as they are again
  app$set_inputs(`dataset-log2` = FALSE)
  app$wait_for_js("document.getElementById('figure-color_range_help').innerText.includes('8.1 to 15')")
  expect_false(is_shown(app, "dataset-pseudo_count"))
})
