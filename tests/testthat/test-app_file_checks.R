# The checks on the uploaded files reach the user, in a headless browser,
# with the made-up files (or small variants made here). The size limits
# (stopped in the browser) are in test-app.R; each check's wording is
# tested with its function.

test_that("a cropped image gives a calm warning, and the ROIs are not drawn", {
  # the made-up image with its top quarter cut off, as if a region was selected
  image <- png::readPNG(test_path("fixtures", "image.png"))
  cropped <- withr::local_tempfile(fileext = ".png")
  png::writePNG(image[51:200, , ], cropped)

  app <- start_app()
  app$upload_file(`upload-image` = cropped)
  upload_fixtures(app, rois = "rois.geojson", project = "project.qpproj", table = "features.csv")
  app$wait_for_js("document.getElementById('figure-messages').innerText.includes('same shape')")
  messages <- app$get_text("#figure-messages")
  expect_match(messages, "Please check", fixed = TRUE)
  expect_match(messages, "The image may be cropped (e.g. only a selected region was exported)", fixed = TRUE)
  expect_no_match(messages, "Problem", fixed = TRUE)
  expect_identical(figure_roi_count(app), 0L)
})

test_that("ROIs that reach past the image edge give a warning", {
  app <- start_app()
  upload_fixtures(app, image = "image.png", rois = "rois.geojson", table = "features.csv")
  app$click("dataset-scale_by_hand")
  app$set_inputs(`dataset-downscale` = 15)
  app$wait_for_js("document.getElementById('figure-messages').innerText.includes('partly outside')")
  expect_match(
    app$get_text("#figure-messages"),
    "3 ROIs lie partly outside the image (roi_3, roi_5, roi_6). The image may be cropped, or the downsample factor may be wrong.",
    fixed = TRUE
  )
})

test_that("an image over the pixel limit is not loaded, with a message saying what to do", {
  app <- start_app(function() {
    library(roiprotbrowser)
    run_app(upload_limits = list(image_pixels = 10000))
  })
  upload_fixtures(app, image = "image.png")
  status <- app$get_text("#upload-image_status")
  expect_match(status, "pixels (0.04 million); the limit is 0.01 million", fixed = TRUE)
  expect_match(status, "Please export it again from QuPath with a downsample factor about 2", fixed = TRUE)
  expect_match(app$get_text("#figure-placeholder"), "appears here once the image", fixed = TRUE)
})

test_that("a JPEG image works, with a note that PNG is sharper", {
  app <- start_app()
  upload_fixtures(app, image = "image.jpg", rois = "rois.geojson", project = "project.qpproj", table = "features.csv")
  app$wait_for_js("document.querySelectorAll('#figure-figure svg [data-id]').length > 0")
  expect_match(
    app$get_text("#figure-messages"),
    "JPEG images work, but they can look blurred or blocky. For sharper figures, export the image from QuPath as PNG.",
    fixed = TRUE
  )
})
