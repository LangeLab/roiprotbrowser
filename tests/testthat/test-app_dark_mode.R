# The light/dark switch in a headless browser, with the made-up files. The
# figure and the export keep their own colors in both modes.

test_that("the app opens dark, and the switch goes to light and back", {
  app <- start_app()
  expect_identical(page_mode(app), "dark")
  expect_identical(app$get_value(input = "dark_mode"), "dark")

  click_dark_mode(app, "light")
  expect_identical(page_mode(app), "light")
  click_dark_mode(app, "dark")
  expect_identical(page_mode(app), "dark")
})

test_that("the figure and the exported file are the same in light and dark", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  wait_for_figure_text(app, "Vim")
  app$set_inputs(`export-dpi` = 100)
  wait_for_export_settings(app, function(s) s$style$dpi == 100)
  figure_dark <- app$get_html("#figure-figure")
  renders <- figure_renders(app)
  png_dark <- readBin(app$get_download("export-download"), "raw", 1e7)

  click_dark_mode(app, "light")
  # the switch does not draw the figure again
  app$wait_for_idle()
  expect_identical(figure_renders(app), renders)
  expect_identical(app$get_html("#figure-figure"), figure_dark)
  png_light <- readBin(app$get_download("export-download"), "raw", 1e7)
  expect_identical(png_light, png_dark)
})

test_that("the upload bar and the glow over a file input are purple in both modes", {
  app <- start_app()
  upload_fixtures(app, image = "image.png")
  # the glow Shiny gives the input a file is held over (a drag cannot be
  # made in the headless browser)
  app$run_js("document.querySelector('#upload-rois').closest('.input-group').classList.add('shiny-file-input-over')")
  bar <- "getComputedStyle(document.querySelector('#upload-image_progress .progress-bar')).backgroundColor"
  glow <- "getComputedStyle(document.querySelector('#upload-rois').closest('.input-group')).boxShadow"
  purple <- "rgb(116, 20, 156)"
  for (mode in c("dark", "light")) {
    if (mode == "light") click_dark_mode(app, "light")
    expect_identical(app$get_js(bar), purple)
    # Shiny's own glow is green: rgba(76, 174, 76, 0.6)
    expect_no_match(app$get_js(glow), "76, 174, 76")
    expect_match(app$get_js(glow), "0px 0px 8px")
  }
})
