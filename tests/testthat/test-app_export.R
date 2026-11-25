# The export in a headless browser, with the made-up files. No screenshots
# or recorded values are kept: each test checks the downloaded files and
# what the page shows.

test_that("the figure downloads as a PNG at the chosen dpi", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  app$set_inputs(`export-dpi` = 100)
  wait_for_export_settings(app, function(s) s$style$dpi == 100)
  s <- app$get_value(export = "export-export_settings")
  expect_identical(s$view$feature, "Vim")
  size <- export_size_px(s$style)
  expect_match(app$get_text("#export-size"), sprintf("at 100 dpi: %s x %s pixels", size[1], size[2]), fixed = TRUE)

  file <- app$get_download("export-download")
  expect_identical(basename(file), "Vim.png")
  expect_identical(dim(png::readPNG(file))[2:1], as.integer(size))
  # a note: the made-up image has fewer pixels than the figure could show
  expect_match(app$get_text("#export-messages"), "has 200 pixels across", fixed = TRUE)

  # another format
  app$set_inputs(`export-export_format` = "svg")
  expect_match(app$get_text("#export-size"), "Text and shapes stay sharp", fixed = TRUE)
  file <- app$get_download("export-download")
  expect_identical(basename(file), "Vim.svg")
  expect_match(paste(readLines(file, encoding = "UTF-8"), collapse = "\n"), ">Vim</text>", fixed = TRUE)
})

test_that("the marker is in the downloaded figure and in each figure of the zip (#39)", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  open_section(app, "Marker (a second feature)")
  app$set_inputs(`figure-marker_feature` = "Gls")
  app$set_inputs(`export-export_format` = "svg", `export-batch_features` = c("Vim", "Actb"))
  wait_for_export_settings(app, function(s) {
    identical(s$view$marker_feature, "Gls") && s$style$export_format == "svg" && length(s$batch$features) == 2
  })
  # Gls has a value for 4 ROIs: a marker and its outline each
  circles <- function(file) {
    svg <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    length(regmatches(svg, gregexpr("<circle ", svg))[[1]])
  }
  expect_identical(circles(app$get_download("export-download")), 8L)
  zip_file <- app$get_download("export-download_zip")
  folder <- withr::local_tempdir()
  zip::unzip(zip_file, exdir = folder)
  for (name in c("Vim.svg", "Actb.svg")) expect_identical(circles(file.path(folder, name)), 8L, label = name)
})

test_that("several features download as one zip, one file each", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`export-dpi` = 72)
  app$set_inputs(`export-batch_features` = c("Vim", "Grade"))
  wait_for_export_settings(app, function(s) identical(s$batch$features, c("Vim", "Grade")) && s$style$dpi == 72)

  file <- app$get_download("export-download_zip")
  expect_identical(basename(file), "figures.zip")
  expect_identical(zip::zip_list(file)$filename, c("Vim.png", "Grade.png"))
  folder <- withr::local_tempdir()
  zip::unzip(file, exdir = folder)
  size <- export_size_px(app$get_value(export = "export-export_settings")$style)
  for (name in c("Vim.png", "Grade.png")) {
    expect_identical(dim(png::readPNG(file.path(folder, name)))[2:1], as.integer(size))
  }
})

test_that("the file and zip names are filled in, can be typed, and follow the feature", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  app$wait_for_js("document.getElementById('export-file_name').value === 'Vim'")
  expect_identical(app$get_value(input = "export-zip_name"), "figures")
  expect_match(app$get_text("label[for='export-file_name']"), "(.png is added)", fixed = TRUE)

  # a typed name, with the ending of the format
  app$set_inputs(`export-file_name` = "slide 5 Vim", `export-export_format` = "svg")
  wait_for_export(app, "export-file_names", function(n) identical(n$figure, "slide_5_Vim.svg"), 30, "the file names")
  app$wait_for_js("document.querySelector(\"label[for='export-file_name']\").innerText.includes('.svg')")
  file <- app$get_download("export-download")
  expect_identical(basename(file), "slide_5_Vim.svg")

  # a style change keeps the typed name; another feature fills in its name
  app$set_inputs(`figure-roi_opacity` = 0.5)
  wait_for_export_settings(app, function(s) s$style$roi_opacity == 0.5)
  expect_identical(app$get_value(input = "export-file_name"), "slide 5 Vim")
  app$set_inputs(`figure-feature` = "Grade")
  app$wait_for_js("document.getElementById('export-file_name').value === 'Grade'")

  # an emptied name goes back to the feature's name
  app$set_inputs(`export-file_name` = "")
  wait_for_export(app, "export-file_names", function(n) identical(n$figure, "Grade.svg"), 30, "the file names")

  # the zip's name; the files inside keep the features' names
  app$set_inputs(`export-export_format` = "png", `export-dpi` = 72)
  app$set_inputs(`export-batch_features` = c("Vim", "Grade"), `export-zip_name` = "slide5.zip")
  wait_for_export(app, "export-file_names", function(n) identical(n$zip, "slide5.zip"), 30, "the file names")
  wait_for_export_settings(app, function(s) identical(s$batch$features, c("Vim", "Grade")) && s$style$dpi == 72)
  file <- app$get_download("export-download_zip")
  expect_identical(basename(file), "slide5.zip")
  expect_identical(zip::zip_list(file)$filename, c("Vim.png", "Grade.png"))
})

test_that("a dpi that cannot be used keeps the default, with a problem", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`export-dpi` = 5)
  app$wait_for_js("document.getElementById('export-messages').innerText.includes('dpi')")
  expect_match(app$get_text("#export-messages"), "The dpi must be a whole number from 50 to 2,400", fixed = TRUE)
  expect_identical(app$get_value(export = "export-export_settings")$style$dpi, 300)
  expect_match(app$get_text("#export-size"), "at 300 dpi", fixed = TRUE)
})

test_that("the image opacity looks the same on screen and in the export", {
  # a one-color image, so the color can be read anywhere on the image
  image <- withr::local_tempfile(fileext = ".png")
  pixels <- array(0, dim = c(200, 200, 3))
  pixels[, , 1] <- 200 / 255
  pixels[, , 2] <- 60 / 255
  pixels[, , 3] <- 20 / 255
  png::writePNG(pixels, image)

  app <- start_app()
  upload_fixtures(app, rois = "rois.geojson", project = "project.qpproj", table = "features.csv")
  app$upload_file(`upload-image` = image)
  app$wait_for_idle()
  # the ROIs see-through, so only the image shows; a blue background
  app$set_inputs(`figure-roi_opacity` = 0, `figure-background_color` = "#0000FF", `export-dpi` = 100)
  app$set_inputs(`figure-image_opacity` = 0.4)
  expect_identical(figure_image_opacity(app), "0.4")
  wait_for_export_settings(app, function(s) {
    s$style$image_opacity == 0.4 && s$style$background_color == "#0000FF" && s$style$dpi == 100
  })
  expected <- 0.4 * c(200, 60, 20) + 0.6 * c(0, 0, 255)

  # on screen: the browser's color in the middle of the image
  middle <- app$get_js(
    "const b = document.querySelector('#figure-figure svg image').getBoundingClientRect(); [b.x + b.width / 2, b.y + b.height / 2]"
  )
  shot <- app$get_chromote_session()$Page$captureScreenshot(
    format = "png", clip = list(x = middle[[1]], y = middle[[2]], width = 1, height = 1, scale = 1)
  )
  screen <- round(png::readPNG(jsonlite::base64_dec(shot$data))[1, 1, 1:3] * 255)

  # in the export: the most common color, the image's
  file <- app$get_download("export-download")
  exported <- round(png::readPNG(file) * 255)
  colors <- table(paste(exported[, , 1], exported[, , 2], exported[, , 3]))
  export <- as.numeric(strsplit(names(which.max(colors)), " ")[[1]])

  expect_lte(max(abs(screen - expected)), 2)
  expect_lte(max(abs(export - expected)), 1)
  expect_lte(max(abs(screen - export)), 2)
})

test_that("a download button shows that its file is on its way and cannot be clicked twice", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`export-dpi` = 72)
  wait_for_export_settings(app, function(s) s$style$dpi == 72)
  app$wait_for_js("!document.getElementById('export-download').classList.contains('disabled')")

  # Click twice, as a user does. A listener of the test's own stops the
  # browser's download and counts the clicks that get through; the file is
  # then fetched as the browser would.
  click_twice <- function(id) {
    app$run_js(sprintf("
      window.roiprotClicks = 0;
      var link = document.getElementById('%s');
      link.addEventListener('click', function (e) { window.roiprotClicks++; e.preventDefault(); });
      link.click();
      link.click();
    ", id))
  }
  busy <- function(id) app$get_js(sprintf("document.getElementById('%s').classList.contains('roiprot-busy')", id))
  busy_text <- function(id) trimws(app$get_text(sprintf("#%s_busy", id)))
  fetch_and_wait <- function(id) {
    app$run_js(sprintf("fetch(document.getElementById('%s').href)", id))
    app$wait_for_js(sprintf("!document.getElementById('%s').classList.contains('roiprot-busy')", id))
  }

  click_twice("export-download")
  expect_true(busy("export-download"))
  expect_identical(app$get_js("window.roiprotClicks"), 1L)
  expect_identical(busy_text("export-download"), text_download_busy_figure())
  fetch_and_wait("export-download")
  expect_identical(busy_text("export-download"), "")

  # a file that cannot be made: the button works again, with the problem
  app$set_inputs(`export-dpi` = 2400)
  wait_for_export_settings(app, function(s) s$style$dpi == 2400)
  click_twice("export-download")
  expect_true(busy("export-download"))
  fetch_and_wait("export-download")
  expect_identical(busy_text("export-download"), "")
  app$wait_for_js("document.getElementById('export-messages').innerText.includes('million')")
  expect_match(app$get_text("#export-messages"), "Please choose a lower dpi", fixed = TRUE)

  # "Save" too
  click_twice("save-save")
  expect_true(busy("save-save"))
  expect_identical(busy_text("save-save"), text_download_busy_save())
  fetch_and_wait("save-save")
  expect_identical(busy_text("save-save"), "")
})
