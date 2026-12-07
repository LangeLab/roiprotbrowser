# The app in a headless browser, with the made-up files. No screenshots or
# recorded values are kept: each test checks what the page shows.

test_that("the four files give a figure with the image by link, sent once", {
  app <- start_app()
  app$wait_for_js("document.getElementById('figure-placeholder').innerText.includes('once the image')")
  upload_all_fixtures(app)

  # what the app found, with its choices in the drop-downs
  expect_match(app$get_text("#figure-messages"), "ROI ID taken from annotation name", fixed = TRUE)
  expect_identical(app$get_value(input = "dataset-id_source"), "name")
  expect_identical(app$get_value(input = "dataset-id_column"), "ROI")
  expect_false(is_shown(app, "dataset-downscale"))
  # the ROI file came first, but the app shows the table's first feature
  expect_identical(app$get_value(input = "figure-feature"), "Gls")

  app$set_inputs(`figure-feature` = "Vim")
  href <- figure_image_href(app)
  expect_match(href, "^session/[0-9a-f]+/dataobj/figure-screen_image\\?")
  expect_true(app$get_value(export = "figure-image_by_link"))
  expect_identical(figure_roi_count(app), 6L)
  expect_match(app$get_text("#figure-figure"), "Vim")
  expect_identical(hover_roi(app, "roi_1"), "roi_1<br>Vim: 3.2")

  # a feature change sends only the ROIs and the legend
  app$set_inputs(`figure-feature` = "Actb")
  expect_match(app$get_text("#figure-figure"), "Actb")
  expect_identical(figure_image_href(app), href)
  expect_identical(app$get_value(export = "figure-image_links"), 1L)
  expect_identical(image_downloads(app), 1L)

  # a new screen size makes a new copy and link, once
  app$set_inputs(`figure-screen_px` = "1000")
  expect_false(identical(figure_image_href(app), href))
  expect_identical(app$get_value(export = "figure-image_links"), 2L)
  expect_identical(image_downloads(app), 2L)
})

test_that("the figure's toolbar has zoom and full screen, but no \"save as PNG\"", {
  app <- start_app()
  upload_all_fixtures(app)
  buttons <- unlist(app$get_js("Array.from(document.querySelectorAll('#figure-figure .ggiraph-toolbar-icon')).map(b => b.className)"))
  expect_true(any(grepl("zoom_onoff", buttons)))
  expect_true(any(grepl("fullscreen", buttons)))
  expect_false(any(grepl("saveaspng", buttons)))
})

test_that("Max makes the screen copy from every pixel of the image", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-screen_px` = "max")
  expect_equal(figure_image_size(app), c(200, 200))
  expect_identical(app$get_value(export = "figure-image_links"), 2L)
})

test_that("the browser uses the shipped fonts", {
  app <- start_app()
  upload_all_fixtures(app)
  app$wait_for_js("Array.from(document.fonts).some(f => f.family.replace(/\"/g, '') === 'Liberation Sans' && f.status === 'loaded')")
  fonts <- app$get_js("performance.getEntriesByType('resource').filter(e => e.name.includes('Liberation')).map(e => e.name)")
  expect_gt(length(fonts), 0)
  expect_true(all(grepl("/roiprotbrowser-fonts-[^/]+/Liberation", unlist(fonts))))
})

test_that("the ROI ID can be chosen by hand", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`dataset-id_source` = "class")
  expect_match(app$get_text("#figure-messages"), "ROI ID set by hand: taken from annotation class", fixed = TRUE)
  expect_identical(app$get_value(input = "dataset-id_source"), "class")
})

test_that("a table column chosen by hand is kept, even when few ROIs match it", {
  app <- start_app()
  upload_all_fixtures(app)
  expect_identical(app$get_value(input = "dataset-id_column"), "ROI")

  # no ROI ID is in "Grade": the app keeps the choice and says so, instead
  # of asking again and emptying the field
  app$wait_for_js("(() => { const s = $('#dataset-id_column')[0].selectize; return !!s && 'Grade' in s.options; })()")
  app$set_inputs(`dataset-id_column` = "Grade")
  app$wait_for_js("document.getElementById('figure-messages').innerText.includes('None of the ROI IDs match')")
  app$wait_for_idle()
  expect_identical(app$get_value(input = "dataset-id_column"), "Grade")
  expect_identical(app$get_value(input = "dataset-id_source"), "name")
  expect_match(app$get_text("#figure-messages"), "ROI ID set by hand: taken from annotation name", fixed = TRUE)
})

scale_link_shown <- function(app) {
  app$get_js("document.getElementById('dataset-scale_by_hand').offsetParent !== null")
}
scale_arrow_open <- function(app) {
  app$get_js("document.querySelector('#dataset-scale_by_hand .roiprot-scale-arrow').classList.contains('is-open')")
}

test_that("the scale fields open under the project file's field, from a link", {
  app <- start_app()
  app$wait_for_value(output = "dataset-show_scale_link")
  # closed at first, so all the file fields fit on the screen
  expect_true(scale_link_shown(app))
  expect_false(is_shown(app, "dataset-downscale"))
  expect_false(is_shown(app, "dataset-pixel_size_um"))
  ids <- app$get_js(paste0(
    "Array.from(document.querySelectorAll('#upload-project, #dataset-scale_by_hand, #dataset-downscale, ",
    "#dataset-pixel_size_um, #upload-table')).map(e => e.id)"
  ))
  expect_identical(
    unlist(ids),
    c("upload-project", "dataset-scale_by_hand", "dataset-downscale", "dataset-pixel_size_um", "upload-table")
  )

  expect_false(scale_arrow_open(app))

  # the link opens the fields and closes them again
  app$click("dataset-scale_by_hand")
  app$wait_for_js("document.getElementById('dataset-downscale').offsetParent !== null")
  expect_true(is_shown(app, "dataset-pixel_size_um"))
  expect_true(scale_link_shown(app))
  expect_true(scale_arrow_open(app))
  expect_match(
    app$get_js("document.getElementById('dataset-downscale').closest('.roiprot-upload').innerText"),
    "Needed when there is no QuPath project file", fixed = TRUE
  )
  app$click("dataset-scale_by_hand")
  app$wait_for_js("document.getElementById('dataset-downscale').offsetParent === null")
  expect_false(is_shown(app, "dataset-pixel_size_um"))
  expect_false(scale_arrow_open(app))

  # the project file gives the scale (and its image has a pixel size)
  upload_fixtures(app, project = "project.qpproj")
  expect_false(is_shown(app, "dataset-downscale"))
  expect_false(is_shown(app, "dataset-pixel_size_um"))
  expect_false(scale_link_shown(app))
})

test_that("without a project file, a typed downsample factor lines the ROIs up", {
  app <- start_app()
  upload_fixtures(app, image = "image.png", rois = "rois.geojson", table = "features.csv")
  expect_true(scale_link_shown(app))
  expect_match(app$get_text("#figure-messages"), "click \"Type the downsample factor and pixel size\"", fixed = TRUE)
  app$click("dataset-scale_by_hand")
  app$wait_for_idle()
  expect_true(is_shown(app, "dataset-downscale"))
  expect_true(is_shown(app, "dataset-pixel_size_um"))
  expect_identical(figure_roi_count(app), 0L)
  expect_match(app$get_text("#figure-messages"), "not drawn until the image scale is known", fixed = TRUE)

  app$set_inputs(`dataset-downscale` = 20, `dataset-pixel_size_um` = 0.225)
  app$wait_for_js("document.querySelectorAll('#figure-figure svg [data-id]').length > 0")
  expect_identical(figure_roi_count(app), 6L)
  expect_true(is_shown(app, "dataset-downscale")) # still there to change
  expect_match(app$get_text("#figure-messages"), "20", fixed = TRUE)
})

test_that("with several project images, the user picks one", {
  app <- start_app()
  upload_fixtures(app, image = "image.png", rois = "rois.geojson", project = "project_two_images.qpproj")
  expect_true(is_shown(app, "dataset-image_name"))
  expect_identical(app$get_value(input = "dataset-image_name"), "")
  expect_identical(figure_roi_count(app), 0L)

  app$set_inputs(`dataset-image_name` = "made_up_slide.czi - TR1")
  app$wait_for_js("document.querySelectorAll('#figure-figure svg [data-id]').length > 0")
  expect_identical(figure_roi_count(app), 6L)
})

test_that("a file over its limit is stopped in the browser, with a message saying what to do", {
  app <- start_app(function() {
    library(roiprotbrowser)
    run_app(upload_limits = list(table_mb = 0.0001))
  })
  app$upload_file(`upload-table` = test_path("fixtures", "features.csv"), wait_ = FALSE)
  app$wait_for_js("document.getElementById('upload-table_status').innerText.includes('limit')")
  expect_match(
    app$get_text("#upload-table_status"),
    "This feature data file is 1 MB; the limit is 0.0001 MB. Please remove the columns you do not need",
    fixed = TRUE
  )
  # nothing reached the server
  expect_null(app$get_value(input = "upload-table"))
  expect_null(app$get_value(export = "upload-folders")$table)

  # a file dropped on the input is stopped too
  app$run_js("
    const data = new DataTransfer();
    data.items.add(new File(['x'.repeat(2.5 * 1024 * 1024)], 'dropped.csv'));
    const zone = document.getElementById('upload-table').closest('.input-group');
    zone.dispatchEvent(new DragEvent('drop', {bubbles: true, cancelable: true, dataTransfer: data}));
  ")
  app$wait_for_js("document.getElementById('upload-table_status').innerText.includes('3 MB')")
  expect_match(app$get_text("#upload-table_status"), "This feature data file is 3 MB; the limit is 0.0001 MB", fixed = TRUE)
  expect_null(app$get_value(input = "upload-table"))
})

test_that("a file that cannot be read shows its problem next to it", {
  app <- start_app()
  upload_fixtures(app, rois = "features.csv")
  expect_match(app$get_text("#upload-rois_status"), "Problem", fixed = TRUE)
  expect_match(app$get_text("#figure-placeholder"), "once the image and the ROI file are uploaded")
})

test_that("a feature the user picked stays when the table arrives", {
  app <- start_app()
  upload_fixtures(app, image = "image.png", rois = "rois.geojson", project = "project.qpproj")
  app$set_inputs(`figure-feature` = "Cells inside (QuPath)")
  upload_fixtures(app, table = "features.csv")
  expect_identical(app$get_value(input = "figure-feature"), "Cells inside (QuPath)")
  expect_match(app$get_text("#figure-figure"), "Cells inside", fixed = TRUE)
})

test_that("the help tab shows how to prepare the files, and the figure works after it", {
  app <- start_app()
  upload_all_fixtures(app)
  app$click("open_help")
  app$wait_for_js("document.querySelector('.roiprot-help').offsetParent !== null")
  expect_identical(app$get_value(input = "page"), "help")
  help <- app$get_text(".roiprot-help")
  expect_match(help, "Rendered RGB (with overlays)", fixed = TRUE)
  expect_match(help, "100 million pixels", fixed = TRUE)
  expect_false(is_shown(app, "figure-feature"))

  # the How to use tab, from its link in the sidebar
  app$set_inputs(page = "figure")
  app$click("open_guide")
  app$wait_for_js("document.querySelector('.roiprot-guide').offsetParent !== null")
  expect_identical(app$get_value(input = "page"), "guide")
  expect_match(app$get_text(".roiprot-guide"), "Zooming is just for looking", fixed = TRUE)
  expect_identical(app$get_js("document.querySelectorAll('.roiprot-guide .roiprot-guide-step').length"), 6L)

  app$set_inputs(page = "figure")
  app$set_inputs(`figure-feature` = "Vim")
  wait_for_figure_text(app, "Vim")
  expect_gt(figure_roi_count(app), 0)
})

zoom_open <- function(app) app$get_js("document.querySelector('.roiprot-zoom') !== null")

# Opens the sections of "Prepare your files", which start closed.
open_help_sections <- function(app) {
  app$run_js("document.querySelectorAll('.roiprot-help .roiprot-section').forEach(d => d.open = true)")
}

# TRUE for each section of "Prepare your files" that is open.
help_sections_open <- function(app) {
  unlist(app$get_js("Array.from(document.querySelectorAll('.roiprot-help .roiprot-section')).map(d => d.open)"))
}

test_that("the sections of Prepare your files start closed, and open and close with the mouse or the keyboard", {
  app <- start_app()
  app$click("open_help")
  app$wait_for_js("document.querySelector('.roiprot-help .roiprot-section')?.offsetParent != null")
  expect_identical(help_sections_open(app), rep(FALSE, 7))
  # closed: the short line shows, the steps and screenshots don't
  expect_true(app$get_js("document.querySelector('.roiprot-section-gist').offsetParent !== null"))
  # (checkVisibility: Chrome hides a closed section's content without
  # display: none, so offsetParent is set even then)
  expect_false(app$get_js("Array.from(document.querySelectorAll('.roiprot-help img')).some(i => i.checkVisibility())"))

  # a click on the heading opens its section, a second one closes it
  app$run_js("document.querySelectorAll('.roiprot-help .roiprot-section > summary')[1].click()")
  expect_identical(help_sections_open(app), c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
  expect_true(app$get_js("document.querySelectorAll('.roiprot-help img')[2].checkVisibility()"))
  expect_false(app$get_js("document.querySelector('.roiprot-section[open] .roiprot-section-gist').offsetParent !== null"))
  app$run_js("document.querySelectorAll('.roiprot-help .roiprot-section > summary')[1].click()")
  expect_identical(help_sections_open(app), rep(FALSE, 7))

  # Enter on the focused heading, as a real key press, opens and closes it
  app$run_js("document.querySelectorAll('.roiprot-help .roiprot-section > summary')[3].focus()")
  browser <- app$get_chromote_session()
  press_enter <- function() {
    browser$Input$dispatchKeyEvent(type = "keyDown", key = "Enter", code = "Enter", windowsVirtualKeyCode = 13, text = "\r")
    browser$Input$dispatchKeyEvent(type = "keyUp", key = "Enter", code = "Enter", windowsVirtualKeyCode = 13)
  }
  press_enter()
  expect_identical(help_sections_open(app), c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE))
  press_enter()
  expect_identical(help_sections_open(app), rep(FALSE, 7))
})

test_that("a screenshot on the help tab opens big, at full size on a click, and closes", {
  app <- start_app()
  app$set_window_size(1200, 800)
  app$click("open_help")
  open_help_sections(app)
  app$wait_for_js("document.querySelector('.roiprot-help img').offsetParent !== null")
  # each screenshot can be reached with the keyboard
  expect_identical(app$get_js("document.querySelectorAll('.roiprot-help img[tabindex=\"0\"]').length"), 4L)

  app$run_js("document.querySelectorAll('.roiprot-help img')[1].click()")
  app$wait_for_js("document.querySelector('.roiprot-zoom img') && document.querySelector('.roiprot-zoom img').complete")
  expect_match(app$get_js("document.querySelector('.roiprot-zoom img').src"), "www/help/screenshot_2.png", fixed = TRUE)
  expect_match(app$get_text(".roiprot-zoom-caption"), "Export image region", fixed = TRUE)
  # shown bigger than on the page
  expect_gt(
    app$get_js("document.querySelector('.roiprot-zoom img').clientWidth"),
    app$get_js("document.querySelectorAll('.roiprot-help img')[1].clientWidth")
  )

  # the window is narrower than the screenshot (1600 px): a click on it
  # shows it at its own size, to scroll around; another fits it again
  expect_lt(app$get_js("document.querySelector('.roiprot-zoom img').clientWidth"), 1600)
  app$run_js("document.querySelector('.roiprot-zoom img').click()")
  expect_identical(app$get_js("document.querySelector('.roiprot-zoom img').clientWidth"), 1600L)
  app$run_js("document.querySelector('.roiprot-zoom img').click()")
  expect_lt(app$get_js("document.querySelector('.roiprot-zoom img').clientWidth"), 1600)

  # Escape closes it, and so does a click outside the image
  app$run_js("document.dispatchEvent(new KeyboardEvent('keydown', {key: 'Escape'}))")
  expect_false(zoom_open(app))
  app$run_js("document.querySelectorAll('.roiprot-help img')[0].click()")
  expect_true(zoom_open(app))
  app$run_js("document.querySelector('.roiprot-zoom').click()")
  expect_false(zoom_open(app))

  # the page stays where it was, while the screenshot is open and after
  app$run_js("document.documentElement.style.scrollBehavior = 'auto'; window.scrollTo(0, 1500)")
  before <- app$get_js("window.scrollY")
  expect_gt(before, 0)
  app$run_js("document.querySelectorAll('.roiprot-help img')[3].click()")
  expect_identical(app$get_js("window.scrollY"), before)
  app$run_js("document.dispatchEvent(new KeyboardEvent('keydown', {key: 'Escape'}))")
  expect_identical(app$get_js("window.scrollY"), before)
})

test_that("the screenshots on the help tab are shown wider than the text, to be readable", {
  app <- start_app()
  app$set_window_size(1440, 900)
  app$click("open_help")
  open_help_sections(app)
  app$wait_for_js("Array.from(document.querySelectorAll('.roiprot-help img')).every(i => i.complete && i.offsetParent)")
  text <- app$get_js("document.querySelector('.roiprot-help .roiprot-main').clientWidth")
  widths <- unlist(app$get_js("Array.from(document.querySelectorAll('.roiprot-help img')).map(i => i.clientWidth)"))
  expect_true(all(widths > text + 200))
})

# The "You'll need" lines on "How to use": TRUE for each one that is ticked.
files_ticked <- function(app) {
  unlist(app$get_js(
    "Array.from(document.querySelectorAll('.roiprot-guide .roiprot-check li')).map(l => l.classList.contains('roiprot-done'))"
  ))
}
# The id of the upload field outlined after a link on a help tab.
outlined_field <- function(app) {
  app$wait_for_js("document.querySelector('.roiprot-flash') !== null")
  app$get_js("document.querySelector('.roiprot-flash input[type=file]').id")
}
# TRUE once the upload field is in the window (it may scroll there smoothly).
wait_for_field_in_view <- function(app, id) {
  app$wait_for_js(sprintf(
    "(() => { const b = document.getElementById('%s').closest('.roiprot-upload').getBoundingClientRect();
              return b.height > 0 && b.top >= 0 && b.bottom <= window.innerHeight && b.left >= 0 && b.right <= window.innerWidth; })()",
    id
  ))
  TRUE
}
sidebar_closed <- function(app) {
  app$get_js("document.querySelector('.bslib-sidebar-layout').classList.contains('sidebar-collapsed')")
}

test_that("the You'll need lines are ticked once each file is in, and each one goes to its upload field", {
  app <- start_app()
  app$click("open_guide")
  app$wait_for_js("document.querySelectorAll('.roiprot-guide .roiprot-file-state').length === 6")
  expect_identical(files_ticked(app), rep(FALSE, 6))
  expect_match(app$get_text(".roiprot-guide .roiprot-check li:first-child"), "(not uploaded yet)", fixed = TRUE)

  # a file with a problem is not ticked
  upload_fixtures(app, image = "image.png", rois = "features.csv")
  expect_identical(files_ticked(app), c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
  expect_match(app$get_text(".roiprot-guide .roiprot-check li:first-child"), "(uploaded)", fixed = TRUE)
  upload_fixtures(app, rois = "rois.geojson", table = "features.csv")
  expect_identical(files_ticked(app), c(TRUE, TRUE, FALSE, TRUE, FALSE, FALSE))

  # a click on a line: the main tab, with its field in view, outlined and
  # with the keyboard focus; the outline goes after a moment
  app$run_js("document.querySelector('.roiprot-guide [data-roiprot-upload=\"project\"]').click()")
  expect_identical(outlined_field(app), "upload-project")
  expect_identical(app$get_value(input = "page"), "figure")
  expect_identical(app$get_js("document.activeElement.id"), "upload-project")
  expect_true(wait_for_field_in_view(app, "upload-project"))
  app$wait_for_js("document.querySelector('.roiprot-flash') === null", timeout = 5000)

  # a closed sidebar is opened
  app$set_inputs(page = "guide")
  # the left sidebar's own button (the Filter features table's sidebar is inside it)
  app$run_js("document.querySelector('.bslib-sidebar-layout').querySelector(':scope > .collapse-toggle').click()")
  app$wait_for_js("document.querySelector('.bslib-sidebar-layout').classList.contains('sidebar-collapsed')")
  app$run_js("document.querySelector('.roiprot-guide [data-roiprot-upload=\"table\"]').click()")
  expect_identical(outlined_field(app), "upload-table")
  expect_false(sidebar_closed(app))
  expect_true(wait_for_field_in_view(app, "upload-table"))

  # the SpatialData line turns the switch, so its field is there to go to
  app$wait_for_js("document.querySelector('.roiprot-flash') === null", timeout = 5000)
  app$set_inputs(page = "guide")
  app$run_js("document.querySelector('.roiprot-guide [data-roiprot-upload=\"spatialdata\"]').click()")
  expect_identical(outlined_field(app), "upload-spatialdata")
  expect_identical(app$get_value(input = "upload-source"), "spatialdata")
  expect_true(wait_for_field_in_view(app, "upload-spatialdata"))
  # and a QuPath line turns it back
  app$wait_for_js("document.querySelector('.roiprot-flash') === null", timeout = 5000)
  app$set_inputs(page = "guide")
  app$run_js("document.querySelector('.roiprot-guide [data-roiprot-upload=\"image\"]').click()")
  expect_identical(outlined_field(app), "upload-image")
  expect_identical(app$get_value(input = "upload-source"), "qupath")
})

test_that("on a narrow screen, Go to upload opens the sidebar and shows the image's field", {
  app <- start_app(width = 420, height = 850)
  expect_true(sidebar_closed(app))
  app$set_inputs(page = "help")
  app$run_js("document.querySelector('.roiprot-help [data-roiprot-upload=image]').click()")
  expect_identical(outlined_field(app), "upload-image")
  expect_identical(app$get_value(input = "page"), "figure")
  expect_false(sidebar_closed(app))
  expect_true(wait_for_field_in_view(app, "upload-image"))
})

test_that("the Before you upload lines can be ticked with the mouse or the keyboard, and Shiny leaves them alone", {
  app <- start_app()
  app$click("open_help")
  # the QuPath files' list, at the end of the page and always shown (the
  # SpatialData one is in section 5, closed at first)
  list <- "Array.from(document.querySelectorAll('.roiprot-check-tick')).pop()"
  app$wait_for_js(sprintf("%s.offsetParent !== null", list))
  ticked <- function() unlist(app$get_js(sprintf("Array.from(%s.querySelectorAll('input')).map(i => i.checked)", list)))
  expect_identical(ticked(), rep(FALSE, 5))

  # a click on the words ticks the line, a second one unticks it
  app$run_js(sprintf("%s.querySelectorAll('label')[0].click()", list))
  expect_identical(ticked(), c(TRUE, rep(FALSE, 4)))
  app$run_js(sprintf("%s.querySelectorAll('label')[0].click()", list))
  expect_identical(ticked(), rep(FALSE, 5))

  # Space on the focused checkbox, as a real key press
  app$run_js(sprintf("%s.querySelectorAll('input')[2].focus()", list))
  browser <- app$get_chromote_session()
  browser$Input$dispatchKeyEvent(type = "keyDown", key = " ", code = "Space", windowsVirtualKeyCode = 32)
  browser$Input$dispatchKeyEvent(type = "keyUp", key = " ", code = "Space", windowsVirtualKeyCode = 32)
  expect_identical(ticked(), c(FALSE, FALSE, TRUE, FALSE, FALSE))

  # not Shiny inputs, in either list: nothing is sent to the server
  expect_true(app$get_js(
    "Array.from(document.querySelectorAll('.roiprot-check-tick input')).every(i => !$(i).data('shiny-input-binding'))"
  ))
})

# The back link at the top right: "" while hidden, else its text.
back_link_text <- function(app) {
  app$get_js(
    "(() => { const l = document.getElementById('roiprot-back'); return l.hidden ? '' : l.textContent.replace(/\\s+/g, ' ').trim(); })()"
  )
}

test_that("after a link on a help tab, a back link at the top right goes back to where the user was", {
  app <- start_app()
  expect_identical(back_link_text(app), "")
  # in the top bar, after the light/dark switch
  expect_true(app$get_js("document.getElementById('roiprot-back').parentElement.matches('nav.navbar > .container-fluid')"))

  # a "You'll need" line, from further down "How to use"
  app$click("open_guide")
  app$wait_for_js("document.querySelector('.roiprot-guide').offsetParent !== null")
  app$run_js("document.documentElement.style.scrollBehavior = 'auto'; window.scrollTo(0, 300)")
  scrolled <- app$get_js("window.scrollY")
  expect_gt(scrolled, 0)
  app$run_js("document.querySelector('.roiprot-guide [data-roiprot-upload=\"rois\"]').click()")
  expect_identical(outlined_field(app), "upload-rois")
  app$wait_for_js("!document.getElementById('roiprot-back').hidden")
  expect_identical(back_link_text(app), "← Back to How to use")

  # back: the same tab, scrolled to where it was, the focus on the line; the link goes
  app$run_js("document.getElementById('roiprot-back').click()")
  app$wait_for_value(input = "page", ignore = list("figure"))
  expect_identical(app$get_value(input = "page"), "guide")
  app$wait_for_js(sprintf("window.scrollY === %s", scrolled))
  expect_identical(app$get_js("document.activeElement.getAttribute('data-roiprot-upload')"), "rois")
  expect_identical(back_link_text(app), "")

  # "How to prepare your files", then "Go to upload": back to the last tab only
  app$run_js("document.querySelector('.roiprot-guide [data-roiprot-tab]').click()")
  app$wait_for_value(input = "page", ignore = list("guide"))
  expect_identical(app$get_value(input = "page"), "help")
  app$wait_for_js("!document.getElementById('roiprot-back').hidden")
  expect_identical(back_link_text(app), "← Back to How to use")
  app$run_js("document.querySelector('.roiprot-help [data-roiprot-upload]').click()")
  app$wait_for_value(input = "page", ignore = list("help"))
  app$wait_for_js("document.querySelector('.roiprot-back-tab').textContent === 'Prepare your files'")
  expect_identical(back_link_text(app), "← Back to Prepare your files")

  # a tab opened by the user hides it
  app$click("open_guide")
  app$wait_for_value(input = "page", ignore = list("figure"))
  expect_identical(back_link_text(app), "")
})

test_that("a link to a section of Prepare your files opens it, in view, from How to use (with back) or the page itself", {
  app <- start_app()
  app$click("open_guide")
  app$wait_for_js("document.querySelector('.roiprot-guide').offsetParent !== null")
  app$run_js("document.documentElement.style.scrollBehavior = 'auto'")

  app$run_js("document.querySelector('.roiprot-guide [data-roiprot-section=\"feature-metadata\"]').click()")
  app$wait_for_value(input = "page", ignore = list("guide"))
  expect_identical(app$get_value(input = "page"), "help")
  app$wait_for_js("document.getElementById('feature-metadata').closest('details').open")
  # only that one is open; its top is in view, and its summary has the focus
  expect_identical(app$get_js("document.querySelectorAll('.roiprot-help .roiprot-section[open]').length"), 1L)
  app$wait_for_js(
    "(() => { const t = document.getElementById('feature-metadata').closest('details').getBoundingClientRect().top;
              return t > -1 && t < window.innerHeight / 2; })()"
  )
  expect_true(app$get_js("document.activeElement === document.querySelector('#feature-metadata').closest('summary')"))
  app$wait_for_js("!document.getElementById('roiprot-back').hidden")
  expect_identical(back_link_text(app), "← Back to How to use")

  app$run_js("document.getElementById('roiprot-back').click()")
  app$wait_for_value(input = "page", ignore = list("help"))
  expect_identical(app$get_value(input = "page"), "guide")
  app$wait_for_js("document.activeElement.getAttribute('data-roiprot-section') === 'feature-metadata'")
  expect_identical(back_link_text(app), "")

  # on Prepare your files, "see section 5" opens section 5 there, with no back link
  app$set_inputs(page = "help")
  app$run_js("document.querySelector('.roiprot-help [data-roiprot-section=\"spatialdata\"]').click()")
  app$wait_for_js("document.getElementById('spatialdata').closest('details').open")
  app$wait_for_js(
    "(() => { const t = document.getElementById('spatialdata').closest('details').getBoundingClientRect().top;
              return t > -1 && t < window.innerHeight / 2; })()"
  )
  expect_identical(app$get_value(input = "page"), "help")
  expect_identical(back_link_text(app), "")
})

test_that("on a narrow screen, the back link is at the top right and stays when the sidebar opens", {
  app <- start_app(width = 420, height = 850)
  expect_true(sidebar_closed(app))
  app$set_inputs(page = "guide")
  app$run_js("document.querySelector('.roiprot-guide [data-roiprot-upload=\"image\"]').click()")
  expect_identical(outlined_field(app), "upload-image")
  expect_false(sidebar_closed(app))
  expect_identical(back_link_text(app), "← Back to How to use")
  # in sight, in the top bar's second row, at the right of the window
  box <- unlist(app$get_js(
    "(() => { const b = document.getElementById('roiprot-back').getBoundingClientRect(); return [b.top, b.right, window.innerWidth]; })()"
  ))
  expect_lt(box[1], 120)
  expect_gt(box[2], box[3] - 40)
  app$run_js("document.getElementById('roiprot-back').click()")
  app$wait_for_value(input = "page", ignore = list("figure"))
  expect_identical(app$get_value(input = "page"), "guide")
})

test_that("Continue saved work and Save your work on How to use go to their part of the sidebar, with the back link", {
  app <- start_app()
  app$click("open_guide")
  app$wait_for_js("document.querySelector('.roiprot-guide').offsetParent !== null")

  # "Continue saved work": its upload field, like a "You'll need" line
  app$run_js("document.querySelector('.roiprot-guide [data-roiprot-upload=\"saved\"]').click()")
  expect_identical(outlined_field(app), "save-open")
  expect_identical(app$get_value(input = "page"), "figure")
  expect_identical(app$get_js("document.activeElement.id"), "save-open")
  expect_true(wait_for_field_in_view(app, "save-open"))
  app$wait_for_js("!document.getElementById('roiprot-back').hidden")
  expect_identical(back_link_text(app), "← Back to How to use")
  app$wait_for_js("document.querySelector('.roiprot-flash') === null", timeout = 5000)

  # back, then "Save your work": the whole block is outlined and in view,
  # and the chosen option of "What to save" has the focus
  app$run_js("document.getElementById('roiprot-back').click()")
  app$wait_for_value(input = "page", ignore = list("figure"))
  app$run_js("document.querySelector('.roiprot-guide [data-roiprot-upload=\"save\"]').click()")
  app$wait_for_js("document.querySelector('.roiprot-flash') !== null")
  expect_true(app$get_js("document.querySelector('.roiprot-flash').matches('.roiprot-save')"))
  expect_identical(app$get_js("document.activeElement.name"), "save-type")
  expect_true(app$get_js("document.activeElement.checked"))
  app$wait_for_js(
    "(() => { const b = document.querySelector('.roiprot-save').getBoundingClientRect();
              return b.height > 0 && b.top >= 0 && b.bottom <= window.innerHeight; })()"
  )
  expect_identical(back_link_text(app), "← Back to How to use")
  expect_identical(app$get_value(input = "save-type"), "settings")
  app$wait_for_js("document.querySelector('.roiprot-flash') === null", timeout = 5000)

  # a card's "Save this way": the same, with its option chosen
  app$run_js("document.getElementById('roiprot-back').click()")
  app$wait_for_value(input = "page", ignore = list("figure"))
  app$run_js("document.querySelector('.roiprot-guide [data-roiprot-save-type=\"everything\"]').click()")
  app$wait_for_js("document.querySelector('.roiprot-save.roiprot-flash') !== null")
  app$wait_for_value(input = "save-type", ignore = list("settings"))
  expect_identical(app$get_value(input = "save-type"), "everything")
  expect_identical(app$get_js("document.activeElement.value"), "everything")
  expect_identical(back_link_text(app), "← Back to How to use")
})

test_that("the app opens on Home, whose links go to the image's upload field and the help tabs, with the back link", {
  app <- start_app(tab = NULL)
  expect_identical(app$get_value(input = "page"), "home")
  app$wait_for_js("document.querySelector('.roiprot-home').offsetParent !== null")
  expect_identical(app$get_js("document.querySelector('#page a.nav-link.active').textContent.trim()"), "Home")
  # the first of the four tabs
  expect_identical(
    unlist(app$get_js("Array.from(document.querySelectorAll('#page a.nav-link[data-value]')).map(a => a.getAttribute('data-value'))")),
    c("home", "figure", "guide", "help")
  )

  # "Start with your own files": the image's field, outlined, with the focus
  app$run_js("document.querySelector('.roiprot-home [data-roiprot-upload=\"image\"]').click()")
  expect_identical(outlined_field(app), "upload-image")
  expect_identical(app$get_value(input = "page"), "figure")
  expect_identical(app$get_js("document.activeElement.id"), "upload-image")
  app$wait_for_js("!document.getElementById('roiprot-back').hidden")
  expect_identical(back_link_text(app), "← Back to Home")

  # back to Home, then its links to the two help tabs
  app$run_js("document.getElementById('roiprot-back').click()")
  app$wait_for_value(input = "page", ignore = list("figure"))
  expect_identical(app$get_value(input = "page"), "home")
  for (tab in c("guide", "help")) {
    app$run_js(sprintf("document.querySelector('.roiprot-home [data-roiprot-tab=\"%s\"]').click()", tab))
    app$wait_for_value(input = "page", ignore = list("home"))
    expect_identical(app$get_value(input = "page"), tab)
    app$wait_for_js("!document.getElementById('roiprot-back').hidden")
    expect_identical(back_link_text(app), "← Back to Home")
    app$run_js("document.getElementById('roiprot-back').click()")
    app$wait_for_value(input = "page", ignore = list(tab))
  }
  expect_identical(app$get_value(input = "page"), "home")
})
