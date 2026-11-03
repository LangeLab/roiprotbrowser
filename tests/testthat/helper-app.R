# Helpers for the app tests (shinytest2). Everything uses the made-up files.

# Start the app in a headless browser. `app_fn` starts it; it must call
# library(roiprotbrowser) itself (shinytest2 loads the package under
# development there). The app stops when the test ends.
#
# `user` and `password` are the app's APP_USER and APP_PASSWORD (none by
# default). They are set in the app's own R process, because that process
# reads a .Renviron file when it starts, which would win over a value set
# here.
start_app <- function(app_fn = function() {
                        library(roiprotbrowser)
                        run_app()
                      },
                      env = parent.frame(), user = "", password = "") {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if(is.null(chromote::find_chrome()), "no Chrome to run the app in")
  with_password <- eval(bquote(function() {
    Sys.setenv(APP_USER = .(user), APP_PASSWORD = .(password))
    (.(app_fn))()
  }), globalenv())
  app <- shinytest2::AppDriver$new(
    with_password,
    name = "app", load_timeout = 60000, timeout = 20000, width = 1300, height = 1000
  )
  withr::defer(app$stop(), envir = env)
  app
}

# Upload made-up files, e.g. upload_fixtures(app, image = "image.png").
upload_fixtures <- function(app, ...) {
  files <- list(...)
  for (kind in names(files)) {
    args <- list(test_path("fixtures", files[[kind]]))
    names(args) <- paste0("upload-", kind)
    do.call(app$upload_file, args)
  }
  app$wait_for_idle()
  invisible(app)
}

upload_all_fixtures <- function(app) {
  upload_fixtures(app, image = "image.png", rois = "rois.geojson", project = "project.qpproj", table = "features.csv")
}

# The link of the first picture in the figure (the image).
figure_image_href <- function(app) {
  app$get_js("document.querySelector('#figure-figure svg image').getAttribute('xlink:href')")
}

# How many ROIs (and labels) the figure has with an ID for hover.
figure_roi_count <- function(app) {
  app$get_js("document.querySelectorAll('#figure-figure svg [data-id]').length")
}

# How many times the browser downloaded the screen copy of the image.
image_downloads <- function(app) {
  app$get_js("performance.getEntriesByType('resource').filter(e => e.name.includes('screen_image')).length")
}

# Is an input shown (not hidden by a conditional panel)? Its container is
# checked, since a drop-down hides its own <select>.
is_shown <- function(app, id) {
  app$get_js(sprintf(
    "document.getElementById('%s').closest('.shiny-input-container').offsetParent !== null", id
  ))
}

# Move the mouse over an ROI and return the tooltip's HTML.
hover_roi <- function(app, id) {
  pos <- app$get_js(sprintf(
    "const b = document.querySelector(\"#figure-figure svg [data-id='%s']\").getBoundingClientRect(); [b.x + b.width / 2, b.y + b.height / 2]",
    id
  ))
  browser <- app$get_chromote_session()
  browser$Input$dispatchMouseEvent(type = "mouseMoved", x = pos[[1]] - 5, y = pos[[2]] - 5)
  browser$Input$dispatchMouseEvent(type = "mouseMoved", x = pos[[1]], y = pos[[2]])
  app$wait_for_js("Array.from(document.querySelectorAll('div[class^=\"tooltip_\"]')).some(d => d.innerHTML !== '')")
  app$get_js("Array.from(document.querySelectorAll('div[class^=\"tooltip_\"]')).map(d => d.innerHTML).join('')")
}

# The image's opacity in the figure, as the browser has it ("1" when none
# is set).
figure_image_opacity <- function(app) {
  app$get_js("document.querySelector('#figure-figure svg image').getAttribute('opacity') || '1'")
}

# The size in pixels of the screen copy the figure shows (width, height).
figure_image_size <- function(app) {
  unlist(app$get_js("
    const img = new Image();
    img.src = document.querySelector('#figure-figure svg image').getAttribute('xlink:href');
    new Promise(resolve => img.onload = () => resolve([img.naturalWidth, img.naturalHeight]));
  "))
}

# The link of the legend's color bar (the second picture in the figure).
legend_bar_href <- function(app) {
  app$get_js("document.querySelectorAll('#figure-figure svg image')[1].getAttribute('xlink:href')")
}

# Zoom into the middle of the image as a user does: turn on zoom with the
# toolbar's magnifier button, then scroll up over the image (each step
# zooms in a little; 5 steps give 2x).
zoom_figure <- function(app, steps = 5) {
  app$run_js("document.querySelector('#figure-figure .ggiraph-toolbar-icon-zoom_onoff').dispatchEvent(new MouseEvent('click', {bubbles: true}))")
  box <- app$get_js("const b = document.querySelector('#figure-figure svg image').getBoundingClientRect(); [b.x + b.width / 2, b.y + b.height / 2]")
  browser <- app$get_chromote_session()
  browser$Input$dispatchMouseEvent(type = "mouseMoved", x = box[[1]], y = box[[2]])
  for (i in seq_len(steps)) {
    browser$Input$dispatchMouseEvent(type = "mouseWheel", x = box[[1]], y = box[[2]], deltaX = 0, deltaY = -100)
  }
  app$wait_for_js("/scale\\(/.test(document.querySelector('#figure-figure svg g[id$=_rootg]').getAttribute('transform') || '')")
}

# How often the figure has been drawn so far.
figure_renders <- function(app) {
  app$get_value(export = "figure-figure_renders")
}

# Wait until the figure's text includes `text` (e.g. after a typed value,
# which is used after a short pause).
wait_for_figure_text <- function(app, text) {
  app$wait_for_js(sprintf("document.getElementById('figure-figure').innerText.includes(%s)", jsonlite::toJSON(text, auto_unbox = TRUE)))
}

# Open a section of the style controls (e.g. "Labels"), as a user clicks it.
# Folded sections hide their controls, and Shiny does not fill outputs that
# are hidden.
open_section <- function(app, title) {
  app$run_js(sprintf(
    "Array.from(document.querySelectorAll('#figure-sections .accordion-button')).find(b => b.innerText.trim() === '%s').click()",
    title
  ))
  app$wait_for_js(sprintf(
    "Array.from(document.querySelectorAll('#figure-sections .accordion-item')).some(i => i.querySelector('.accordion-button').innerText.trim() === '%s' && i.querySelector('.accordion-collapse.show'))",
    title
  ))
}

# Wait until the figure's settings pass a check, e.g.
# wait_for_settings(app, function(s) s$style$height_mm == 120). Typed values
# reach the settings after a short pause.
wait_for_settings <- function(app, check, timeout = 10) {
  end <- Sys.time() + timeout
  repeat {
    if (isTRUE(check(app$get_value(export = "figure-settings")))) return(invisible(TRUE))
    if (Sys.time() > end) stop("timeout reached when waiting for the figure settings")
    Sys.sleep(0.2)
  }
}

# Wait until the export's settings pass a check, like wait_for_settings().
wait_for_export_settings <- function(app, check, timeout = 10) {
  end <- Sys.time() + timeout
  repeat {
    if (isTRUE(check(app$get_value(export = "export-export_settings")))) return(invisible(TRUE))
    if (Sys.time() > end) stop("timeout reached when waiting for the export settings")
    Sys.sleep(0.2)
  }
}

# Wait until the browser's flag for the warning before the tab is closed
# (unsaved work) is `on` (TRUE or FALSE), and return it. shinytest2 cannot
# see the browser's own warning, so the tests read the flag it uses.
wait_for_unsaved <- function(app, on) {
  app$wait_for_js(sprintf("window.roiprotUnsavedWork === %s", if (on) "true" else "false"))
  app$get_js("window.roiprotUnsavedWork")
}

# Change something in every part, as a user does.
change_everything <- function(app) {
  app$set_inputs(`figure-feature` = "Actb")
  app$set_inputs(`figure-feature_type` = "category")
  app$set_inputs(`figure-feature` = "Vim")
  open_section(app, "Colors")
  app$set_inputs(`figure-number_palette` = "magma", `figure-roi_opacity` = 0.5, `figure-screen_px` = "1000")
  app$set_inputs(`figure-color_min` = 0, `figure-color_max` = 10)
  open_section(app, "Labels")
  app$set_inputs(`figure-labels_show` = "id", `figure-label_font` = "Liberation Serif")
  app$set_inputs(`figure-label_roi` = "roi_2")
  app$wait_for_js("document.getElementById('figure-label_text').value === 'roi_2'")
  app$set_inputs(`figure-label_text` = "Tumor A")
  app$set_inputs(`figure-crop_left` = 20, `figure-crop_right` = 150, `figure-crop_bottom` = 10, `figure-crop_top` = 180)
  app$click("figure-crop_apply")
  app$set_inputs(`figure-height_mm` = 90)
  app$wait_for_value(input = "figure-height_auto", ignore = list(NULL, TRUE))
  app$set_inputs(`figure-image_opacity` = 0.4)
  app$set_inputs(`export-dpi` = 150, `export-export_format` = "tiff", `export-batch_features` = c("Vim", "Grade"))
  wait_for_export_settings(app, function(s) {
    identical(s$labels$texts, list(roi_2 = "Tumor A")) && isTRUE(all.equal(s$color_range$Vim, list(min = 0, max = 10))) &&
      s$style$height_mm == 90 && s$style$dpi == 150 && length(s$batch$features) == 2 && !is.null(s$view$crop)
  })
  app$get_value(export = "export-export_settings")
}

# The things that are not in the settings, as the page shows them.
expect_app_state_back <- function(app) {
  expect_identical(app$get_value(input = "figure-screen_px"), "1000")
  expect_false(app$get_value(input = "figure-height_auto"))
  expect_identical(app$get_value(input = "figure-height_mm"), 90L)
  expect_identical(figure_image_opacity(app), "0.4")
  expect_equal(figure_image_size(app), c(130, 170))
  expect_true(is_shown(app, "figure-label_font"))
  expect_true(is_shown(app, "figure-number_palette"))
  expect_false(is_shown(app, "figure-crop_left"))
  app$set_inputs(`figure-feature` = "Actb")
  expect_identical(app$get_value(input = "figure-feature_type"), "category")
}

# The page's light or dark mode, as Bootstrap has it ("light" or "dark").
page_mode <- function(app) {
  app$get_js("document.documentElement.getAttribute('data-bs-theme')")
}

# Click the light/dark switch in the top bar, as a user does, and wait until
# the page has changed to `mode`.
click_dark_mode <- function(app, mode) {
  app$run_js("document.querySelector('bslib-input-dark-mode').shadowRoot.querySelector('button').click()")
  app$wait_for_js(sprintf("document.documentElement.getAttribute('data-bs-theme') === '%s'", mode))
  app$wait_for_value(input = "dark_mode", ignore = list(NULL, setdiff(c("light", "dark"), mode)))
}
