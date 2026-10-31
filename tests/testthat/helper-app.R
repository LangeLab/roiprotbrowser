# Helpers for the app tests (shinytest2). Everything uses the made-up files.

# Start the app in a headless browser. `app_fn` starts it; it must call
# library(roiprotbrowser) itself (shinytest2 loads the package under
# development there). The app stops when the test ends.
start_app <- function(app_fn = function() {
                        library(roiprotbrowser)
                        run_app()
                      },
                      env = parent.frame()) {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if(is.null(chromote::find_chrome()), "no Chrome to run the app in")
  app <- shinytest2::AppDriver$new(
    app_fn,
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
