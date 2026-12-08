# Helpers for the app tests (shinytest2). Everything uses the made-up files.

# The browser the app tests run in: the one in CHROMOTE_CHROME if set,
# else Chrome (as chromote finds it, or installed for this user only on
# Windows), else Microsoft Edge (on every Windows computer). Looked up
# once per run, so chromote's "Google Chrome was not found" is not printed
# for every test. "" when there is none.
app_browser <- local({
  found <- NULL
  function() {
    if (is.null(found)) {
      found <<- find_app_browser()
      if (is_edge(found)) {
        ok <- tryCatch(start_edge(found), error = function(e) FALSE)
        if (!isTRUE(ok)) found <<- ""
      }
    }
    found
  }
})

find_app_browser <- function() {
  set <- Sys.getenv("CHROMOTE_CHROME")
  if (nzchar(set)) return(if (file.exists(set)) set else "")
  chrome <- suppressMessages(chromote::find_chrome())
  if (length(chrome) == 1 && nzchar(chrome)) return(chrome)
  # Chrome installed for one user only (in AppData\Local), which chromote
  # does not look for; chromote reads CHROMOTE_CHROME when it starts it
  local <- Sys.getenv("LOCALAPPDATA")
  chrome <- if (nzchar(local)) file.path(local, "Google", "Chrome", "Application", "chrome.exe") else ""
  if (file.exists(chrome)) {
    Sys.setenv(CHROMOTE_CHROME = chrome)
    return(chrome)
  }
  folders <- Sys.getenv(c("ProgramFiles(x86)", "ProgramFiles"))
  edge <- file.path(folders[nzchar(folders)], "Microsoft", "Edge", "Application", "msedge.exe")
  edge <- edge[file.exists(edge)]
  if (length(edge) == 0) "" else edge[1]
}

is_edge <- function(path) identical(tolower(basename(path)), "msedge.exe")

# Edge's msedge.exe hands the browser to a second process and exits at
# once, which chromote takes for a failed start ("Cannot find an available
# port"). So Edge is started here, headless, with its own profile folder
# (else it joins an Edge that is already open), and chromote connects to
# its debugging port. It is closed when the test run ends. TRUE once
# chromote is connected.
start_edge <- function(path) {
  port <- httpuv::randomPort()
  profile <- tempfile("edge-profile-")
  processx::process$new(path, c(
    "--headless", paste0("--remote-debugging-port=", port), paste0("--user-data-dir=", profile),
    "--no-first-run", chromote::default_chrome_args(), "about:blank"
  ))
  end <- Sys.time() + 20
  repeat {
    up <- tryCatch(
      length(readLines(sprintf("http://127.0.0.1:%d/json/version", port), warn = FALSE)) > 0,
      error = function(e) FALSE, warning = function(w) FALSE
    )
    if (up) break
    if (Sys.time() > end) return(FALSE)
    Sys.sleep(0.2)
  }
  browser <- chromote::Chromote$new(browser = chromote::ChromeRemote$new(host = "127.0.0.1", port = port))
  chromote::set_default_chromote_object(browser)
  withr::defer({
    try(browser$close(), silent = TRUE)
    stop_edge(profile)
    unlink(profile, recursive = TRUE)
  }, envir = if (testthat::is_testing()) testthat::teardown_env() else globalenv())
  TRUE
}

# Stop the Edge processes that use this profile folder (they are not
# children of R, since msedge.exe hands over and exits).
stop_edge <- function(profile) {
  processes <- ps::ps()
  for (p in processes$ps_handle[processes$name == "msedge.exe"]) {
    uses <- tryCatch(any(grepl(profile, ps::ps_cmdline(p), fixed = TRUE)), error = function(e) FALSE)
    if (uses) try(ps::ps_kill(p), silent = TRUE)
  }
}

# Start the app in a headless browser. `app_fn` starts it; it must call
# library(roiprotbrowser) itself (shinytest2 loads the package under
# development there). The app stops when the test ends.
#
# `user` and `password` are the app's APP_USER and APP_PASSWORD (none by
# default). They are set in the app's own R process, because that process
# reads a .Renviron file when it starts, which would win over a value set
# here.
#
# `width` and `height` are the browser window's size when the app starts
# (the sidebar starts closed below 576 px).
#
# The app opens on "Home"; `tab` is the tab shown once it has started:
# "Browse and make figures" by default, since Shiny draws no output on a
# tab that is not shown, and most tests look at the figure. With a login
# the app's page is not there yet, so no tab is chosen.
start_app <- function(app_fn = function() {
                        library(roiprotbrowser)
                        run_app()
                      },
                      env = parent.frame(), user = "", password = "", width = 1300, height = 1000,
                      tab = if (nzchar(user)) NULL else "figure") {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if(
    !nzchar(app_browser()),
    "no browser for the app tests: install Chrome, Edge, Chromium or Brave, or set CHROMOTE_CHROME to one"
  )
  # the app runs the package's code as it is now, not the copy installed
  # last: shinytest2 makes library(roiprotbrowser) load it in the app's R
  # process, but only when library() is looked up from the global
  # environment. A function made here belongs to the package's own
  # environment, which finds base R's library() first and brings the
  # installed package with it (#38). The app functions use nothing from
  # the test around them.
  environment(app_fn) <- globalenv()
  # Under covr (#41), the app's R process has to end by itself for covr to
  # keep the lines it ran: `app$stop()` kills it on Windows, and a killed
  # process saves nothing. `app$stop()` closes the browser first, so the app
  # stops once no session has been open for 2 s (not at once: a login
  # reloads the page, which ends the session and opens a new one).
  in_covr <- identical(Sys.getenv("R_COVR"), "true")
  with_password <- eval(bquote(function() {
    Sys.setenv(APP_USER = .(user), APP_PASSWORD = .(password))
    app <- (.(app_fn))()
    if (.(in_covr) && inherits(app, "shiny.appobj")) {
      server <- app$serverFuncSource()
      open <- 0
      app$serverFuncSource <- function() {
        function(input, output, session) {
          open <<- open + 1
          session$onSessionEnded(function() {
            open <<- open - 1
            later::later(function() if (open == 0) shiny::stopApp(), 2)
          })
          server(input, output, session)
        }
      }
    }
    app
  }), globalenv())
  app <- shinytest2::AppDriver$new(
    with_password,
    name = "app", load_timeout = 60000, timeout = 20000, width = width, height = height
  )
  withr::defer(app$stop(), envir = env)
  if (!is.null(tab)) app$set_inputs(page = tab)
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
  scroll_figure(app, steps)
}

# Scroll up over the middle of the image (zooms in while zoom is on), and
# wait until the drawing is zoomed.
scroll_figure <- function(app, steps) {
  box <- app$get_js("const b = document.querySelector('#figure-figure svg image').getBoundingClientRect(); [b.x + b.width / 2, b.y + b.height / 2]")
  browser <- app$get_chromote_session()
  browser$Input$dispatchMouseEvent(type = "mouseMoved", x = box[[1]], y = box[[2]])
  for (i in seq_len(steps)) {
    browser$Input$dispatchMouseEvent(type = "mouseWheel", x = box[[1]], y = box[[2]], deltaX = 0, deltaY = -100)
  }
  app$wait_for_js("/scale\\(/.test(roiprotZoomGroup(document.querySelector('#figure-figure svg')).getAttribute('transform') || '')")
}

# The zoom's transform on the figure ("" when not zoomed), on the group it
# moves: the image's group when only the image zooms (#37).
figure_zoom_transform <- function(app) {
  app$get_js("roiprotZoomGroup(document.querySelector('#figure-figure svg')).getAttribute('transform') || ''")
}

# Where the legend's title and color bar are on screen (x, y, width and
# height of each), and where the image's area is.
figure_legend_box <- function(app) {
  unlist(app$get_js(paste(
    "const svg = document.querySelector('#figure-figure svg');",
    "const bar = svg.querySelectorAll('image')[1];",
    "const title = Array.from(bar.parentNode.querySelectorAll('text'))[0];",
    "[title, bar].map(e => { const b = e.getBoundingClientRect(); return [b.x, b.y, b.width, b.height]; }).flat();"
  )))
}

figure_image_area <- function(app) {
  unlist(app$get_js("const a = roiprotZoomArea(document.querySelector('#figure-figure svg')); [a.left, a.top, a.right, a.bottom]"))
}

# The part of the image in view, as fractions of the image (left, right,
# top, bottom), as "Crop to this view" measures it.
figure_view <- function(app) {
  unlist(app$get_js("const v = roiprotViewFractions(document.getElementById('figure-figure')); [v.left, v.right, v.top, v.bottom]"))
}

# Whether zoom is turned on (the magnifier button).
figure_zoom_on <- function(app) {
  app$get_js("roiprotZoomIsOn(document.getElementById('figure-figure'))")
}

# What the magnifier button shows: its tooltip, its class ("drop" while
# zoom is on, "neutral" while off) and the number of lines in its icon
# (2 for the crossed-out magnifier, 1 for the plain one).
figure_zoom_icon <- function(app) {
  app$get_js(paste(
    "const b = document.querySelector('#figure-figure .ggiraph-toolbar-icon-zoom_onoff');",
    "({title: b.getAttribute('title'), drop: b.classList.contains('drop'),",
    "neutral: b.classList.contains('neutral'), lines: b.querySelectorAll('line').length})"
  ))
}

# Click the magnifier button, as a user does.
click_zoom_button <- function(app) {
  app$run_js("document.querySelector('#figure-figure .ggiraph-toolbar-icon-zoom_onoff').dispatchEvent(new MouseEvent('click', {bubbles: true}))")
}

# Set inputs that draw the figure again, and wait until the new drawing is
# shown and has had its zoom put back (the browser does it just after).
redraw_figure <- function(app, ...) {
  id <- app$get_js("document.querySelector('#figure-figure svg').id")
  app$set_inputs(...)
  app$wait_for_js(sprintf("document.querySelector('#figure-figure svg').id !== '%s'", id))
  Sys.sleep(0.5)
}

# How often the figure has been drawn so far.
figure_renders <- function(app) {
  app$get_value(export = "figure-figure_renders")
}

# The feature each drawing of the figure showed so far, NA for none.
figure_features <- function(app) {
  app$get_value(export = "figure-figure_features")
}

# Wait until the figure's text includes `text` (e.g. after a typed value,
# which is used after a short pause).
wait_for_figure_text <- function(app, text) {
  app$wait_for_js(sprintf("document.getElementById('figure-figure').innerText.includes(%s)", jsonlite::toJSON(text, auto_unbox = TRUE)))
}

# Open a section of the style controls (e.g. "Labels"), as a user clicks it.
# Folded sections hide their controls, and Shiny does not fill outputs that
# are hidden. The open sections are an input (kept with saved work): the
# server answers it with a message that has no output values, and an
# `app$set_inputs()` started before that answer comes takes it for the
# outputs it waits for and returns before the figure is drawn again. So this
# waits until the server is idle.
open_section <- function(app, title) {
  app$run_js(sprintf(
    "Array.from(document.querySelectorAll('#figure-sections .accordion-button')).find(b => b.innerText.trim() === '%s').click()",
    title
  ))
  app$wait_for_js(sprintf(
    "Array.from(document.querySelectorAll('#figure-sections .accordion-item')).some(i => i.querySelector('.accordion-button').innerText.trim() === '%s' && i.querySelector('.accordion-collapse.show'))",
    title
  ))
  app$wait_for_idle(timeout = 60000)
}

# Wait until the figure's settings pass a check, e.g.
# wait_for_settings(app, function(s) s$style$height_mm == 120). Typed values
# reach the settings after a short pause.
wait_for_settings <- function(app, check, timeout = 30) {
  wait_for_export(app, "figure-settings", check, timeout, "the figure settings")
}

# Wait until the export's settings pass a check, like wait_for_settings().
wait_for_export_settings <- function(app, check, timeout = 30) {
  wait_for_export(app, "export-export_settings", check, timeout, "the export settings")
}

# Wait until an exported test value passes a check. On a timeout, the last
# value is shown, so a failure says what was different. A value that cannot
# be read for a moment (e.g. while the feature picked is on its way to the
# browser and back, when the figure waits for it) is tried again.
wait_for_export <- function(app, name, check, timeout, words) {
  end <- Sys.time() + timeout
  repeat {
    value <- tryCatch(app$get_value(export = name), error = function(e) {
      structure(list(), not_read = conditionMessage(e))
    })
    if (is.null(attr(value, "not_read")) && isTRUE(check(value))) return(invisible(TRUE))
    if (Sys.time() > end) {
      stop(
        "timeout reached when waiting for ", words, ". Last value:\n",
        paste(utils::capture.output(utils::str(value, max.level = 3, vec.len = 4)), collapse = "\n"),
        call. = FALSE
      )
    }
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
  # Actb a category before Vim is picked: picked while the app was still busy
  # with the switch, Vim was sometimes switched instead
  app$wait_for_js("Shiny.shinyapp.$values['figure-feature_type'] === 'category'")
  app$wait_for_idle(timeout = 60000)
  app$set_inputs(`figure-feature` = "Vim")
  app$wait_for_js("Shiny.shinyapp.$values['figure-feature_type'] === 'number'")
  open_section(app, "Colors")
  app$set_inputs(`figure-number_palette` = "magma", `figure-roi_opacity` = 0.5, `figure-screen_px` = "1000")
  app$set_inputs(`figure-hide_missing` = TRUE)
  open_section(app, "Legend")
  app$set_inputs(`figure-legend_title` = "Vimentin (a.u.)")
  app$set_inputs(`figure-color_min` = 0, `figure-color_max` = 10)
  open_section(app, "Labels")
  app$set_inputs(`figure-labels_show` = "id", `figure-label_font` = "Liberation Serif")
  app$set_inputs(`figure-label_roi` = "roi_2")
  app$wait_for_js("document.getElementById('figure-label_text').value === 'roi_2'")
  app$set_inputs(`figure-label_text` = "Tumor A")
  app$set_inputs(`figure-crop_left` = 20, `figure-crop_right` = 150, `figure-crop_bottom` = 10, `figure-crop_top` = 180)
  app$click("figure-crop_apply")
  # with the ratio locked: the typed height stays and the width follows
  app$set_inputs(`figure-height_mm` = 90)
  app$set_inputs(`figure-image_opacity` = 0.4)
  app$set_inputs(`export-dpi` = 150, `export-export_format` = "tiff", `export-batch_features` = c("Vim", "Grade"))
  wait_for_export_settings(app, function(s) {
    identical(s$labels$texts, list(roi_2 = "Tumor A")) && isTRUE(all.equal(s$color_range$Vim, list(min = 0, max = 10))) &&
      identical(s$legend_titles, list(Vim = "Vimentin (a.u.)")) && isTRUE(s$style$hide_missing) &&
      s$style$height_mm == 90 && s$style$width_mm < 150 && s$style$dpi == 150 && length(s$batch$features) == 2 &&
      !is.null(s$view$crop)
  })
  app$get_value(export = "export-export_settings")
}

# The things that are not in the settings, as the page shows them.
expect_app_state_back <- function(app) {
  expect_identical(app$get_value(input = "figure-screen_px"), "1000")
  # the ratio still locked, with the height kept
  expect_true(app$get_value(input = "figure-height_auto"))
  expect_identical(app$get_value(input = "figure-height_mm"), 90L)
  expect_identical(figure_image_opacity(app), "0.4")
  expect_equal(figure_image_size(app), c(130, 170))
  expect_true(is_shown(app, "figure-label_font"))
  expect_true(is_shown(app, "figure-number_palette"))
  expect_false(is_shown(app, "figure-crop_left"))
  app$wait_for_js("document.getElementById('figure-legend_title').value === 'Vimentin (a.u.)'")
  expect_false(is_shown(app, "figure-missing_color"))
  app$set_inputs(`figure-feature` = "Actb")
  # the switch is set by the app once Actb is shown: waited for, as it can
  # come a moment after the feature
  app$wait_for_js("document.querySelector('input[name=\"figure-feature_type\"]:checked').value === 'category'")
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
