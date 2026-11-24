# "Try it with demo data" and "See a finished figure" (#32) in a headless
# browser, with a demo folder of made-up files.

# Starts the app with this demo folder.
demo_app <- function(folder) {
  eval(bquote(function() {
    library(roiprotbrowser)
    run_app(demo_data = .(folder))
  }), globalenv())
}

click <- function(app, selector) {
  app$run_js(sprintf("document.querySelector(%s).click()", jsonlite::toJSON(selector, auto_unbox = TRUE)))
}

wait_for_tab <- function(app, tab) {
  app$wait_for_js(sprintf("document.querySelector('#page a[data-value=\"%s\"]').classList.contains('active')", tab))
}

# the dialog that asks before files are replaced, once it has faded in
# (Bootstrap ignores a click on its buttons while it is still fading in)
wait_for_dialog <- function(app) {
  app$wait_for_js("document.querySelector('.modal.show') !== null")
  Sys.sleep(0.5)
  expect_identical(app$get_js("document.querySelectorAll('.modal-footer [data-bs-dismiss=\"modal\"]').length"), 1L)
  app$get_text(".modal-body")
}

demo_note_shown <- function(app) {
  grepl("Demo data. The values are made up.", app$get_text("#figure-messages"), fixed = TRUE)
}

test_that("without demo data, there is no demo button or link", {
  app <- start_app(tab = NULL)
  expect_identical(app$get_js("document.querySelectorAll('[data-roiprot-demo]').length"), 0L)
})

test_that("Try it with demo data loads the four files with no upload, and asks before replacing files", {
  folder <- local_demo_folder()
  app <- start_app(demo_app(folder), tab = NULL)
  # Home: the button, the note and the link to the finished figure
  expect_match(app$get_text(".roiprot-home-demo"), "The values are made up.", fixed = TRUE)
  expect_identical(app$get_js("document.querySelectorAll('.roiprot-help-links [data-roiprot-demo=\"files\"]').length"), 1L)

  click(app, ".roiprot-home [data-roiprot-demo=\"files\"]")
  wait_for_tab(app, "figure")
  app$wait_for_js("document.querySelectorAll('#figure-figure svg [data-id]').length > 0")
  app$wait_for_idle()
  for (field in c("image", "rois", "project", "table")) {
    expect_match(app$get_text(sprintf("#upload-%s_status", field)), "Demo data:", fixed = TRUE, label = field)
  }
  expect_true(demo_note_shown(app))
  expect_identical(app$get_value(input = "figure-feature"), "Gls")
  # the four files are in: their "You'll need" lines are ticked
  expect_identical(app$get_js("document.querySelectorAll('.roiprot-guide .roiprot-check li.roiprot-done').length"), 4L)

  # another image: the note goes
  app$upload_file(`upload-image` = test_path("fixtures", "image.jpg"))
  app$wait_for_idle()
  expect_false(demo_note_shown(app))

  # the sidebar's link, with files in: it asks first; Cancel changes nothing
  click(app, ".roiprot-help-links [data-roiprot-demo=\"files\"]")
  expect_match(wait_for_dialog(app), "This replaces the files you have loaded", fixed = TRUE)
  click(app, ".modal-footer [data-bs-dismiss=\"modal\"]")
  app$wait_for_js("document.querySelector('.modal.show') === null")
  expect_false(demo_note_shown(app))

  # yes: the demo's files are back
  click(app, ".roiprot-help-links [data-roiprot-demo=\"files\"]")
  wait_for_dialog(app)
  click(app, "#demo-confirm")
  app$wait_for_js("document.querySelector('.modal.show') === null")
  app$wait_for_idle()
  expect_match(app$get_text("#upload-image_status"), "Demo data: \"image.png\"", fixed = TRUE)
  expect_true(demo_note_shown(app))

  # nothing in the demo folder was deleted
  app$stop()
  expect_true(all(file.exists(file.path(folder, c("image.png", "rois.geojson", "project.qpproj", "features.csv", "work-example.zip")))))
})

test_that("See a finished figure puts the demo's saved work back", {
  folder <- local_demo_folder()
  app <- start_app(demo_app(folder), tab = NULL)
  click(app, ".roiprot-home [data-roiprot-demo=\"saved\"]")
  wait_for_tab(app, "figure")
  wait_for_settings(app, function(s) identical(s$view$feature, "Vim") && isTRUE(s$style$hide_missing))
  expect_match(app$get_text("#figure-messages"), "Your saved work is back", fixed = TRUE)
  for (field in c("image", "rois", "project", "table")) {
    expect_match(app$get_text(sprintf("#upload-%s_status", field)), "Demo data:", fixed = TRUE, label = field)
  }
  expect_true(demo_note_shown(app))
  app$stop()
  expect_true(file.exists(file.path(folder, "work-example.zip")))
})

test_that("opening saved work draws the figure once, under a message, not part by part", {
  folder <- local_demo_folder()
  app <- start_app(demo_app(folder), tab = NULL)
  # the message shows while the work is opened
  app$run_js(paste(
    "window.coverSeen = false;",
    "new MutationObserver(function() { if (document.querySelector('.roiprot-opening')) window.coverSeen = true; })",
    ".observe(document.body, {childList: true, subtree: true});"
  ))
  renders <- figure_renders(app)
  click(app, ".roiprot-home [data-roiprot-demo=\"saved\"]")
  wait_for_settings(app, function(s) identical(s$view$feature, "Vim") && isTRUE(s$style$hide_missing))
  app$wait_for_js("document.querySelector('.roiprot-opening') === null", timeout = 30000)
  app$wait_for_idle(1500)
  expect_true(app$get_js("window.coverSeen"))
  expect_false(app$get_value(export = "save-opening"))
  # one drawing, with the saved feature
  expect_identical(figure_renders(app) - renders, 1L)
  expect_identical(utils::tail(figure_features(app), 1), "Vim")
  expect_gt(figure_roi_count(app), 0)
})
