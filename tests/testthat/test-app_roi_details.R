# Click an ROI to see its details in a popup (#27), in a headless browser
# with the made-up files. No screenshots or recorded values are kept: each
# test checks what the page shows.

# Click the middle of an ROI, as a user does.
click_roi <- function(app, id) {
  pos <- app$get_js(sprintf(
    "const b = document.querySelector(\"#figure-figure svg [data-id='%s']\").getBoundingClientRect(); [b.x + b.width / 2, b.y + b.height / 2]",
    id
  ))
  browser <- app$get_chromote_session()
  browser$Input$dispatchMouseEvent(type = "mouseMoved", x = pos[[1]], y = pos[[2]])
  browser$Input$dispatchMouseEvent(type = "mousePressed", x = pos[[1]], y = pos[[2]], button = "left", clickCount = 1)
  browser$Input$dispatchMouseEvent(type = "mouseReleased", x = pos[[1]], y = pos[[2]], button = "left", clickCount = 1)
}

# Wait until the popup is open (and done fading in: Bootstrap does not close
# a popup that is still fading in), or closed (and its dark backdrop gone,
# which would take the next click).
wait_for_popup <- function(app, open = TRUE) {
  if (open) {
    app$wait_for_js("!!document.querySelector('#shiny-modal.show')")
    Sys.sleep(0.5)
  } else {
    app$wait_for_js("!document.querySelector('#shiny-modal.show') && !document.querySelector('.modal-backdrop')")
  }
}

popup_text <- function(app) {
  app$get_js("document.querySelector('#shiny-modal').innerText")
}

header_text <- function(app) {
  app$get_js("document.querySelector('.roiprot-figure-header').innerText")
}

wait_for_feature <- function(app, f) {
  wait_for_settings(app, function(s) identical(s$view$feature, f))
}

test_that("a click on an ROI opens its details, and the popup closes with the close button or Esc", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  wait_for_feature(app, "Vim")
  renders <- figure_renders(app)

  click_roi(app, "roi_1")
  wait_for_popup(app)
  text <- popup_text(app)
  expect_match(text, "ROI roi_1", fixed = TRUE)
  expect_match(text, "Features with a value: 5 of 5 (none missing)", fixed = TRUE)
  expect_match(text, "Vim: 3.2, 3rd highest of 4 ROIs", fixed = TRUE)
  expect_match(text, "The 3 features most above the other ROIs", fixed = TRUE)
  expect_match(text, "The 4 highest features in this ROI", fixed = TRUE)
  expect_no_match(text, "lowest", fixed = TRUE)
  expect_match(text, "Category features are not ranked.", fixed = TRUE)
  expect_match(text, "QuPath measurements are not counted or ranked.", fixed = TRUE)
  # the figure is not drawn again, and the ROI keeps no selected look
  expect_identical(figure_renders(app), renders)
  expect_identical(app$get_js("document.querySelectorAll('#figure-figure svg [class*=select_data]').length"), 0L)

  app$run_js("document.querySelector('#shiny-modal .btn-close').click()")
  wait_for_popup(app, FALSE)

  # the same ROI again (the selection was cleared), then Esc
  click_roi(app, "roi_1")
  wait_for_popup(app)
  app$get_chromote_session()$Input$dispatchKeyEvent(type = "keyDown", key = "Escape", code = "Escape", windowsVirtualKeyCode = 27)
  wait_for_popup(app, FALSE)

  # an ROI without a table row says so
  click_roi(app, "roi_6")
  wait_for_popup(app)
  expect_match(popup_text(app), "No values for this ROI in the table.", fixed = TRUE)
  expect_match(popup_text(app), "Vim: no value", fixed = TRUE)
  expect_identical(figure_renders(app), renders)
})

test_that("the popup gives the marker feature's value; a click on the marker opens it too (#39)", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  wait_for_feature(app, "Vim")
  open_section(app, "Second feature")
  app$set_inputs(`figure-marker_feature` = "Gls")
  app$wait_for_js("document.querySelectorAll('#figure-figure svg circle[data-id]').length === 8")

  # the marker itself (drawn last: its colored dot)
  pos <- app$get_js(
    "const m = document.querySelectorAll(\"#figure-figure svg circle[data-id='roi_1']\"); const b = m[m.length - 1].getBoundingClientRect(); [b.x + b.width / 2, b.y + b.height / 2]"
  )
  expect_identical(app$get_js(sprintf("document.elementFromPoint(%s, %s).tagName", pos[[1]], pos[[2]])), "circle")
  browser <- app$get_chromote_session()
  browser$Input$dispatchMouseEvent(type = "mouseMoved", x = pos[[1]], y = pos[[2]])
  browser$Input$dispatchMouseEvent(type = "mousePressed", x = pos[[1]], y = pos[[2]], button = "left", clickCount = 1)
  browser$Input$dispatchMouseEvent(type = "mouseReleased", x = pos[[1]], y = pos[[2]], button = "left", clickCount = 1)
  wait_for_popup(app)
  text <- popup_text(app)
  expect_match(text, "ROI roi_1", fixed = TRUE)
  expect_match(text, "Vim: 3.2, 3rd highest of 4 ROIs", fixed = TRUE)
  expect_match(text, "Second feature: Gls: 12.5, 2nd highest of 4 ROIs", fixed = TRUE)
  app$run_js("document.querySelector('#shiny-modal .btn-close').click()")
  wait_for_popup(app, FALSE)

  # an ROI without a value for it has no marker, and says so
  click_roi(app, "roi_4")
  wait_for_popup(app)
  expect_match(popup_text(app), "Second feature: Gls: no value", fixed = TRUE)
})

test_that("a name in the popup shows that feature, and the header's back link puts the previous one back", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  wait_for_feature(app, "Vim")
  open_section(app, "Colors")
  app$set_inputs(`figure-color_min` = 1, `figure-color_max` = 6)
  wait_for_settings(app, function(s) isTRUE(s$color_range$Vim$max == 6))
  expect_match(header_text(app), "Vim", fixed = TRUE)
  expect_no_match(header_text(app), "Back to", fixed = TRUE)

  click_roi(app, "roi_1")
  wait_for_popup(app)
  app$run_js("document.querySelector(\"#shiny-modal [data-feature='Actb']\").click()")
  wait_for_popup(app, FALSE)
  wait_for_feature(app, "Actb")
  app$wait_for_js("document.querySelector('.roiprot-back-link') !== null")
  expect_match(header_text(app), "Actb", fixed = TRUE)
  expect_match(header_text(app), "\u2190 Back to Vim", fixed = TRUE)
  expect_true(is.na(app$get_value(input = "figure-color_min")))

  # one step back, with Vim's own color range; the link goes
  app$run_js("document.querySelector('.roiprot-back-link').click()")
  wait_for_feature(app, "Vim")
  app$wait_for_js("document.querySelector('.roiprot-back-link') === null")
  s <- app$get_value(export = "figure-settings")
  expect_equal(s$color_range$Vim, list(min = 1, max = 6))
  app$wait_for_js("document.getElementById('figure-color_max').value === '6'")

  # the link also goes when the user picks another feature
  click_roi(app, "roi_2")
  wait_for_popup(app)
  app$run_js("document.querySelector(\"#shiny-modal [data-feature='Gls']\").click()")
  wait_for_feature(app, "Gls")
  app$wait_for_js("document.querySelector('.roiprot-back-link') !== null")
  app$set_inputs(`figure-feature` = "Actb")
  wait_for_feature(app, "Actb")
  app$wait_for_js("document.querySelector('.roiprot-back-link') === null")
  expect_match(header_text(app), "Actb", fixed = TRUE)
})

test_that("a name in the popup and the back link draw the figure once, never with no feature (#35)", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  wait_for_feature(app, "Vim")
  # Vim has its own color range and legend title, which the back link
  # must bring back at once, not after a drawing with the automatic ones
  open_section(app, "Colors")
  app$set_inputs(`figure-color_min` = 1, `figure-color_max` = 6)
  wait_for_settings(app, function(s) isTRUE(s$color_range$Vim$max == 6))
  open_section(app, "Legend and scale bar")
  app$set_inputs(`figure-legend_title` = "Vimentin (a.u.)")
  wait_for_settings(app, function(s) identical(s$legend_titles$Vim, "Vimentin (a.u.)"))
  app$wait_for_idle(1000)
  renders <- figure_renders(app)

  click_roi(app, "roi_1")
  wait_for_popup(app)
  app$run_js("document.querySelector(\"#shiny-modal [data-feature='Actb']\").click()")
  wait_for_popup(app, FALSE)
  wait_for_feature(app, "Actb")
  app$wait_for_js("document.querySelector('.roiprot-back-link') !== null")

  # back at once, while the fields' replies for Actb may still wait (600 ms)
  app$run_js("document.querySelector('.roiprot-back-link').click()")
  wait_for_feature(app, "Vim")
  app$wait_for_idle(1500)
  expect_identical(figure_features(app)[-seq_len(renders)], c("Actb", "Vim"))
  s <- app$get_value(export = "figure-settings")
  expect_equal(s$color_range$Vim, list(min = 1, max = 6))
  expect_identical(s$legend_titles, list(Vim = "Vimentin (a.u.)"))
})

test_that("the Figure card's header stays at the top while the figure scrolls", {
  app <- start_app()
  upload_all_fixtures(app)
  wait_for_feature(app, "Gls")
  # a tall figure, so the main area scrolls
  app$set_inputs(`figure-height_auto` = FALSE)
  app$set_inputs(`figure-height_mm` = 400)
  wait_for_settings(app, function(s) s$style$height_mm == 400)
  top <- app$get_js(paste(
    # the page's main area, not that of the feature table's sidebar inside it
    "const main = document.querySelector('.roiprot-figure-header').closest('.main:not(.roiprot-feature-layout)');",
    "main.scrollTop = 500;",
    "new Promise(r => requestAnimationFrame(() => r([main.scrollTop, main.getBoundingClientRect().top,",
    "document.querySelector('.roiprot-figure-header').getBoundingClientRect().top])))"
  ))
  expect_gt(top[[1]], 0)
  expect_lt(abs(top[[3]] - top[[2]]), 2)
})
