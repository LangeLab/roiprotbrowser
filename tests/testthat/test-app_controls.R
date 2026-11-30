# The figure controls in a headless browser, with the made-up files. No
# screenshots or recorded values are kept: each test checks what the page
# shows.

test_that("the palette and the color range change the figure; the range is kept per feature", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  open_section(app, "Colors")
  bar <- legend_bar_href(app)
  app$run_js("window.roiprotTestBar = document.querySelectorAll('#figure-figure svg image')[1].getAttribute('xlink:href')")

  app$set_inputs(`figure-number_palette` = "magma")
  # the browser draws the new figure just after the server sends it
  app$wait_for_js("document.querySelectorAll('#figure-figure svg image')[1].getAttribute('xlink:href') !== window.roiprotTestBar")
  expect_false(identical(legend_bar_href(app), bar))
  expect_identical(app$get_value(export = "figure-settings")$style$number_palette, "magma")

  # the legend shows the typed range (the values, 2.1 to 5.5, would not reach 7.5)
  app$set_inputs(`figure-color_min` = 0, `figure-color_max` = 10)
  wait_for_figure_text(app, "7.5")
  expect_identical(app$get_value(export = "figure-settings")$color_range, list(Vim = list(min = 0, max = 10)))
  expect_match(app$get_text("#figure-color_range_help"), "2.1 to 5.5", fixed = TRUE)

  # another feature has its own range; coming back brings the typed one
  app$set_inputs(`figure-feature` = "Actb")
  app$wait_for_js("document.getElementById('figure-color_min').value === ''")
  expect_false(grepl("7.5", app$get_text("#figure-figure"), fixed = TRUE))
  app$set_inputs(`figure-feature` = "Vim")
  app$wait_for_js("document.getElementById('figure-color_min').value === '0'")
  expect_identical(app$get_value(input = "figure-color_max"), 10L)

  # none of this sent the image again
  expect_identical(app$get_value(export = "figure-image_links"), 1L)
  expect_identical(image_downloads(app), 1L)
})

test_that("the legend title is edited per feature; empty gives the feature's name", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  open_section(app, "Legend")
  # empty, with the feature's name as the hint
  app$wait_for_js("document.getElementById('figure-legend_title').placeholder === 'Vim'")
  expect_identical(app$get_value(input = "figure-legend_title"), "")

  app$set_inputs(`figure-legend_title` = "Vimentin (a.u.)")
  wait_for_figure_text(app, "Vimentin (a.u.)")
  expect_identical(app$get_value(export = "figure-settings")$legend_titles, list(Vim = "Vimentin (a.u.)"))

  # another feature has its own title (its name); coming back brings the edited one
  app$set_inputs(`figure-feature` = "Actb")
  app$wait_for_js("document.getElementById('figure-legend_title').placeholder === 'Actb'")
  expect_identical(app$get_value(input = "figure-legend_title"), "")
  wait_for_figure_text(app, "Actb")
  expect_false(grepl("Vimentin", app$get_text("#figure-figure"), fixed = TRUE))
  app$set_inputs(`figure-feature` = "Vim")
  app$wait_for_js("document.getElementById('figure-legend_title').value === 'Vimentin (a.u.)'")
  wait_for_figure_text(app, "Vimentin (a.u.)")

  # emptied: the feature's name again
  app$set_inputs(`figure-legend_title` = "")
  wait_for_settings(app, function(s) length(s$legend_titles) == 0)
  app$wait_for_js("!document.getElementById('figure-figure').innerText.includes('Vimentin')")
})

test_that("each legend's unit shows under its title, for whichever feature it shows (#42)", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  open_section(app, "Legend")
  # empty by default: no unit
  expect_identical(app$get_value(input = "figure-unit"), "")
  expect_true(is.na(app$get_value(export = "figure-settings")$view$unit %||% NA))

  app$set_inputs(`figure-unit` = "log2 intensity")
  wait_for_figure_text(app, "log2 intensity")
  expect_identical(app$get_value(export = "figure-settings")$view$unit, "log2 intensity")

  # one unit for the fill, not per feature: it stays with another feature
  app$set_inputs(`figure-feature` = "Actb")
  wait_for_figure_text(app, "Actb")
  expect_identical(app$get_value(input = "figure-unit"), "log2 intensity")
  expect_match(app$get_text("#figure-figure"), "log2 intensity", fixed = TRUE)

  # the second feature has its own
  open_section(app, "Second feature")
  app$set_inputs(`figure-marker_feature` = "Gls")
  wait_for_settings(app, function(s) identical(s$view$marker_feature, "Gls"))
  app$set_inputs(`figure-marker_unit` = "log2 ratio")
  wait_for_figure_text(app, "log2 ratio")
  expect_identical(app$get_value(export = "figure-settings")$view$marker_unit, "log2 ratio")

  # emptied: no unit, the legend as before
  app$set_inputs(`figure-unit` = "")
  wait_for_settings(app, function(s) is.na(s$view$unit %||% NA))
  app$wait_for_js("!document.getElementById('figure-figure').textContent.includes('log2 intensity')")
  expect_match(app$get_text("#figure-figure"), "log2 ratio", fixed = TRUE)
})

test_that("Legend and Scale bar are two sections, each showing its settings only when ticked (#44)", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  open_section(app, "Legend")
  open_section(app, "Scale bar")
  legend_fields <- c("figure-legend_title", "figure-unit", "figure-legend_title_size_pt", "figure-legend_bar_length_mm")
  for (id in c(legend_fields, "figure-scale_bar_um", "figure-scale_bar_position")) expect_true(is_shown(app, id), label = id)

  app$set_inputs(`figure-legend` = FALSE)
  for (id in legend_fields) expect_false(is_shown(app, id), label = id)
  expect_true(is_shown(app, "figure-legend"))
  expect_true(is_shown(app, "figure-scale_bar_um"))
  app$set_inputs(`figure-scale_bar` = FALSE)
  expect_false(is_shown(app, "figure-scale_bar_um"))
  expect_false(is_shown(app, "figure-scale_bar_color"))
  expect_true(is_shown(app, "figure-scale_bar"))

  app$set_inputs(`figure-legend` = TRUE, `figure-scale_bar` = TRUE)
  for (id in c(legend_fields, "figure-scale_bar_um")) expect_true(is_shown(app, id), label = id)
})

test_that("the legend's sizes reach the figure, are kept for another feature, and the fitted height makes room (#44)", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  open_section(app, "Legend")
  # empty by default: the usual sizes
  sizes <- c("legend_title_size_pt", "legend_text_size_pt", "legend_bar_length_mm", "legend_bar_thickness_mm")
  s <- app$get_value(export = "figure-settings")
  for (name in sizes) expect_true(is.na(s$style[[name]] %||% NA), label = name)
  height <- app$get_value(input = "figure-height_mm")

  app$set_inputs(`figure-legend_bar_length_mm` = 40, `figure-legend_bar_thickness_mm` = 3, `figure-legend_title_size_pt` = 12)
  wait_for_settings(app, function(s) {
    isTRUE(s$style$legend_bar_length_mm == 40) && isTRUE(s$style$legend_bar_thickness_mm == 3) &&
      isTRUE(s$style$legend_title_size_pt == 12)
  })
  # the bar on screen: 40 mm long and 3 mm thick
  app$wait_for_js(paste(
    "(() => { const bar = document.querySelectorAll('#figure-figure svg image')[1];",
    "if (!bar) return false; const b = bar.getBoundingClientRect(); return Math.abs(b.height / b.width - 40 / 3) < 0.1; })()"
  ))

  # a bar longer than the image: the fitted height makes room for the legend
  app$set_inputs(`figure-legend_bar_length_mm` = 250)
  app$wait_for_js("Number(document.getElementById('figure-height_mm').value) > 250")
  expect_gt(app$get_value(input = "figure-height_mm"), height)

  # the sizes are the figure's, not the feature's: kept for another one
  app$set_inputs(`figure-feature` = "Actb")
  wait_for_settings(app, function(s) identical(s$view$feature, "Actb"))
  s <- app$get_value(export = "figure-settings")
  expect_equal(c(s$style$legend_bar_length_mm, s$style$legend_bar_thickness_mm, s$style$legend_title_size_pt), c(250, 3, 12))
  expect_equal(app$get_value(input = "figure-legend_bar_length_mm"), 250)

  # emptied: the usual size again, and the height follows the image again
  app$run_js("$('#figure-legend_bar_length_mm').val('').trigger('change')")
  wait_for_settings(app, function(s) is.na(s$style$legend_bar_length_mm %||% NA))
  app$wait_for_js(sprintf("Number(document.getElementById('figure-height_mm').value) === %s", height))
})

test_that("a second feature shows as a marker, with its own palette, range and legend title (#39)", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  open_section(app, "Second feature")
  markers <- function() app$get_js("document.querySelectorAll('#figure-figure svg circle[data-id]').length")
  none <- function(x) length(x) == 0 || is.na(x)
  expect_identical(markers(), 0L)
  expect_false(is_shown(app, "figure-marker_shape"))

  # Gls has a value for roi_1, 2, 3 and 5: a dot and its outline in each
  app$set_inputs(`figure-marker_feature` = "Gls")
  wait_for_settings(app, function(s) identical(s$view$marker_feature, "Gls"))
  app$wait_for_js("document.querySelectorAll('#figure-figure svg circle[data-id]').length === 8")
  expect_true(is_shown(app, "figure-marker_number_palette"))
  expect_true(is_shown(app, "figure-marker_shape"))
  expect_false(is_shown(app, "figure-marker_category_palette"))
  wait_for_figure_text(app, "Gls")

  # its own range and title, kept for Gls
  app$set_inputs(`figure-marker_color_min` = 0, `figure-marker_color_max` = 20, `figure-marker_legend_title` = "Gls site")
  wait_for_figure_text(app, "Gls site")
  wait_for_settings(app, function(s) identical(s$color_range, list(Gls = list(min = 0L, max = 20L))) ||
    identical(s$color_range, list(Gls = list(min = 0, max = 20))))
  expect_identical(app$get_value(export = "figure-settings")$legend_titles, list(Gls = "Gls site"))
  # the fill's fields are still Vim's
  expect_identical(app$get_js("document.getElementById('figure-color_min').value"), "")

  # a triangle, no outline: one shape per ROI
  app$set_inputs(`figure-marker_shape` = "triangle", `figure-marker_outline` = FALSE)
  wait_for_settings(app, function(s) s$style$marker_shape == "triangle" && none(s$style$marker_outline_color))
  app$wait_for_js("document.querySelectorAll('#figure-figure svg circle[data-id]').length === 0")

  # a category feature: its palette shows
  app$set_inputs(`figure-marker_feature` = "Grade")
  app$wait_for_js("document.getElementById('figure-marker_category_palette').closest('.shiny-input-container').offsetParent !== null")
  expect_false(is_shown(app, "figure-marker_number_palette"))

  # taken away: no marker
  app$set_inputs(`figure-marker_feature` = "")
  wait_for_settings(app, function(s) none(s$view$marker_feature))
  expect_false(is_shown(app, "figure-marker_shape"))

  # none of this sent the image again
  expect_identical(app$get_value(export = "figure-image_links"), 1L)
})

test_that("a legend title in italics, kept per feature, with the browser's italic font", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  open_section(app, "Legend")
  title_italic <- function(text) {
    sprintf(paste0(
      "Array.from(document.querySelectorAll('#figure-figure svg text'))",
      ".some(t => t.textContent === '%s' && getComputedStyle(t).fontStyle === 'italic')"
    ), text)
  }
  app$set_inputs(`figure-legend_italic` = TRUE)
  wait_for_settings(app, function(s) identical(unlist(s$italic_titles), "Vim"))
  app$wait_for_js(title_italic("Vim"))
  # the shipped italic face (fonts.css) is loaded, not one the browser makes up
  app$wait_for_js(paste0(
    "Array.from(document.fonts).some(f => f.family.replace(/\"/g, '') === 'Liberation Sans' && ",
    "f.style === 'italic' && f.status === 'loaded')"
  ))

  # another feature: its box is unticked; back to Vim: ticked again
  app$set_inputs(`figure-feature` = "Gls")
  app$wait_for_js("!document.getElementById('figure-legend_italic').checked")
  wait_for_figure_text(app, "Gls")
  expect_false(app$get_js(title_italic("Gls")))
  app$set_inputs(`figure-feature` = "Vim")
  app$wait_for_js("document.getElementById('figure-legend_italic').checked")
  app$wait_for_js(title_italic("Vim"))
})

test_that("ROIs without a value can be hidden, and the missing-value color is then hidden too", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim") # no value for roi_3; roi_6 has no table row
  open_section(app, "Colors")
  app$wait_for_js("document.querySelectorAll('#figure-figure svg [data-id]').length === 6")
  expect_true(is_shown(app, "figure-missing_color"))

  app$set_inputs(`figure-hide_missing` = TRUE)
  app$wait_for_js("document.querySelectorAll('#figure-figure svg [data-id]').length === 4")
  ids <- app$get_js("Array.from(document.querySelectorAll('#figure-figure svg [data-id]')).map(e => e.getAttribute('data-id'))")
  expect_setequal(unlist(ids), paste0("roi_", c(1, 2, 4, 5)))
  expect_false(is_shown(app, "figure-missing_color"))
  expect_true(app$get_value(export = "figure-settings")$style$hide_missing)

  app$set_inputs(`figure-hide_missing` = FALSE)
  app$wait_for_js("document.querySelectorAll('#figure-figure svg [data-id]').length === 6")
  expect_true(is_shown(app, "figure-missing_color"))
})

test_that("moving the image opacity slider sends nothing again, and a redraw keeps it", {
  app <- start_app()
  upload_all_fixtures(app)
  renders <- figure_renders(app)
  href <- figure_image_href(app)

  app$set_inputs(`figure-image_opacity` = 0.4)
  expect_identical(figure_image_opacity(app), "0.4")
  expect_identical(figure_renders(app), renders)
  expect_identical(figure_image_href(app), href)
  expect_identical(app$get_value(export = "figure-settings")$style$image_opacity, 0.4)

  # a style change draws the figure again, with the same image and opacity
  app$set_inputs(`figure-roi_opacity` = 0.5)
  expect_identical(figure_renders(app), renders + 1L)
  expect_identical(figure_image_opacity(app), "0.4")
  expect_identical(figure_image_href(app), href)
  expect_identical(app$get_value(export = "figure-image_links"), 1L)
  expect_identical(image_downloads(app), 1L)
})

test_that("invert and grayscale make the screen copy again, once each", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-invert` = TRUE)
  expect_identical(app$get_value(export = "figure-image_links"), 2L)
  app$set_inputs(`figure-grayscale` = TRUE)
  expect_identical(app$get_value(export = "figure-image_links"), 3L)
  expect_identical(image_downloads(app), 3L)
  # style changes after that do not
  app$set_inputs(`figure-legend` = FALSE, `figure-show_no_id` = FALSE)
  expect_identical(app$get_value(export = "figure-image_links"), 3L)
})

test_that("labels can be turned on, edited and placed anew", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  expect_false(grepl("roi_1", app$get_text("#figure-figure"), fixed = TRUE))

  open_section(app, "Labels")
  app$set_inputs(`figure-labels_show` = "id")
  wait_for_figure_text(app, "roi_1")
  expect_true(is_shown(app, "figure-label_text"))

  # the chosen label's text is shown, ready to edit
  app$set_inputs(`figure-label_roi` = "roi_2")
  app$wait_for_js("document.getElementById('figure-label_text').value === 'roi_2'")
  app$set_inputs(`figure-label_text` = "Tumor A")
  wait_for_figure_text(app, "Tumor A")
  expect_false(grepl("roi_2", app$get_text("#figure-figure"), fixed = TRUE))
  expect_identical(app$get_value(export = "figure-settings")$labels$texts, list(roi_2 = "Tumor A"))

  # an empty text hides the label; the automatic text brings it back
  app$set_inputs(`figure-label_text` = "")
  app$wait_for_js("!document.getElementById('figure-figure').innerText.includes('Tumor A')")
  expect_identical(app$get_value(export = "figure-settings")$labels$texts, list(roi_2 = ""))
  app$click("figure-label_reset")
  wait_for_figure_text(app, "roi_2")
  expect_identical(app$get_value(input = "figure-label_text"), "roi_2")

  # a new placement takes the next seed
  before <- app$get_value(export = "figure-settings")
  app$click("figure-label_new_placement")
  app$wait_for_js("document.getElementById('figure-label_seed').value === '2'")
  app$wait_for_value(export = "figure-settings", ignore = list(before))
  expect_identical(app$get_value(export = "figure-settings")$labels$seed, 2)
  expect_identical(app$get_value(export = "figure-image_links"), 1L)
})

test_that("\"Crop to this view\" after zooming shows only that area, drawn again from the full image", {
  app <- start_app()
  upload_all_fixtures(app)
  zoom_figure(app)
  app$click(selector = "#figure-crop_view_button")
  app$wait_for_js("document.getElementById('figure-crop_left').value !== '0'")

  crop <- app$get_value(export = "figure-settings")$view$crop
  # 2x zoom into the middle of the 200 x 200 px image: the middle half,
  # across too (only the image zooms, within its area, #37)
  expect_lt(abs((crop$x_min + crop$x_max) / 2 - 100), 10)
  expect_lt(abs((crop$y_min + crop$y_max) / 2 - 100), 10)
  expect_lt(abs((crop$y_max - crop$y_min) - 100), 10)
  expect_lt(abs((crop$x_max - crop$x_min) - 100), 10)
  # the fields show the crop
  edges <- vapply(c("left", "right", "bottom", "top"), function(e) app$get_value(input = paste0("figure-crop_", e)), numeric(1))
  expect_equal(unname(edges), unlist(crop, use.names = FALSE))

  # a new screen copy, cut from the full image: it has the crop's pixels
  expect_identical(app$get_value(export = "figure-image_links"), 2L)
  expect_equal(figure_image_size(app), c(crop$x_max - crop$x_min, crop$y_max - crop$y_min))
  # and the zoom is reset in the new drawing
  expect_false(grepl("scale", figure_zoom_transform(app)))

  app$click("figure-crop_reset")
  app$wait_for_js("document.getElementById('figure-crop_right').value === '200'")
  expect_null(app$get_value(export = "figure-settings")$view$crop)
  expect_equal(figure_image_size(app), c(200, 200))
})

test_that("the zoom is kept when the figure is drawn again for another feature or a style change", {
  app <- start_app()
  upload_all_fixtures(app)
  zoom_figure(app)
  view <- figure_view(app)
  expect_lt(view[2] - view[1], 0.9)

  # another feature: the same part of the image in view, zoom still on
  redraw_figure(app, `figure-feature` = "Actb")
  expect_lt(max(abs(figure_view(app) - view)), 0.01)
  expect_true(figure_zoom_on(app))

  # the ROI opacity draws the figure again too
  redraw_figure(app, `figure-roi_opacity` = 0.5)
  expect_lt(max(abs(figure_view(app) - view)), 0.01)
  expect_true(figure_zoom_on(app))

  # zooming in further goes on from the kept zoom, not from the whole image
  scroll_figure(app, 2)
  app$wait_for_js(sprintf(
    "const v = roiprotViewFractions(document.getElementById('figure-figure')); v.right - v.left < %f",
    0.9 * (view[2] - view[1])
  ))
  closer <- figure_view(app)
  expect_lt(abs((closer[1] + closer[2]) / 2 - (view[1] + view[2]) / 2), 0.05)

  # a crop shows another area: the zoom starts from the whole crop (zoom stays on)
  open_section(app, "Crop")
  app$set_inputs(`figure-crop_left` = 50, `figure-crop_right` = 150, `figure-crop_bottom` = 50, `figure-crop_top` = 150)
  id <- app$get_js("document.querySelector('#figure-figure svg').id")
  app$click("figure-crop_apply")
  app$wait_for_js(sprintf("document.querySelector('#figure-figure svg').id !== '%s'", id))
  Sys.sleep(0.5)
  expect_identical(app$get_value(export = "figure-settings")$view$crop, list(x_min = 50, x_max = 150, y_min = 50, y_max = 150))
  expect_false(grepl("scale", figure_zoom_transform(app)))
  expect_true(figure_zoom_on(app))
})

test_that("only the image zooms: the legend keeps its place and size, the image stays in its area (#37)", {
  app <- start_app()
  upload_all_fixtures(app)
  legend <- figure_legend_box(app)
  area <- figure_image_area(app)
  # unzoomed, the view is the whole image
  expect_lt(max(abs(figure_view(app) - c(0, 1, 0, 1))), 0.001)

  zoom_figure(app)
  # 2x into the middle: the middle half of the image, both ways
  expect_lt(max(abs(figure_view(app) - c(0.25, 0.75, 0.25, 0.75))), 0.01)
  # the legend and the image's area have not moved or changed size
  expect_lt(max(abs(figure_legend_box(app) - legend)), 0.5)
  expect_lt(max(abs(figure_image_area(app) - area)), 0.5)
  # the zoom is on the image's group, which holds the ROIs, labels and
  # scale bar, inside the group with the image's clip; not on the whole figure
  expect_identical(app$get_js("document.querySelector('#figure-figure svg g[id$=_rootg]').getAttribute('transform')"), NULL)
  expect_match(figure_zoom_transform(app), "scale\\(2")
  parts <- app$get_js(paste(
    "const z = document.querySelector('#figure-figure svg').__roiprotZoom;",
    "({clip: z.panel.getAttribute('clip-path') !== null,",
    "rois: z.inner.querySelectorAll('[data-id]').length === document.querySelectorAll('#figure-figure svg [data-id]').length,",
    "scale_bar: Array.from(z.inner.querySelectorAll('text')).some(t => /\\u00b5m/.test(t.textContent)),",
    "bar: z.panel.contains(document.querySelectorAll('#figure-figure svg image')[1])})"
  ))
  expect_identical(parts, list(clip = TRUE, rois = TRUE, scale_bar = TRUE, bar = FALSE))

  # hover still works on a zoomed ROI: the one in the middle of the view
  middle <- c((area[1] + area[3]) / 2, (area[2] + area[4]) / 2)
  roi <- app$get_js(sprintf("document.elementFromPoint(%f, %f).getAttribute('data-id')", middle[1], middle[2]))
  expect_type(roi, "character")
  browser <- app$get_chromote_session()
  browser$Input$dispatchMouseEvent(type = "mouseMoved", x = 1, y = 1)
  app$wait_for_js(sprintf(
    "getComputedStyle(document.querySelector(\"#figure-figure svg path[data-id='%s']\")).getPropertyValue('stroke') !== 'rgb(255, 212, 0)'", roi
  ))
  browser$Input$dispatchMouseEvent(type = "mouseMoved", x = middle[1], y = middle[2])
  app$wait_for_js(sprintf(
    "getComputedStyle(document.querySelector(\"#figure-figure svg path[data-id='%s']\")).getPropertyValue('stroke') === 'rgb(255, 212, 0)'", roi
  ))
  expect_match(app$get_js("Array.from(document.querySelectorAll('div[class^=\"tooltip_\"]')).map(d => d.innerHTML).join('')"), roi, fixed = TRUE)

  # "reset pan/zoom" shows the whole image again
  app$run_js("document.querySelector('#figure-figure .ggiraph-toolbar-icon-zoom_reset').dispatchEvent(new MouseEvent('click', {bubbles: true}))")
  app$wait_for_js("!/scale\\((?!1\\))/.test(roiprotZoomGroup(document.querySelector('#figure-figure svg')).getAttribute('transform') || '')")
  expect_lt(max(abs(figure_view(app) - c(0, 1, 0, 1))), 0.01)
  expect_lt(max(abs(figure_legend_box(app) - legend)), 0.5)
})

test_that("\"zoom with rectangle\" zooms the image to the dragged area, also when already zoomed (#37)", {
  app <- start_app()
  upload_all_fixtures(app)
  legend <- figure_legend_box(app)
  zoom_figure(app)
  before <- figure_view(app)

  # drag from a quarter to a half of the image's area, across and down
  a <- figure_image_area(app)
  from <- c(a[1] + 0.25 * (a[3] - a[1]), a[2] + 0.25 * (a[4] - a[2]))
  to <- c(a[1] + 0.5 * (a[3] - a[1]), a[2] + 0.5 * (a[4] - a[2]))
  app$run_js("document.querySelector('#figure-figure .ggiraph-toolbar-icon-zoom_rect').dispatchEvent(new MouseEvent('click', {bubbles: true}))")
  browser <- app$get_chromote_session()
  browser$Input$dispatchMouseEvent(type = "mouseMoved", x = from[1], y = from[2])
  browser$Input$dispatchMouseEvent(type = "mousePressed", x = from[1], y = from[2], button = "left", clickCount = 1)
  for (i in 1:4) {
    step <- from + (to - from) * i / 4
    browser$Input$dispatchMouseEvent(type = "mouseMoved", x = step[1], y = step[2], button = "left")
  }
  # the outline being dragged moves with the image
  expect_true(app$get_js("document.querySelector('#figure-figure .roiprot-zoom-image > g.dragrect') !== null"))
  browser$Input$dispatchMouseEvent(type = "mouseReleased", x = to[1], y = to[2], button = "left", clickCount = 1)
  app$wait_for_js(sprintf(
    "const v = roiprotViewFractions(document.getElementById('figure-figure')); v.right - v.left < %f",
    0.5 * (before[2] - before[1])
  ))
  Sys.sleep(0.5) # the zoom moves there in a short transition

  # in view: about the dragged part of what was in view (ggiraph fits the
  # rectangle to the figure's shape, so a little less of it)
  dragged <- c(before[1] + (before[2] - before[1]) * c(0.25, 0.5), before[3] + (before[4] - before[3]) * c(0.25, 0.5))
  view <- figure_view(app)
  expect_gt(view[1], dragged[1] - 0.01)
  expect_lt(view[2], dragged[2] + 0.01)
  expect_gt(view[3], dragged[3] - 0.01)
  expect_lt(view[4], dragged[4] + 0.01)
  expect_lt(abs((view[1] + view[2]) / 2 - mean(dragged[1:2])), 0.05)
  expect_lt(abs((view[3] + view[4]) / 2 - mean(dragged[3:4])), 0.05)
  expect_lt(max(abs(figure_legend_box(app) - legend)), 0.5)
})

test_that("if the zoom check failed, the whole figure zooms, as before (#37)", {
  app <- start_app(function() {
    library(roiprotbrowser)
    assign("zoom_image", FALSE, envir = roiprotbrowser:::screen_cache)
    run_app()
  })
  upload_all_fixtures(app)
  legend <- figure_legend_box(app)
  zoom_figure(app)
  expect_false(app$get_js("!!document.querySelector('#figure-figure svg').__roiprotZoom"))
  expect_match(app$get_js("document.querySelector('#figure-figure svg g[id$=_rootg]').getAttribute('transform')"), "scale\\(")
  # the legend zooms with the image
  expect_gt(max(abs(figure_legend_box(app) - legend)), 10)
})

test_that("the magnifier icon shows whether zoom is on, also after a redraw", {
  app <- start_app()
  upload_all_fixtures(app)
  off <- list(title = "activate pan/zoom", drop = FALSE, neutral = TRUE, lines = 1L)
  on <- list(title = "deactivate pan/zoom", drop = TRUE, neutral = FALSE, lines = 2L)
  expect_identical(figure_zoom_icon(app), off)

  click_zoom_button(app)
  expect_true(figure_zoom_on(app))
  expect_identical(figure_zoom_icon(app), on)

  # a new figure with zoom kept on shows it too
  redraw_figure(app, `figure-feature` = "Actb")
  expect_true(figure_zoom_on(app))
  expect_identical(figure_zoom_icon(app), on)

  click_zoom_button(app)
  expect_false(figure_zoom_on(app))
  expect_identical(figure_zoom_icon(app), off)
  redraw_figure(app, `figure-roi_opacity` = 0.5)
  expect_false(figure_zoom_on(app))
  expect_identical(figure_zoom_icon(app), off)
})

test_that("a height typed while the fitted height changes is kept, and the width follows it", {
  app <- start_app()
  upload_all_fixtures(app)
  wait_for_settings(app, function(s) s$style$height_mm > 100)
  feature <- app$get_value(input = "figure-feature")
  # both arrive together: the legend's change makes a new fitted height
  app$set_inputs(`figure-legend` = FALSE, `figure-height_mm` = 90)
  width <- fit_width_mm(fixture_dataset(), settings_for(feature, style = list(legend = FALSE, height_mm = 90)))
  wait_for_settings(app, function(s) isFALSE(s$style$legend) && identical(s$style$width_mm, width))
  app$wait_for_idle()
  expect_identical(app$get_value(export = "figure-settings")$style$height_mm, 90)
  expect_identical(app$get_value(input = "figure-height_mm"), 90L)
  expect_true(app$get_value(input = "figure-height_auto"))
})

test_that("with the ratio locked, the size typed last stays and the other follows", {
  app <- start_app()
  upload_all_fixtures(app)
  expect_true(app$get_value(input = "figure-height_auto"))
  expect_match(app$get_text("#figure-height_auto + span, label:has(#figure-height_auto)"), "Lock the ratio to the image", fixed = TRUE)
  feature <- app$get_value(input = "figure-feature")
  d <- fixture_dataset()
  fitted <- function(crop = NULL, width = 180) {
    fit_height_mm(d, settings_for(feature, view = list(crop = crop), style = list(width_mm = width)))
  }
  fitted_width <- function(height, crop = NULL) {
    fit_width_mm(d, settings_for(feature, view = list(crop = crop), style = list(height_mm = height)))
  }
  size_shown <- function() unlist(app$get_value(export = "figure-settings")$style[c("width_mm", "height_mm")])
  # from the start: the square image and the legend
  app$wait_for_js(sprintf("document.getElementById('figure-height_mm').value === '%d'", fitted()))
  expect_identical(size_shown(), c(width_mm = 180, height_mm = fitted()))

  # a typed crop, twice as tall as wide: the height follows
  app$set_inputs(`figure-crop_left` = 0, `figure-crop_right` = 50, `figure-crop_bottom` = 0, `figure-crop_top` = 100)
  app$click("figure-crop_apply")
  crop <- list(x_min = 0, x_max = 50, y_min = 0, y_max = 100)
  expect_identical(app$get_value(export = "figure-settings")$view$crop, crop)
  expect_equal(figure_image_size(app), c(50, 100))
  app$wait_for_js(sprintf("document.getElementById('figure-height_mm').value === '%d'", fitted(crop)))
  expect_gt(fitted(crop), 150)
  expect_identical(size_shown(), c(width_mm = 180, height_mm = fitted(crop)))

  # a typed height stays, the lock stays on, and the width follows
  app$set_inputs(`figure-height_mm` = 120)
  app$wait_for_js(sprintf("document.getElementById('figure-width_mm').value === '%d'", fitted_width(120, crop)))
  wait_for_settings(app, function(s) identical(s$style$height_mm, 120) && identical(s$style$width_mm, fitted_width(120, crop)))
  expect_true(app$get_value(input = "figure-height_auto"))
  # the image fills the figure: no more than rounding to whole mm between them
  expect_lte(abs(fitted(crop, fitted_width(120, crop)) - 120), 1)
  # a new shape: the height stays, the width follows
  app$click("figure-crop_reset")
  app$wait_for_js(sprintf("document.getElementById('figure-width_mm').value === '%d'", fitted_width(120)))
  expect_identical(app$get_value(input = "figure-height_mm"), 120L)
  wait_for_settings(app, function(s) identical(s$style$width_mm, fitted_width(120)))
  expect_identical(size_shown()[["height_mm"]], 120)

  # a typed width: the height follows again
  app$set_inputs(`figure-width_mm` = 150)
  app$wait_for_js(sprintf("document.getElementById('figure-height_mm').value === '%d'", fitted(width = 150)))
  wait_for_settings(app, function(s) identical(s$style$width_mm, 150) && identical(s$style$height_mm, fitted(width = 150)))

  # unlocked, both are free: the image keeps its shape, with empty space
  app$set_inputs(`figure-height_auto` = FALSE)
  app$set_inputs(`figure-height_mm` = 60)
  wait_for_settings(app, function(s) identical(s$style$height_mm, 60))
  app$wait_for_idle()
  expect_identical(size_shown(), c(width_mm = 150, height_mm = 60))
  expect_identical(app$get_value(input = "figure-width_mm"), 150L)

  # locked again: the height typed last stays, the width follows
  app$set_inputs(`figure-height_auto` = TRUE)
  app$wait_for_js(sprintf("document.getElementById('figure-width_mm').value === '%d'", fitted_width(60)))
  wait_for_settings(app, function(s) identical(s$style$width_mm, fitted_width(60)) && identical(s$style$height_mm, 60))

  # edges that cannot be used: a problem message, and the crop stays
  app$set_inputs(`figure-crop_left` = 80, `figure-crop_right` = 20)
  app$click("figure-crop_apply")
  expect_match(app$get_text("#figure-messages"), "The crop needs left below right", fixed = TRUE)
  expect_null(app$get_value(export = "figure-settings")$view$crop)
})

test_that("a typed value that cannot be used is a problem message, and the figure stays", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-width_mm` = 0)
  app$wait_for_js("document.getElementById('figure-messages').innerText.includes('figure width must be')")
  expect_match(app$get_text("#figure-messages"), "The figure width must be a number from 10 to 1,000.", fixed = TRUE)
  expect_identical(figure_roi_count(app), 6L)
  expect_identical(app$get_value(export = "figure-settings")$style$width_mm, 180)

  app$set_inputs(`figure-width_mm` = 120)
  app$wait_for_js("!document.getElementById('figure-messages').innerText.includes('figure width must be')")
  expect_identical(app$get_value(export = "figure-settings")$style$width_mm, 120)
})

test_that("a feature can be switched between numbers and categories", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  expect_identical(app$get_value(input = "figure-feature_type"), "number")
  expect_false(grepl("2.1", app$get_text("#figure-figure"), fixed = TRUE))

  # as categories, the legend lists each value
  open_section(app, "Colors")
  app$set_inputs(`figure-feature_type` = "category")
  wait_for_figure_text(app, "2.1")
  expect_true(is_shown(app, "figure-category_palette"))
  expect_false(is_shown(app, "figure-number_palette"))

  # text values cannot be numbers: the switch is not made, with a warning
  app$set_inputs(`figure-feature` = "Grade")
  app$set_inputs(`figure-feature_type` = "number")
  app$wait_for_js("document.getElementById('figure-messages').innerText.includes('Grade')")
  expect_match(app$get_text("#figure-messages"), "Please check", fixed = TRUE)
  app$wait_for_js("document.querySelector('input[name=\"figure-feature_type\"]:checked').value === 'category'")

  # Vim stays a category when coming back
  app$set_inputs(`figure-feature` = "Vim")
  app$wait_for_js("document.querySelector('input[name=\"figure-feature_type\"]:checked').value === 'category'")
  expect_identical(app$get_value(export = "figure-image_links"), 1L)
})

test_that("a color range and legend title typed just before the category switch are kept (#38)", {
  app <- start_app()
  upload_all_fixtures(app)
  app$set_inputs(`figure-feature` = "Vim")
  open_section(app, "Colors")
  open_section(app, "Legend")
  app$wait_for_js("document.getElementById('figure-legend_title').placeholder === 'Vim'")
  # count every time the app writes into the fields from now on
  app$run_js("
    window.typedFieldUpdates = 0;
    $(document).on('shiny:updateinput', e => {
      if (['figure-color_min', 'figure-color_max', 'figure-legend_title'].includes(e.target.id)) window.typedFieldUpdates++;
    });
  ")
  # the switch comes before the app has kept what was typed (it waits
  # 600 ms after typing); the new dataset must not empty the fields
  app$set_inputs(`figure-color_min` = 0, `figure-color_max` = 2000, wait_ = FALSE)
  app$set_inputs(`figure-legend_title` = "Vimentin", wait_ = FALSE)
  app$set_inputs(`figure-feature_type` = "category")
  wait_for_figure_text(app, "Vimentin")
  app$wait_for_idle(duration = 1500)
  expect_identical(app$get_js("window.typedFieldUpdates"), 0L)
  expect_identical(app$get_value(input = "figure-legend_title"), "Vimentin")
  s <- app$get_value(export = "figure-settings")
  expect_identical(s$legend_titles, list(Vim = "Vimentin"))
  expect_identical(s$color_range, list(Vim = list(min = 0, max = 2000)))
})

test_that("a label text being typed is never written over by the app", {
  app <- start_app()
  upload_all_fixtures(app)
  open_section(app, "Labels")
  app$set_inputs(`figure-labels_show` = "id")
  app$set_inputs(`figure-label_roi` = "roi_2")
  app$wait_for_js("document.getElementById('figure-label_text').value === 'roi_2'")
  # count every time the app writes into the field from now on
  app$run_js("
    window.labelTextUpdates = 0;
    $(document).on('shiny:updateinput', e => { if (e.target.id === 'figure-label_text') window.labelTextUpdates++; });
  ")
  app$set_inputs(`figure-label_text` = "Tum")
  wait_for_figure_text(app, "Tum")
  app$wait_for_idle()
  expect_identical(app$get_js("window.labelTextUpdates"), 0L)

  # picking another label fills the field with its text; coming back
  # shows the edit
  app$set_inputs(`figure-label_roi` = "roi_3")
  app$wait_for_js("document.getElementById('figure-label_text').value === 'roi_3'")
  app$set_inputs(`figure-label_roi` = "roi_2")
  app$wait_for_js("document.getElementById('figure-label_text').value === 'Tum'")
})

test_that("a hovered ROI gets a thin yellow outline that stays thin when zoomed", {
  app <- start_app()
  upload_all_fixtures(app)
  hover_roi(app, "roi_1")
  style <- function(prop) app$get_js(sprintf(
    "getComputedStyle(document.querySelector(\"#figure-figure svg path[data-id='roi_1']\")).getPropertyValue('%s')", prop
  ))
  expect_identical(style("stroke"), "rgb(255, 212, 0)")
  expect_identical(style("stroke-width"), "1.5px")
  expect_identical(style("vector-effect"), "non-scaling-stroke")
})
