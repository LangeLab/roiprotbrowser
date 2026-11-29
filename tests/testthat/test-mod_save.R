test_that("every saved style and label setting has a control in the page to put it back", {
  page <- as.character(htmltools::renderTags(htmltools::tagList(
    mod_figure_style_ui("figure"), mod_figure_controls_ui("figure"), mod_figure_size_ui("figure"), mod_export_ui("export")
  ))$html)
  has_input <- function(id) grepl(sprintf("id=\"%s\"", id), page, fixed = TRUE)

  content <- fixture_saved_work("settings")
  controls <- saved_controls(content)
  ids <- vapply(controls, `[[`, "", "id")
  for (id in ids) expect_true(has_input(paste0("figure-", id)), label = id)
  # the style settings put back elsewhere: the width and height (with the
  # ratio lock), and the dpi and file format by the export
  by_export <- c("dpi", "export_format")
  # the marker's outline: a box and a color, as the label outline (#39)
  expect_setequal(
    c(names(style_controls()$style), "width_mm", "height_mm", by_export, "marker_outline_color"),
    names(figure_settings()$style)
  )
  expect_true(has_input("figure-marker_outline"))
  expect_true(has_input("figure-marker_outline_color"))
  expect_true(has_input("figure-width_mm"))
  expect_true(has_input("figure-height_mm"))
  for (id in by_export) expect_true(has_input(paste0("export-", id)), label = id)
  expect_true(has_input("figure-height_auto"))
  # labels: all but the edited texts (put back as data)
  expect_setequal(
    c(names(style_controls()$labels), "halo_color", "texts"), names(figure_settings()$labels)
  )

  values <- stats::setNames(lapply(controls, `[[`, "value"), ids)
  expect_identical(values$number_palette, "magma")
  expect_identical(values$label_font, "Liberation Serif")
  expect_true(values$label_halo)
  expect_identical(values$label_halo_color, "black")
  expect_identical(values$label_seed, 7)
})

test_that("a style file sets only the look", {
  ids <- vapply(saved_controls(fixture_saved_work("style")), `[[`, "", "id")
  expect_false(any(c("labels_show", "label_seed") %in% ids))
  expect_true(all(c("label_font", "label_font_size_pt", "label_color", "label_halo", "number_palette") %in% ids))
  # no outline around the letters: the box is turned off, its color kept
  s <- figure_settings(labels = list(halo_color = NA))
  ids <- vapply(saved_controls(list(labels = s$labels)), `[[`, "", "id")
  expect_true("label_halo" %in% ids)
  expect_false("label_halo_color" %in% ids)
  # the marker's outline (#39): the same, with its shape and palettes
  marker <- function(style) {
    controls <- saved_controls(list(style = figure_settings(style = style)$style))
    stats::setNames(lapply(controls, `[[`, "value"), vapply(controls, `[[`, "", "id"))
  }
  none <- marker(list(marker_outline_color = NA))
  expect_false(none$marker_outline)
  expect_false("marker_outline_color" %in% names(none))
  white <- marker(list(marker_outline_color = "white", marker_shape = "diamond", marker_number_palette = "PuOr"))
  expect_true(white$marker_outline)
  expect_identical(white$marker_outline_color, "white")
  expect_identical(white$marker_shape, "diamond")
  expect_identical(white$marker_number_palette, "PuOr")
})

test_that("saved files are named by what they hold and the day", {
  day <- as.Date("2026-11-01")
  expect_identical(saved_file_name("settings", day), "roiprot-settings-2026-11-01.json")
  expect_identical(saved_file_name("style", day), "roiprot-style-2026-11-01.json")
  expect_identical(saved_file_name("everything", day), "roiprot-work-2026-11-01.zip")
})

test_that("saved work with \"Legend and scale bar\" open opens both of its new sections (#44)", {
  expect_identical(renamed_sections(c("Colors", "Legend and scale bar", "Labels")), c("Colors", "Legend", "Scale bar", "Labels"))
  expect_identical(renamed_sections(c("Legend", "Legend and scale bar")), c("Legend", "Scale bar"))
  expect_identical(renamed_sections(character()), character())
  # every section saved now is a section of the page
  page <- as.character(htmltools::renderTags(mod_figure_style_ui("figure"))$html)
  for (title in c("Legend", "Scale bar")) expect_match(page, sprintf("data-value=\"%s\"", title), fixed = TRUE)
  expect_false(grepl("Legend and scale bar", page, fixed = TRUE))
})
