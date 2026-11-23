# A feature metadata table (#21), in a headless browser with the made-up
# files. No screenshots or recorded values are kept: each test checks what
# the page shows.

test_that("a feature metadata table is uploaded, its ID column shown and changeable", {
  app <- start_app()
  upload_fixtures(
    app, image = "image.png", rois = "rois.geojson", project = "project.qpproj", table = "spectronaut_report.tsv"
  )
  wait_for_figure_text(app, "Gls (P00001;P00001-2)")
  expect_true(is_shown(app, "upload-metadata"))
  expect_false(is_shown(app, "dataset-metadata_column"))

  upload_fixtures(app, metadata = "feature_metadata.csv")
  app$wait_for_js("document.getElementById('figure-messages').innerText.includes('Feature metadata: the column')")
  expect_match(
    app$get_text("#figure-messages"),
    "Feature metadata: the column \"Protein group\" matched 4 of 5 features, by protein group (PG.ProteinGroups).",
    fixed = TRUE
  )
  expect_match(app$get_text("#figure-messages"), "1 feature metadata row matches no feature (P99999).", fixed = TRUE)
  expect_true(is_shown(app, "dataset-metadata_column"))
  expect_identical(app$get_value(input = "dataset-metadata_column"), "Protein group")

  app$set_inputs(`dataset-metadata_column` = "Gene")
  app$wait_for_js("document.getElementById('figure-messages').innerText.includes('the column set by hand, \"Gene\"')")
  expect_identical(app$get_value(input = "dataset-metadata_column"), "Gene")
  # the map is not changed by it
  expect_identical(figure_roi_count(app), 6L)
})

# The feature table's rows as shown: the first cell of each
feature_table_rows <- function(app) {
  app$get_js("Array.from(document.querySelectorAll('#features-table tbody tr td:first-child')).map(td => td.innerText)")
}
feature_table_headers <- function(app) {
  unlist(app$get_js("Array.from(document.querySelectorAll('#features-table thead th')).map(th => th.innerText)"))
}
feature_panel_open <- function(app) {
  !app$get_js("document.getElementById('features-panel').closest('.bslib-sidebar-layout').classList.contains('sidebar-collapsed')")
}
# A click on a row of the table (DT selects on the mouse going down)
click_feature_row <- function(app, i) {
  app$run_js(sprintf(
    "var r = document.querySelectorAll('#features-table tbody tr')[%d]; ['mousedown', 'mouseup', 'click'].forEach(t => r.dispatchEvent(new MouseEvent(t, {bubbles: true})))",
    i - 1L
  ))
}
# The table drawn by DataTables, sorted or searched
feature_table_js <- function(app, call) {
  app$run_js(sprintf("$('#features-table table.dataTable').DataTable()%s.draw()", call))
}

test_that("the feature table opens with the metadata; a row click shows its feature, with the way back", {
  app <- start_app()
  upload_fixtures(
    app, image = "image.png", rois = "rois.geojson", project = "project.qpproj", table = "spectronaut_report.tsv"
  )
  wait_for_figure_text(app, "Gls (P00001;P00001-2)")
  # closed at first, with a line on how to add a metadata table
  expect_false(feature_panel_open(app))
  expect_match(app$get_js("document.querySelector('.roiprot-feature-table-empty').textContent"), "upload a feature metadata table", fixed = TRUE)

  upload_fixtures(app, metadata = "feature_metadata.csv")
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 5", timeout = 30000)
  expect_true(feature_panel_open(app))
  expect_identical(unlist(feature_table_rows(app)), c("Gls (P00001;P00001-2)", "Gls (P00002)", "P00003", "Vim", "Actb"))
  expect_identical(feature_table_headers(app), c("Feature", "log2 fold change", "p-value", "Pathway", "Gene", "Protein group"))
  # the row of the feature shown is selected
  app$wait_for_js("document.querySelector('#features-table tbody tr.selected') !== null")
  expect_identical(app$get_js("document.querySelector('#features-table tbody tr.selected td').innerText"), "Gls (P00001;P00001-2)")

  # a click on Vim's row: the map shows Vim, with the way back
  click_feature_row(app, 4)
  wait_for_settings(app, function(s) identical(s$view$feature, "Vim"))
  app$wait_for_js("document.querySelector('.roiprot-back-link') !== null")
  expect_match(app$get_text(".roiprot-back-link"), "Back to Gls (P00001;P00001-2)", fixed = TRUE)
  app$run_js("document.querySelector('.roiprot-back-link').click()")
  wait_for_settings(app, function(s) identical(s$view$feature, "Gls (P00001;P00001-2)"))
  app$wait_for_js("document.querySelector('#features-table tbody tr.selected td').innerText === 'Gls (P00001;P00001-2)'")

  # a feature picked in the search: its row is selected
  app$set_inputs(`figure-feature` = "Actb")
  app$wait_for_js("document.querySelector('#features-table tbody tr.selected td').innerText === 'Actb'")
})

test_that("the feature table sorts, searches and shows the columns picked", {
  app <- start_app()
  upload_fixtures(
    app, image = "image.png", rois = "rois.geojson", project = "project.qpproj", table = "spectronaut_report.tsv",
    metadata = "feature_metadata.csv"
  )
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 5", timeout = 30000)

  # sorted by p-value, smallest first (P00003 has none)
  feature_table_js(app, ".order([2, 'asc'])")
  app$wait_for_js("Array.from(document.querySelectorAll('#features-table tbody tr td:first-child')).map(td => td.innerText).filter(x => x !== 'P00003').join('|') === 'Gls (P00001;P00001-2)|Vim|Actb|Gls (P00002)'")
  rows <- unlist(feature_table_rows(app))
  expect_identical(rows[rows != "P00003"], c("Gls (P00001;P00001-2)", "Vim", "Actb", "Gls (P00002)"))

  # searched by name
  feature_table_js(app, ".search('vim')")
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 1")
  expect_identical(unlist(feature_table_rows(app)), "Vim")
  feature_table_js(app, ".search('')")

  # columns: Pathway and Gene hidden, the ID column shown
  app$set_inputs(`features-columns` = c("Protein group (your table)", "p-value", "Protein group"))
  app$wait_for_js("Array.from(document.querySelectorAll('#features-table thead th')).length === 4")
  expect_identical(feature_table_headers(app), c("Feature", "Protein group (your table)", "p-value", "Protein group"))
})
