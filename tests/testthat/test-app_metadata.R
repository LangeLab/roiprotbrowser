# Feature metadata (#21), in a headless browser with the made-up
# files. No screenshots or recorded values are kept: each test checks what
# the page shows.

test_that("feature metadata is uploaded, its ID column shown and changeable", {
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

# The Filter features table's rows as shown: the first cell of each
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

test_that("the Filter features table opens with the metadata; a row click shows its feature, with the way back", {
  app <- start_app()
  upload_fixtures(
    app, image = "image.png", rois = "rois.geojson", project = "project.qpproj", table = "spectronaut_report.tsv"
  )
  wait_for_figure_text(app, "Gls (P00001;P00001-2)")
  # closed at first, with a line on how to add feature metadata
  expect_false(feature_panel_open(app))
  expect_match(app$get_js("document.querySelector('.roiprot-feature-table-empty').textContent"), "upload feature metadata", fixed = TRUE)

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

test_that("the Filter features table sorts, searches and shows the columns picked", {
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
  app$set_inputs(`features-columns` = c("Protein group (feature metadata)", "p-value", "Protein group"))
  app$wait_for_js("Array.from(document.querySelectorAll('#features-table thead th')).length === 4")
  expect_identical(feature_table_headers(app), c("Feature", "Protein group (feature metadata)", "p-value", "Protein group"))
})

# Adds a filter condition in the Filter features table's sidebar
add_condition <- function(app, column, op = NULL, value = NULL, values = NULL) {
  app$set_inputs(`features-filter_column` = column)
  if (!is.null(values)) {
    # the values to keep are loaded from the server (selectize, server =
    # TRUE): until they are there the browser drops what is set, the server
    # gets no values and the condition is added with none, which keeps every
    # feature. The options win the race when this file runs on its own and
    # lose it in a full suite run, where this timed out (#21)
    app$wait_for_js(sprintf(
      "(() => { const s = $('#features-filter_values')[0].selectize; return !!s && %s.every(v => v in s.options); })()",
      paste0("['", paste(values, collapse = "', '"), "']")
    ))
    app$set_inputs(`features-filter_values` = values)
  }
  if (!is.null(op)) app$set_inputs(`features-filter_op` = op, `features-filter_value` = value)
  app$click("features-filter_add")
  app$wait_for_idle()
}
# The features the feature search offers: loaded from the server as when
# the user types, here with nothing typed
feature_search_options <- function(app) {
  app$run_js("var s = $('#figure-feature')[0].selectize; s.loadedSearches = {}; s.onSearchChange('');")
  app$wait_for_idle()
  sort(unlist(app$get_js("Object.keys($('#figure-feature')[0].selectize.options)")))
}

test_that("the filter narrows the Filter features table and the feature search, not the map (#21)", {
  app <- start_app()
  upload_fixtures(
    app, image = "image.png", rois = "rois.geojson", project = "project.qpproj", table = "spectronaut_report.tsv",
    metadata = "feature_metadata.csv"
  )
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 5", timeout = 30000)
  app$wait_for_idle(1500)
  renders <- app$get_value(export = "figure-figure_renders")

  # a number column: below a value
  add_condition(app, "p-value", "below", 0.05)
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 2")
  expect_identical(unlist(feature_table_rows(app)), c("Gls (P00001;P00001-2)", "Vim"))
  expect_identical(app$get_js("document.querySelector('.roiprot-filter-conditions li').innerText.trim()"), "p-value below 0.05")
  expect_identical(trimws(app$get_text(".roiprot-filter-count")), "2 of 5 features pass the filter.")
  # the feature shown passes: no note
  expect_identical(app$get_js("document.querySelector('.roiprot-filter-note') === null"), TRUE)

  # a text column: values to keep; the feature shown no longer passes, and stays
  add_condition(app, "Pathway", values = "Cytoskeleton")
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 1")
  expect_identical(unlist(feature_table_rows(app)), "Vim")
  expect_identical(trimws(app$get_text(".roiprot-filter-count")), "1 of 5 features pass the filter.")
  expect_match(
    app$get_text(".roiprot-filter-note"),
    "The feature on the map, Gls (P00001;P00001-2), does not pass the filter.", fixed = TRUE
  )
  expect_identical(app$get_value(export = "figure-settings")$view$feature, "Gls (P00001;P00001-2)")
  # the feature search: the features that pass, and the one shown
  expect_identical(feature_search_options(app), sort(c("Gls (P00001;P00001-2)", "Vim")))
  # filtering never draws the figure again
  expect_identical(app$get_value(export = "figure-figure_renders"), renders)

  # the cross removes a condition
  app$run_js("document.querySelectorAll('.roiprot-filter-remove')[0].click()")
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 2")
  expect_identical(unlist(feature_table_rows(app)), c("Vim", "Actb"))

  # further from 0 than: both directions
  app$run_js("document.querySelectorAll('.roiprot-filter-remove')[0].click()")
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 5")
  expect_identical(app$get_js("document.querySelector('.roiprot-filter-count') === null"), TRUE)
  add_condition(app, "log2 fold change", "further", 0.2)
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 3")
  expect_identical(unlist(feature_table_rows(app)), c("Gls (P00001;P00001-2)", "Gls (P00002)", "Vim"))

  # a number condition without a number is not added
  add_condition(app, "p-value", "above", NA)
  expect_identical(trimws(app$get_text(".roiprot-filter-problem")), "Please type a number for this condition.")
  expect_identical(length(unlist(app$get_js("Array.from(document.querySelectorAll('.roiprot-filter-conditions li')).map(x => x.innerText)"))), 1L)
})

test_that("a filter that passes nothing leaves the table empty, and the rows come back (#21)", {
  app <- start_app()
  upload_fixtures(
    app, image = "image.png", rois = "rois.geojson", project = "project.qpproj", table = "spectronaut_report.tsv",
    metadata = "feature_metadata.csv"
  )
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 5", timeout = 30000)

  # nothing passes: the table has no rows, and DT sends no row numbers
  add_condition(app, "p-value", "below", 0.0001)
  app$wait_for_js("document.querySelector('.roiprot-filter-count').innerText.trim() === '0 of 5 features pass the filter.'")
  expect_identical(app$get_js("document.querySelectorAll('#features-table tbody td.dataTables_empty').length"), 1L)
  expect_null(app$get_value(input = "features-table_rows_all"))

  # another condition: the rows are sent again (they were not, #21)
  app$run_js("document.querySelectorAll('.roiprot-filter-remove')[0].click()")
  add_condition(app, "p-value", "below", 0.05)
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 2")
  expect_identical(unlist(feature_table_rows(app)), c("Gls (P00001;P00001-2)", "Vim"))

  # and with the condition taken away
  app$run_js("document.querySelectorAll('.roiprot-filter-remove')[0].click()")
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 5")
  expect_identical(unlist(feature_table_rows(app))[1], "Gls (P00001;P00001-2)")
})

test_that("the filtered features are added to the batch list, keeping those in it (#21)", {
  app <- start_app()
  upload_fixtures(
    app, image = "image.png", rois = "rois.geojson", project = "project.qpproj", table = "spectronaut_report.tsv",
    metadata = "feature_metadata.csv"
  )
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 5", timeout = 30000)
  # no filter: no button
  expect_false(app$get_js("document.getElementById('features-add_batch').offsetParent !== null"))

  app$set_inputs(`export-batch_features` = "Actb")
  wait_for_export_settings(app, function(s) identical(s$batch$features, "Actb"))
  add_condition(app, "p-value", "below", 0.05)
  app$wait_for_js("document.getElementById('features-add_batch').offsetParent !== null")
  app$click("features-add_batch")
  wait_for_export_settings(app, function(s) identical(s$batch$features, c("Actb", "Gls (P00001;P00001-2)", "Vim")))
  app$wait_for_js("document.getElementById('features-batch_note').innerText.length > 0")
  expect_identical(
    trimws(app$get_text("#features-batch_note")),
    "The 2 filtered features are in the batch export, under Export (\"Download as zip\" makes one figure each)."
  )
  # the line goes when the filter changes
  add_condition(app, "Pathway", values = "Cytoskeleton")
  app$wait_for_js("document.getElementById('features-batch_note').innerText.trim() === ''")
})

test_that("Download the filtered features gives the rows as shown: filtered, searched and sorted, with all columns (#21)", {
  app <- start_app()
  upload_fixtures(
    app, image = "image.png", rois = "rois.geojson", project = "project.qpproj", table = "spectronaut_report.tsv",
    metadata = "feature_metadata.csv"
  )
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 5", timeout = 30000)
  add_condition(app, "Pathway", values = c("Cytoskeleton", "Glutamine metabolism"))
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 4")
  # sorted by p-value, largest first; searched for Gls
  feature_table_js(app, ".order([2, 'desc'])")
  app$wait_for_js("document.querySelector('#features-table tbody tr td').innerText === 'Gls (P00002)'")
  feature_table_js(app, ".search('gls')")
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 2")
  app$wait_for_idle()

  path <- app$get_download("features-download")
  expect_true(startsWith(basename(path), "roiprot-features-") && endsWith(basename(path), ".csv"))
  back <- utils::read.csv(path, check.names = FALSE, fileEncoding = "UTF-8-BOM", na.strings = "")
  expect_identical(back$Feature, c("Gls (P00002)", "Gls (P00001;P00001-2)"))
  # all columns, also those hidden
  expect_identical(
    names(back),
    c("Feature", "Protein group (feature metadata)", "Gene (feature metadata)", "log2 fold change", "p-value", "Pathway", "Gene", "Protein group")
  )
})

test_that("the feature metadata, its ID column and the filter come back with saved work (#21)", {
  app <- start_app()
  upload_fixtures(
    app, image = "image.png", rois = "rois.geojson", project = "project.qpproj", table = "spectronaut_report.tsv",
    metadata = "feature_metadata.csv"
  )
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 5", timeout = 30000)
  app$set_inputs(`dataset-metadata_column` = "Gene")
  app$wait_for_js("document.getElementById('figure-messages').innerText.includes('the column set by hand, \"Gene\"')")
  # by gene, both Gls proteins get the first Gls row (p-value 0.001)
  add_condition(app, "p-value", "below", 0.05)
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 3")
  # a filter is work: the browser warns before the tab is closed
  app$wait_for_js("window.roiprotUnsavedWork === true")
  app$set_inputs(`save-type` = "everything")
  file <- app$get_download("save-save")
  expect_true("metadata.csv" %in% zip::zip_list(file)$filename)
  app$stop()

  app <- start_app()
  app$upload_file(`save-open` = file)
  app$wait_for_js("document.querySelectorAll('#features-table tbody tr').length === 3", timeout = 30000)
  expect_match(app$get_text("#upload-metadata_status"), "From your saved work: \"feature_metadata.csv\"", fixed = TRUE)
  expect_identical(app$get_value(input = "dataset-metadata_column"), "Gene")
  expect_identical(app$get_js("document.querySelector('.roiprot-filter-conditions li').innerText.trim()"), "p-value below 0.05")
  app$wait_for_idle()
  expect_false(app$get_js("window.roiprotUnsavedWork"))
})
