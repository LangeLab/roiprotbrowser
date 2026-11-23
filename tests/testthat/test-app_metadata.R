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
