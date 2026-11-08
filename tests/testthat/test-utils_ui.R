test_that("download_button() has the words to show and a status line below it", {
  ui <- download_button("export-download", "Download the figure", "Making the figure.")
  link <- htmltools::tagQuery(tags$div(ui))$find("a#export-download")
  expect_identical(link$length(), 1L)
  expect_true(link$hasClass("shiny-download-link"))
  expect_identical(link$selectedTags()[[1]]$attribs[["data-busy-text"]], "Making the figure.")

  status <- htmltools::tagQuery(tags$div(ui))$find("#export-download_busy")
  expect_identical(status$length(), 1L)
  expect_identical(status$selectedTags()[[1]]$attribs$role, "status")
  # no words until a click
  expect_identical(status$find(".roiprot-download-busy-text")$selectedTags()[[1]]$children, list())
})
