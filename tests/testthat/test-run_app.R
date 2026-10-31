test_that("run_app() builds a Shiny app", {
  app <- run_app()
  expect_s3_class(app, "shiny.appobj")
})
