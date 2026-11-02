test_that("run_app() builds a Shiny app", {
  app <- run_app()
  expect_s3_class(app, "shiny.appobj")
})

# The page the app sends to a browser that opens it.
first_page <- function(app) {
  ui <- environment(app$httpHandler)$ui
  page <- if (is.function(ui)) ui(list(QUERY_STRING = "")) else ui
  htmltools::renderTags(page)$html
}

test_that("without APP_PASSWORD, or with an empty one, the app opens directly", {
  withr::local_envvar(APP_PASSWORD = NA)
  expect_identical(app_password(), "")
  page <- first_page(run_app())
  expect_match(page, "id=\"upload-image\"", fixed = TRUE)
  expect_no_match(page, "auth-user_id", fixed = TRUE)
  expect_identical(locked_ui(app_ui, ""), app_ui)
  expect_identical(locked_server(app_server, ""), app_server)

  withr::local_envvar(APP_PASSWORD = "")
  expect_match(first_page(run_app()), "id=\"upload-image\"", fixed = TRUE)
})

test_that("with APP_PASSWORD, the app asks for it first, and the page never shows it", {
  withr::local_envvar(APP_PASSWORD = "made-up-password-for-tests")
  page <- first_page(run_app())
  expect_match(page, "auth-user_id", fixed = TRUE)
  expect_match(page, "auth-user_pwd", fixed = TRUE)
  expect_match(page, text_login_help(), fixed = TRUE)
  expect_no_match(page, "id=\"upload-image\"", fixed = TRUE)
  expect_no_match(page, "made-up-password-for-tests", fixed = TRUE)
  expect_false(identical(locked_server(app_server, app_password()), app_server))
})
