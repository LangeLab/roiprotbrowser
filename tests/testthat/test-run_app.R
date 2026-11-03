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

opens_directly <- function() {
  grepl("id=\"upload-image\"", first_page(run_app()), fixed = TRUE)
}

test_that("without both APP_USER and APP_PASSWORD, the app opens directly", {
  withr::local_envvar(APP_USER = NA, APP_PASSWORD = NA)
  expect_identical(app_login(), list(user = "", password = ""))
  expect_true(opens_directly())
  expect_identical(locked_ui(app_ui, app_login()), app_ui)
  expect_identical(locked_server(app_server, app_login()), app_server)

  withr::local_envvar(APP_USER = "", APP_PASSWORD = "")
  expect_true(opens_directly())
  # only one of the two
  withr::local_envvar(APP_USER = "made-up-user-for-tests", APP_PASSWORD = NA)
  expect_true(opens_directly())
  withr::local_envvar(APP_USER = NA, APP_PASSWORD = "made-up-password-for-tests")
  expect_true(opens_directly())
})

test_that("with APP_USER and APP_PASSWORD, the app asks for them first, and the page never shows them", {
  withr::local_envvar(APP_USER = "made-up-user-for-tests", APP_PASSWORD = "made-up-password-for-tests")
  page <- first_page(run_app())
  expect_match(page, "auth-user_id", fixed = TRUE)
  expect_match(page, "auth-user_pwd", fixed = TRUE)
  expect_no_match(page, "id=\"upload-image\"", fixed = TRUE)
  expect_no_match(page, "made-up-user-for-tests", fixed = TRUE)
  expect_no_match(page, "made-up-password-for-tests", fixed = TRUE)
  expect_false(identical(locked_server(app_server, app_login()), app_server))
})
