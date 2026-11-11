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

# The same page, with what goes in its <head> (title, tab icon).
first_page_with_head <- function(app) {
  ui <- environment(app$httpHandler)$ui
  page <- htmltools::renderTags(if (is.function(ui)) ui(list(QUERY_STRING = "")) else ui)
  paste(page$head, page$html)
}

test_that("the hex logo is in the top bar and on the login page, from the app's own folder", {
  logo <- app_sys("app/www/logo.png")
  expect_true(file.exists(logo))
  expect_true(file.exists(app_sys("app/www/favicon.ico")))
  # see-through corners, so no white box shows in dark mode
  corner <- as.integer(magick::image_read(logo)[[1]])[1, 1, ]
  expect_length(corner, 4)
  expect_equal(corner[4], 0)

  withr::local_envvar(APP_USER = NA, APP_PASSWORD = NA)
  page <- first_page_with_head(run_app())
  expect_match(page, "class=\"roiprot-brand-logo\"", fixed = TRUE)
  expect_match(page, "src=\"www/logo.png\"", fixed = TRUE)
  expect_match(page, "<title>ROI Protein Browser</title>", fixed = TRUE)

  withr::local_envvar(APP_USER = "made-up-user-for-tests", APP_PASSWORD = "made-up-password-for-tests")
  page <- first_page_with_head(run_app())
  expect_match(page, "class=\"roiprot-login-logo\"", fixed = TRUE)
  expect_match(page, "www/favicon.ico", fixed = TRUE)
})
