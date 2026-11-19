# The optional shared login, in a headless browser, with a made-up user
# name and password. Without a login the app opens directly; every other
# app test shows that.

# Has the page loaded anything from another server (e.g. fonts)?
outside_resources <- function(app) {
  unlist(app$get_js(
    "performance.getEntriesByType('resource').map(e => e.name).filter(n => !n.startsWith(location.origin))"
  ))
}

# shinymanager opens the app by loading the page again, and shinytest2's
# own script (which it adds once, after opening the page) is then gone.
# Once the app's page is there and connected, the script is added again,
# as shinytest2 does.
wait_for_app_page <- function(app) {
  app$wait_for_js(
    "document.getElementById('upload-image') !== null && window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected()",
    timeout = 30000
  )
  script <- paste(readLines(system.file("internal", "js", "shiny-tracer.js", package = "shinytest2")), collapse = "\n")
  app$get_chromote_session()$Runtime$evaluate(script)
  app$wait_for_js("window.shinytest2 && window.shinytest2.ready === true", timeout = 30000)
  app$wait_for_idle()
}

has_element <- function(app, id) {
  app$get_js(sprintf("document.getElementById('%s') !== null", id))
}

test_that("with a login, it comes first: a wrong password is refused, the right one opens the app", {
  user <- "made-up-user-for-tests"
  password <- "made-up-password-for-tests"
  app <- start_app(user = user, password = password)
  expect_true(has_element(app, "auth-user_pwd"))
  expect_false(has_element(app, "upload-image"))
  # the app's theme, always dark, not shinymanager's own
  expect_identical(app$get_js("document.documentElement.getAttribute('data-bs-theme')"), "dark")
  expect_false(app$get_js("document.querySelector('link[href*=\"readable\"]') !== null"))
  expect_length(outside_resources(app), 0)

  app$set_inputs(`auth-user_id` = user, `auth-user_pwd` = "not-the-password")
  app$click("auth-go_auth")
  app$wait_for_js("document.getElementById('auth-result_auth').innerText.trim() !== ''")
  expect_false(has_element(app, "upload-image"))

  app$set_inputs(`auth-user_id` = user, `auth-user_pwd` = password)
  app$click("auth-go_auth", wait_ = FALSE)
  wait_for_app_page(app)
  expect_false(has_element(app, "auth-user_pwd"))
  expect_length(outside_resources(app), 0)

  # the app opens on "Home", as without a login (read from the page:
  # shinytest2 cannot read the values after shinymanager's reload)
  expect_identical(app$get_js("document.querySelector('#page a.nav-link.active').getAttribute('data-value')"), "home")
  app$run_js("document.querySelector('#page a[data-value=\"figure\"]').click()")
  app$wait_for_js("document.getElementById('figure-figure').offsetParent !== null")
  upload_all_fixtures(app)
  app$wait_for_js("document.querySelectorAll('#figure-figure svg [data-id]').length > 0")
  expect_gt(figure_roi_count(app), 0)
})

test_that("without a login, the app loads nothing from other servers either", {
  app <- start_app()
  upload_all_fixtures(app)
  expect_length(outside_resources(app), 0)
})
