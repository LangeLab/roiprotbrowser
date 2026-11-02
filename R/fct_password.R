#' The optional shared password
#'
#' When the setting `APP_PASSWORD` is set (e.g. in a `.Renviron` file,
#' which git ignores; never in the code), the app asks for it before it
#' opens. There is one shared login, user "lab". The login page and the
#' check are shinymanager's, with the login kept in memory only (no
#' database). Without a password (not set, or empty) the app opens directly.
#'
#' The password is read once, when the app starts (`run_app()`), and is
#' never printed, logged or put in a message.
#'
#' @name password
#' @noRd
NULL

#' The user name of the shared login
#' @noRd
login_user <- function() "lab"

#' The password for this run of the app ("" for none)
#' @noRd
app_password <- function() {
  Sys.getenv("APP_PASSWORD")
}

#' The page, behind the login when there is a password
#'
#' @param ui The app's page, a function of the request.
#' @param password From `app_password()`.
#' @return `ui` itself without a password; otherwise a page that shows the
#'   login until the right password is given.
#' @noRd
locked_ui <- function(ui, password) {
  if (!nzchar(password)) return(ui)
  shinymanager::secure_app(
    ui,
    tags_top = tags$h3(text_login_title()),
    tags_bottom = tags$p(text_login_help()),
    language = "en",
    # one shared login: logging out would only end the session
    fab_position = "none"
  )
}

#' The server, behind the login when there is a password
#'
#' @param server The app's server function.
#' @inheritParams locked_ui
#' @noRd
locked_server <- function(server, password) {
  if (!nzchar(password)) return(server)
  check <- shinymanager::check_credentials(
    data.frame(user = login_user(), password = password, stringsAsFactors = FALSE)
  )
  function(input, output, session) {
    # no timeout: a logout after a pause would end the session, and the work
    shinymanager::secure_server(check_credentials = check, timeout = 0)
    server(input, output, session)
  }
}
