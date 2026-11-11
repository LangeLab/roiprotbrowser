#' The optional shared login
#'
#' When the settings `APP_USER` and `APP_PASSWORD` are both set (e.g. in a
#' `.Renviron` file, which git ignores; never in the code), the app asks
#' for them before it opens. There is one shared login. The login page and
#' the check are shinymanager's, with the login kept in memory only (no
#' database). The login page uses the app's Bootstrap 5 theme, always dark.
#' Without both (one not set, or empty) the app opens directly.
#'
#' The login is read once, when the app starts (`run_app()`), and is
#' never printed, logged or put in a message.
#'
#' @name password
#' @noRd
NULL

#' The login for this run of the app
#'
#' @return A list: `user` and `password` ("" when not set).
#' @noRd
app_login <- function() {
  list(user = Sys.getenv("APP_USER"), password = Sys.getenv("APP_PASSWORD"))
}

#' Does the app ask for a login? Only with both a user name and a password.
#' @param login From `app_login()`.
#' @noRd
has_login <- function(login) {
  nzchar(login$user) && nzchar(login$password)
}

#' The page, behind the login when there is one
#'
#' @param ui The app's page, a function of the request.
#' @param login From `app_login()`.
#' @return `ui` itself without a login; otherwise a page that shows the
#'   login until the right user name and password are given.
#' @noRd
locked_ui <- function(ui, login) {
  if (!has_login(login)) return(ui)
  # the login page comes before app_ui(), which adds the app's "www" folder,
  # so the logo and the tab icon need it here too
  golem::add_resource_path("www", app_sys("app/www"))
  shinymanager::secure_app(
    ui,
    tags_top = tagList(
      tags$img(src = "www/logo.png", alt = "", class = "roiprot-login-logo"),
      tags$h3(text_login_title())
    ),
    # the app's theme and fonts, not shinymanager's own
    theme = bslib::bs_theme(version = 5),
    head_auth = tagList(
      golem::favicon(),
      tags$style(HTML(".roiprot-login-logo { height: 96px; display: block; margin: 0 auto 0.5rem; }")),
      tags$script(HTML("document.documentElement.setAttribute('data-bs-theme', 'dark');")),
      # shinymanager's login covers the page in white (its stylesheet comes
      # after this one, hence `html`)
      tags$style(HTML("html .panel-auth { background-color: var(--bs-body-bg); }"))
    ),
    language = "en",
    # one shared login: logging out would only end the session
    fab_position = "none"
  )
}

#' The server, behind the login when there is one
#'
#' @param server The app's server function.
#' @inheritParams locked_ui
#' @noRd
locked_server <- function(server, login) {
  if (!has_login(login)) return(server)
  check <- shinymanager::check_credentials(
    data.frame(user = login$user, password = login$password, stringsAsFactors = FALSE)
  )
  function(input, output, session) {
    # no timeout: a logout after a pause would end the session, and the work
    shinymanager::secure_server(check_credentials = check, timeout = 0)
    server(input, output, session)
  }
}
