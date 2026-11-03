#' Run the Shiny Application
#'
#' Opens the app in the browser. Uploads stay in the R session only and
#' are deleted when the browser tab is closed.
#'
#' When the settings `APP_USER` and `APP_PASSWORD` are both set (e.g. in a
#' `.Renviron` file), the app asks for them first. Without both, the app
#' opens directly.
#'
#' @param ... Options for the app:
#'   * `upload_limits`: a list that changes some of the upload limits, e.g.
#'     `list(image_pixels = 50e6, table_mb = 100)`. The names are
#'     `image_pixels`, `image_mb`, `geojson_mb`, `qpproj_mb` and
#'     `table_mb` (sizes in MB), `export_pixels` (the most pixels of
#'     an exported PNG or TIFF file), `saved_mb` (saved work with the
#'     files, a zip) and `settings_mb` (a saved settings or style file).
#'
#' See `?golem::get_golem_options` for more details.
#' @inheritParams shiny::shinyApp
#'
#' @export
#' @importFrom shiny shinyApp
#' @importFrom golem with_golem_options
run_app <- function(
	onStart = NULL,
	options = list(),
	enableBookmarking = NULL,
	uiPattern = "/",
	...
) {
	# read once, when the app starts; never printed or logged
	login <- app_login()
	with_golem_options(
		app = shinyApp(
			ui = locked_ui(app_ui, login),
			server = locked_server(app_server, login),
			onStart = onStart,
			options = options,
			enableBookmarking = enableBookmarking,
			uiPattern = uiPattern
		),
		golem_opts = list(...)
	)
}
