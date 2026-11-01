#' Run the Shiny Application
#'
#' Opens the app in the browser. Uploads stay in the R session only and
#' are deleted when the browser tab is closed.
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
	with_golem_options(
		app = shinyApp(
			ui = app_ui,
			server = app_server,
			onStart = onStart,
			options = options,
			enableBookmarking = enableBookmarking,
			uiPattern = uiPattern
		),
		golem_opts = list(...)
	)
}
