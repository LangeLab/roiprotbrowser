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
#'     `image_pixels`, `image_mb`, `geojson_mb`, `qpproj_mb`,
#'     `table_mb` and `metadata_mb` (sizes in MB), `export_pixels` (the most pixels of
#'     an exported PNG or TIFF file), `saved_mb` (saved work with the
#'     files, a zip) and `settings_mb` (a saved settings or style file).
#'   * `demo_data`: a folder with demo data, e.g. `demo_data =
#'     "D:/roiprot-demo"`. "Home" then has a "Try it with demo data" button
#'     (and the sidebar a link) that loads its files with no upload. The
#'     folder holds a file `demo.txt` that names each file, one per line:
#'     `image: ...`, `rois: ...`, `project: ...` and `table: ...`, and
#'     optionally `metadata: ...` (a feature metadata table, loaded with
#'     them), `saved: ...` (saved work with everything, for a "See a
#'     finished figure" link) and `note: ...` (a line shown with the demo,
#'     e.g. that its values are made up). The folder is checked when the
#'     app starts. Without `demo_data`, there is no button.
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
	golem_opts <- list(...)
	# read once, when the app starts, so a mistake in the folder stops the
	# app here; the sessions get what was read
	if (!is.null(golem_opts$demo_data)) golem_opts$demo_data <- read_demo_folder(golem_opts$demo_data)
	with_golem_options(
		app = shinyApp(
			ui = locked_ui(app_ui, login),
			server = locked_server(app_server, login),
			onStart = onStart,
			options = options,
			enableBookmarking = enableBookmarking,
			uiPattern = uiPattern
		),
		golem_opts = golem_opts
	)
}
