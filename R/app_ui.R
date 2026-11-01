#' The application User-Interface
#'
#' The files and choices in the sidebar, the figure and its messages in the
#' main area.
#'
#' @param request Internal parameter for `{shiny}`.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_ui <- function(request) {
	tagList(
		# Leave this function for adding external resources
		golem_add_external_resources(),
		bslib::page_sidebar(
			title = "ROI Protein Browser",
			# cards grow with the figure and the messages; the page scrolls
			fillable = FALSE,
			sidebar = bslib::sidebar(
				width = 360,
				h5("Your files"),
				mod_upload_ui("upload", app_upload_limits()),
				mod_save_open_ui("save", app_upload_limits()),
				mod_dataset_ui("dataset"),
				h5("View"),
				mod_figure_controls_ui("figure"),
				h5("Style"),
				mod_figure_style_ui("figure"),
				h5("Export"),
				mod_export_ui("export"),
				h5("Save your work"),
				mod_save_ui("save", app_upload_limits())
			),
			mod_figure_ui("figure")
		)
	)
}

#' Add external Resources to the Application
#'
#' This function is internally used to add external
#' resources inside the Shiny application.
#'
#' @import shiny
#' @importFrom golem add_resource_path activate_js favicon bundle_resources
#' @noRd
golem_add_external_resources <- function() {
	add_resource_path(
		"www",
		app_sys("app/www")
	)

	tags$head(
		favicon(),
		bundle_resources(
			path = app_sys("app/www"),
			app_title = "ROI Protein Browser"
		),
		font_dependency()
	)
}

#' The upload limits for this run of the app
#'
#' `upload_limits()`, with any limits changed by `run_app(upload_limits =
#' list(...))`.
#' @noRd
app_upload_limits <- function() {
	limits <- upload_limits()
	changed <- golem::get_golem_options("upload_limits")
	limits[names(changed)] <- changed
	limits
}

#' Shiny's limit for one upload, in bytes: the largest file limit, plus a
#' little room
#' @noRd
max_request_bytes <- function(limits) {
	sizes <- unlist(limits[vapply(upload_kinds(), function(k) k$limit, "")])
	(max(sizes) + 1) * 1024^2
}
