#' The application User-Interface
#'
#' Four tabs. "Home" (value "home"), the first, shown when the app opens:
#' what the app does, a link to start and links to the help tabs (see
#' `home_page()`). "Browse and make figures" (value "figure"): the files and choices in the
#' sidebar, the figure and its messages in the main area. "How to use": the
#' steps in the sidebar, at a glance (see `guide_page()`). "Prepare your
#' files": how to export the files from QuPath and which feature data works
#' (see `help_page()`). Links at the top of the sidebar open the two help
#' tabs; with demo data (`run_app(demo_data = ...)`), a third loads it.
#'
#' Plain Bootstrap 5, dark at the start, with a light/dark switch in the top
#' bar. The figure keeps its own colors in both, so the screen matches the
#' export.
#'
#' @param request Internal parameter for `{shiny}`.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_ui <- function(request) {
	limits <- app_upload_limits()
	demo <- app_demo_data()
	tagList(
		# Leave this function for adding external resources
		golem_add_external_resources(),
		bslib::page_navbar(
			title = app_brand(),
			window_title = "ROI Protein Browser",
			id = "page",
			theme = bslib::bs_theme(version = 5),
			# the main tab fills the window, so the sidebar and the main
			# area scroll on their own; the help tabs are pages that scroll
			fillable = "figure",
			padding = 0,
			bslib::nav_panel(
				"Home",
				value = "home",
				div(class = "roiprot-home", home_page(limits, demo))
			),
			bslib::nav_panel(
				"Browse and make figures",
				value = "figure",
				bslib::layout_sidebar(
					# cards grow with the figure and the messages; the main area scrolls
					fillable = FALSE,
					border = FALSE,
					border_radius = FALSE,
					sidebar = bslib::sidebar(
						width = 360,
						h5("Your files"),
						# one block, so the sidebar's gap does not come between the links
						div(
							class = "roiprot-help-links",
							p(actionLink("open_guide", text_guide_link())),
							p(actionLink("open_help", text_help_link())),
							if (!is.null(demo)) p(demo_link())
						),
						# the scale fields stand in for the project file, so they come right under it
						mod_upload_ui("upload", limits, after_project = mod_dataset_scale_ui("dataset")),
						mod_save_open_ui("save", limits),
						mod_dataset_ui("dataset"),
						h5("View"),
						mod_figure_controls_ui("figure"),
						h5("Style"),
						mod_figure_style_ui("figure"),
						h5("Export"),
						mod_figure_size_ui("figure"),
						mod_export_ui("export"),
						# one block, outlined after "Save your work" on "How to use"
						div(class = "roiprot-save", h5("Save your work"), mod_save_ui("save", limits))
					),
					# the Filter features table, in a sidebar on the right of the figure (#21)
					mod_feature_table_ui("features", mod_figure_ui("figure"))
				)
			),
			bslib::nav_panel(
				"How to use",
				value = "guide",
				div(class = "roiprot-guide", guide_page(limits))
			),
			bslib::nav_panel(
				"Prepare your files",
				value = "help",
				div(class = "roiprot-help", help_page(limits))
			),
			bslib::nav_spacer(),
			bslib::nav_item(bslib::input_dark_mode(id = "dark_mode", mode = "dark"))
		),
		back_link()
	)
}

#' The app's name in the top bar, with the hex logo before it
#'
#' The logo is `inst/app/www/logo.png`, a small copy of
#' `man/figures/logo.png` with see-through corners, so no white box shows
#' around it in dark mode. It is decoration next to the name, so it has
#' no alt text of its own.
#' @noRd
app_brand <- function() {
	tags$span(
		class = "roiprot-brand",
		tags$img(src = "www/logo.png", alt = "", class = "roiprot-brand-logo"),
		"ROI Protein Browser"
	)
}

#' The back link at the top right
#'
#' Hidden until a link on a help tab leads to another tab (a "You'll need"
#' line, "How to prepare your files", "Go to upload"). The browser then
#' moves it into the top bar, names the help tab after the arrow, and takes
#' the user back to where they were (`inst/app/www/back_link.js`).
#' @noRd
back_link <- function() {
	tags$a(
		id = "roiprot-back", class = "roiprot-back", href = "#", hidden = NA,
		text_back_to_tab(), tags$span(class = "roiprot-back-tab")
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
