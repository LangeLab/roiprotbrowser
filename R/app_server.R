#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_server <- function(input, output, session) {
	limits <- app_upload_limits()
	# Shiny accepts only 5 MB by default; each file has its own limit below this
	options(shiny.maxRequestSize = max_request_bytes(limits))
	by_link <- image_by_link()
	zoom_image <- zoom_image_only()

	observeEvent(input$open_guide, bslib::nav_select("page", "guide"))
	observeEvent(input$open_help, bslib::nav_select("page", "help"))
	# the links to the help tabs on "Home", "How to prepare your files" on
	# "How to use", and the back link at the top right
	# (inst/app/www/back_link.js)
	observeEvent(input$go_to_tab, {
		tab <- input$go_to_tab
		if (length(tab) == 1 && tab %in% c("home", "figure", "guide", "help")) bslib::nav_select("page", tab)
	})

	# "Start with your own files" on "Home", a "You'll need" line on "How
	# to use", "Go to upload" on "Prepare your files", or "Save your work" and "Continue saved work" on "How to
	# use", shows that part of the sidebar: the main tab; the page then
	# opens the sidebar if it is closed (as on a narrow screen), scrolls to
	# the field and outlines it (inst/app/www/help_checklists.js)
	observeEvent(input$go_to_upload, {
		kind <- input$go_to_upload
		fields <- sidebar_field_ids()
		if (!(length(kind) == 1 && kind %in% names(fields))) return()
		# a field of the other kind of files: turn the switch first
		if (kind %in% names(files_in(list()))) upload$set_source(if (kind == "spatialdata") "spatialdata" else "qupath")
		bslib::nav_select("page", "figure")
		session$sendCustomMessage("roiprot_show_upload", fields[[kind]])
	})

	# features switched between number and category: chosen next to the
	# figure, used when the dataset is built
	column_types <- reactiveVal(list())

	# saved work to put back: set by mod_save_server(), watched by the others
	restore <- reactiveVal(NULL)

	upload <- mod_upload_server("upload", limits)
	# ticks the "You'll need" lines of the files that are in
	observe(session$sendCustomMessage("roiprot_files_in", as.list(files_in(upload$files()))))
	found <- mod_dataset_server("dataset", upload, column_types, limits, restore)
	# the dataset's messages, those about saved work put back, and the demo's note
	messages <- reactive(rbind(found$messages(), saved$messages(), demo_messages()))
	# a row clicked in the feature table: the map shows its feature; its
	# filter narrows the feature search (#21)
	table_pick <- reactiveVal(NULL)
	table_filter <- reactiveVal(NULL)
	# "Add the filtered features to the batch list" (#21)
	table_to_batch <- reactiveVal(NULL)
	# TRUE while saved work is opened: a message covers the figure
	opening_work <- reactiveVal(FALSE)
	figure <- mod_figure_server(
		"figure", found$dataset, messages, found$image, column_types, by_link, restore, zoom_image, table_pick,
		table_filter, opening_work
	)
	table <- mod_feature_table_server(
		"features", found$dataset, reactive(figure$settings()$view$feature), table_pick, table_filter, table_to_batch,
		restore
	)
	settings <- mod_export_server("export", found$dataset, figure$settings, limits, restore, table_to_batch)
	saved <- mod_save_server(
		"save", upload, found, settings, figure$app, column_types, restore, limits, table$conditions, opening_work
	)
	# "Try it with demo data" and "See a finished figure", with run_app(demo_data = ...)
	demo_messages <- mod_demo_server("demo", app_demo_data(), upload, saved$open)
}

#' The parts of the sidebar a help tab's link can go to
#'
#' The upload fields, "Continue saved work" (`saved`) and "Save your
#' work" (`save`, its "What to save" choice), by the name a link gives
#' (`data-roiprot-upload`, see `inst/app/www/help_checklists.js`).
#'
#' @return A named vector of element ids.
#' @noRd
sidebar_field_ids <- function() {
	# the feature metadata table is optional: a link goes to it, but no
	# "You'll need" line is ticked for it
	kinds <- c(names(files_in(list())), "metadata")
	c(stats::setNames(paste0("upload-", kinds), kinds), saved = "save-open", save = "save-type")
}
