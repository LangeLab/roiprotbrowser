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

	observeEvent(input$open_guide, bslib::nav_select("page", "guide"))
	observeEvent(input$open_help, bslib::nav_select("page", "help"))
	# "How to prepare your files" on "How to use", and the back link at the
	# top right (inst/app/www/back_link.js)
	observeEvent(input$go_to_tab, {
		tab <- input$go_to_tab
		if (length(tab) == 1 && tab %in% c("figure", "guide", "help")) bslib::nav_select("page", tab)
	})

	# a "You'll need" line on "How to use", or "Go to upload" on "Prepare
	# your files", shows that upload field: the main tab; the page then
	# opens the sidebar if it is closed (as on a narrow screen), scrolls to
	# the field and outlines it (inst/app/www/help_checklists.js)
	observeEvent(input$go_to_upload, {
		kind <- input$go_to_upload
		if (!(length(kind) == 1 && kind %in% names(files_in(list())))) return()
		bslib::nav_select("page", "figure")
		session$sendCustomMessage("roiprot_show_upload", paste0("upload-", kind))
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
	# the dataset's messages, and those about saved work put back
	messages <- reactive(rbind(found$messages(), restored_messages()))
	figure <- mod_figure_server("figure", found$dataset, messages, upload$image, column_types, by_link, restore)
	settings <- mod_export_server("export", found$dataset, figure$settings, limits, restore)
	restored_messages <- mod_save_server("save", upload, found, settings, figure$app, column_types, restore, limits)
}
