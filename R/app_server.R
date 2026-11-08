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

	# features switched between number and category: chosen next to the
	# figure, used when the dataset is built
	column_types <- reactiveVal(list())

	# saved work to put back: set by mod_save_server(), watched by the others
	restore <- reactiveVal(NULL)

	upload <- mod_upload_server("upload", limits)
	found <- mod_dataset_server("dataset", upload, column_types, limits, restore)
	# the dataset's messages, and those about saved work put back
	messages <- reactive(rbind(found$messages(), restored_messages()))
	figure <- mod_figure_server("figure", found$dataset, messages, upload$image, column_types, by_link, restore)
	settings <- mod_export_server("export", found$dataset, figure$settings, limits, restore)
	restored_messages <- mod_save_server("save", upload, found, settings, figure$app, column_types, restore, limits)
}
