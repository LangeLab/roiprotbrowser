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

	# features switched between number and category: chosen next to the
	# figure, used when the dataset is built
	column_types <- reactiveVal(list())

	upload <- mod_upload_server("upload", limits)
	found <- mod_dataset_server("dataset", upload, column_types, limits)
	settings <- mod_figure_server("figure", found$dataset, found$messages, upload$image, column_types, by_link)
	mod_export_server("export", found$dataset, settings, limits)
}
