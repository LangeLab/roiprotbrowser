#' What the app found: ROI ID and scale choices
#'
#' Builds the dataset from the uploaded files (see `app_dataset()`) and
#' shows the choices the app made, so they can be changed:
#' * drop-downs for the ROI ID (annotation name or class, and the table
#'   column), showing the app's choice, or "Choose" when it needs one;
#' * a picker when the QuPath project file has several images;
#' * fields for the downscale factor and the pixel size, when there is no
#'   project file or its sizes do not fit the image (the pixel size also
#'   when it is not known).
#'
#' The inputs are always in the page and only shown or hidden, so typing
#' in a field is never interrupted by a redraw. Typed numbers are used
#' after a short pause.
#'
#' @param id Module ID.
#' @param upload The reactives returned by `mod_upload_server()`.
#' @param column_types A reactive with the features switched between
#'   number and category (see `app_dataset()`).
#' @param limits From `upload_limits()`.
#'
#' @return The server returns a list: `dataset` (a reactive with the
#'   dataset or `NULL`) and `messages` (a reactive with its messages).
#' @noRd
mod_dataset_ui <- function(id) {
  ns <- NS(id)
  tagList(
    conditionalPanel(
      "output.show_id", ns = ns,
      selectInput(ns("id_source"), "ROI ID from", choices = id_source_choices(FALSE)),
      conditionalPanel(
        "output.show_id_column", ns = ns,
        # a table can have thousands of columns: searched on the server
        selectizeInput(
          ns("id_column"), "Table column with the ROI ID", choices = NULL,
          options = list(placeholder = "Choose")
        )
      )
    ),
    conditionalPanel(
      "output.show_image_name", ns = ns,
      selectInput(ns("image_name"), "Image in the QuPath project", choices = NULL)
    ),
    conditionalPanel(
      "output.show_downscale", ns = ns,
      numericInput(ns("downscale"), "Downscale factor used in QuPath's export", value = NA, min = 1)
    ),
    conditionalPanel(
      "output.show_pixel_size", ns = ns,
      numericInput(ns("pixel_size_um"), "Pixel size of the original image (\u00b5m, optional)", value = NA, min = 0)
    )
  )
}

#' @rdname mod_dataset_ui
#' @noRd
mod_dataset_server <- function(id, upload, column_types = reactive(list()), limits = upload_limits()) {
  moduleServer(id, function(input, output, session) {
    choices <- reactiveValues(id_source = NULL, id_column = NULL, image_name = NULL)
    # a new ROI file or table: the app chooses the ROI ID again
    observeEvent(list(upload$rois(), upload$table()), {
      choices$id_source <- NULL
      choices$id_column <- NULL
    })
    observeEvent(upload$project(), choices$image_name <- NULL, ignoreNULL = FALSE)

    typed <- debounce(reactive(list(
      downscale = typed_number(input$downscale),
      pixel_size_um = typed_number(input$pixel_size_um)
    )), 600)

    built <- reactive({
      parts <- list(image = upload$image(), rois = upload$rois(), project = upload$project(), table = upload$table())
      app_dataset(parts, c(reactiveValuesToList(choices), typed(), list(column_types = column_types())), limits)
    })
    dataset <- reactive(built()$dataset)

    # show the app's choices in the drop-downs
    observe({
      d <- dataset()
      req(d)
      needs_choice <- d$id$status == "needs a choice"
      updateSelectInput(session, "id_source", choices = id_source_choices(needs_choice), selected = d$id$source %|NA|% "")
      table <- upload$table()
      if (!is.null(table)) {
        updateSelectizeInput(
          session, "id_column",
          choices = names(table$table), selected = if (is.na(d$id$column)) character(0) else d$id$column,
          server = TRUE
        )
      }
      project <- upload$project()
      if (!is.null(project) && nrow(project$images) > 1) {
        updateSelectInput(
          session, "image_name",
          choices = c("Choose" = "", project$images$name), selected = d$scale$image_name %|NA|% ""
        )
      }
    })

    # a choice made by hand: only when it differs from what the dataset has
    pick <- function(name, current) {
      observeEvent(input[[name]], {
        value <- input[[name]]
        if (nzchar(value) && !identical(value, current(dataset()))) choices[[name]] <- value
      }, ignoreInit = TRUE)
    }
    pick("id_source", function(d) d$id$source)
    pick("id_column", function(d) d$id$column)
    pick("image_name", function(d) d$scale$image_name)

    output$show_id <- reactive(!is.null(dataset()))
    output$show_id_column <- reactive(!is.null(upload$table()))
    output$show_image_name <- reactive({
      project <- upload$project()
      !is.null(project) && nrow(project$images) > 1
    })
    show_downscale <- reactive({
      d <- dataset()
      !is.null(d) && (is.null(upload$project()) || d$scale$status %in% c("type factor", "does not fit") ||
        !is.na(input$downscale))
    })
    output$show_downscale <- show_downscale
    output$show_pixel_size <- reactive({
      d <- dataset()
      show_downscale() || (!is.null(d) && (is.na(d$scale$pixel_width_um) || !is.na(input$pixel_size_um)))
    })
    for (name in c("show_id", "show_id_column", "show_image_name", "show_downscale", "show_pixel_size")) {
      outputOptions(output, name, suspendWhenHidden = FALSE)
    }

    list(dataset = dataset, messages = reactive(built()$messages))
  })
}

#' The choices for "ROI ID from"
#' @param needs_choice Add an empty "Choose" first.
#' @noRd
id_source_choices <- function(needs_choice) {
  choices <- c("Annotation name" = "name", "Annotation class" = "class")
  if (needs_choice) c("Choose" = "", choices) else choices
}

#' A typed number, or `NULL` when the field is empty
#' @noRd
typed_number <- function(x) {
  if (is.null(x) || length(x) != 1 || is.na(x)) NULL else x
}
