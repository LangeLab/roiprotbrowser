#' Export: download the figure, or one figure per feature
#'
#' The file format and dpi, the size in pixels they give, a button to
#' download the figure as it is on screen, and a list of features with a
#' button to download one figure each, as a zip file (with a progress
#' bar). The figure is drawn again for the file from the current settings
#' (see [export_figure()] and [export_figures()]), from the full uploaded
#' image, so the screen size does not matter.
#'
#' A typed dpi that cannot be used keeps its default, with a problem
#' message (see `app_settings()`). A file that cannot be made shows its
#' problem below the buttons.
#'
#' @param id Module ID.
#' @param dataset The dataset reactive from `mod_dataset_server()`.
#' @param settings The settings reactive from `mod_figure_server()`
#'   (with the current image opacity).
#' @param limits From `upload_limits()`.
#' @param restore A reactive with saved work to put back (see
#'   `mod_save_server()`): the file format, the dpi and the features for
#'   several figures.
#'
#' @return The server returns a reactive with the settings, including the
#'   dpi, the file format and the features for several figures.
#' @noRd
mod_export_ui <- function(id) {
  ns <- NS(id)
  style <- figure_settings()$style
  tagList(
    bslib::layout_columns(
      col_widths = c(6, 6), gap = "0.5rem",
      selectInput(ns("export_format"), "File format", choices = export_format_choices(), selected = style$export_format),
      numericInput(ns("dpi"), "dpi", value = style$dpi, min = 50, max = 2400, step = 50)
    ),
    uiOutput(ns("size")),
    downloadButton(ns("download"), "Download the figure", class = "btn-sm"),
    helpText(text_export_help()),
    selectizeInput(
      ns("batch_features"), "Several features, one file each", choices = NULL, multiple = TRUE,
      options = list(placeholder = "Type to search")
    ),
    downloadButton(ns("download_zip"), "Download as zip", class = "btn-sm"),
    helpText(text_batch_help()),
    uiOutput(ns("messages"))
  )
}

#' @rdname mod_export_ui
#' @noRd
mod_export_server <- function(id, dataset, settings, limits = upload_limits(), restore = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    # the feature names, sent again only when they change; chosen features
    # that are still there stay chosen
    sent <- NULL
    observe({
      d <- dataset()
      features <- if (is.null(d)) character() else names(d$features)
      if (identical(features, sent)) return()
      chosen <- intersect(isolate(input$batch_features), features)
      updateSelectizeInput(session, "batch_features", choices = features, selected = chosen, server = TRUE)
      sent <<- features
    })

    # saved work: after the feature list is sent (see mod_figure_server())
    observeEvent(restore(), {
      content <- restore()$content
      updateSelectInput(session, "export_format", selected = content$style$export_format)
      updateNumericInput(session, "dpi", value = content$style$dpi)
      if (is.null(content$batch)) return()
      d <- dataset()
      features <- if (is.null(d)) character() else names(d$features)
      chosen <- intersect(content$batch$features, features)
      updateSelectizeInput(session, "batch_features", choices = features, selected = chosen, server = TRUE)
    }, priority = -5)

    typed_dpi <- debounce(reactive(input$dpi), 600)
    checked <- reactive(app_settings(style = list(dpi = typed_dpi(), export_format = input$export_format)))
    export_settings <- reactive({
      s <- settings()
      chosen <- checked()$settings$style
      s$style$dpi <- chosen$dpi
      s$style$export_format <- chosen$export_format
      d <- dataset()
      s$batch$features <- if (is.null(d)) character() else intersect(as.character(input$batch_features), names(d$features))
      s
    })

    output$size <- renderUI(helpText(text_export_size(export_settings()$style)))

    # what the last download said (e.g. a note, or why it could not be made)
    last_messages <- reactiveVal(new_messages())
    output$messages <- renderUI(messages_ui(rbind(checked()$messages, last_messages())))

    # runs `make` (which writes the file) and keeps its messages; a file
    # that cannot be made stops the download, with its problem shown
    write_safely <- function(make) {
      result <- tryCatch(make(), error = function(e) e)
      if (inherits(result, "error")) {
        text <- if (inherits(result, "roiprot_problem")) conditionMessage(result) else text_export_failed(conditionMessage(result))
        last_messages(new_messages("problem", text))
        stop(text, call. = FALSE)
      }
      last_messages(result$messages)
    }

    output$download <- downloadHandler(
      filename = function() {
        s <- export_settings()
        feature <- s$view$feature
        export_file_names(if (is.na(feature)) "figure" else feature, s$style$export_format)
      },
      content = function(file) {
        req(dataset())
        s <- export_settings()
        write_safely(function() export_figure(dataset(), s, file, format = s$style$export_format, limits = limits))
      }
    )

    output$download_zip <- downloadHandler(
      filename = function() "figures.zip",
      content = function(file) {
        req(dataset())
        s <- export_settings()
        withProgress(message = "Making the figures", value = 0, {
          write_safely(function() {
            export_figures(dataset(), s, file, progress = function(done, n) {
              setProgress(done / n, detail = sprintf("%d of %d", done, n))
            }, limits = limits)
          })
        })
      },
      contentType = "application/zip"
    )

    exportTestValues(export_settings = export_settings())

    export_settings
  })
}

#' The export formats for a drop-down
#'
#' The line under it says that text and shapes stay sharp in PDF and SVG
#' (see `text_export_size()`).
#' @noRd
export_format_choices <- function() {
  c("PNG" = "png", "TIFF" = "tiff", "PDF" = "pdf", "SVG" = "svg")
}
