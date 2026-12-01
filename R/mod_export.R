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
#' problem below the buttons. While a file is being made, a line below its
#' button says so and the button cannot be clicked again (see
#' `download_button()`).
#'
#' The file name and the zip's name can be typed (see `typed_file_name()`);
#' the file name is filled with the feature's name each time the feature
#' changes, the zip's with "figures". The files inside a zip keep the
#' features' names. Typed names are not saved with the work.
#'
#' @param id Module ID.
#' @param dataset The dataset reactive from `mod_dataset_server()`.
#' @param settings The settings reactive from `mod_figure_server()`
#'   (with the current image opacity).
#' @param limits From `upload_limits()`.
#' @param restore A reactive with saved work to put back (see
#'   `mod_save_server()`): the file format, the dpi and the features for
#'   several figures.
#' @param add_features A reactive with features to add to the batch list,
#'   as `list(features, n)`: those of the Filter features table's filter (#21, see
#'   `mod_feature_table_server()`). Features already in it stay, first.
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
    textInput(ns("file_name"), text_file_name_label(style$export_format), value = "figure"),
    download_button(ns("download"), "Download the figure", text_download_busy_figure()),
    helpText(text_export_help()),
    selectizeInput(
      ns("batch_features"), "Batch Export", choices = NULL, multiple = TRUE,
      options = list(placeholder = "Type to search")
    ),
    textInput(ns("zip_name"), text_zip_name_label(), value = zip_default_name()),
    download_button(ns("download_zip"), "Download as zip", text_download_busy_zip()),
    helpText(text_batch_help()),
    uiOutput(ns("messages"))
  )
}

#' @rdname mod_export_ui
#' @noRd
mod_export_server <- function(id, dataset, settings, limits = upload_limits(), restore = reactive(NULL),
                              add_features = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    # the feature names, sent again only when they change; chosen features
    # that are still there stay chosen, also under a new name (a
    # Spectronaut report's proteins named from another column)
    sent <- NULL
    sent_keys <- NULL
    observe({
      d <- dataset()
      choices <- feature_choices(d)
      if (identical(choices, sent)) return()
      renamed <- renamed_features(sent_keys, d$feature_keys)
      chosen <- intersect(rename_features(as.character(isolate(input$batch_features)), renamed), unname(choices))
      updateSelectizeInput(session, "batch_features", choices = choices, selected = chosen, server = TRUE)
      sent <<- choices
      sent_keys <<- d$feature_keys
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
      updateSelectizeInput(session, "batch_features", choices = feature_choices(d), selected = chosen, server = TRUE)
    }, priority = -5)

    # the features that pass the Filter features table's filter (#21), added
    observeEvent(add_features(), {
      d <- dataset()
      if (is.null(d)) return()
      chosen <- union(as.character(input$batch_features), add_features()$features)
      chosen <- intersect(chosen, names(d$features))
      updateSelectizeInput(session, "batch_features", choices = feature_choices(d), selected = chosen, server = TRUE)
    })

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

    # the file name: filled with the feature's name, again each time the
    # feature changes (also when saved work is put back); a typed name is
    # used for the downloads until then, and is not saved with the work
    default_name <- reactive({
      feature <- settings()$view$feature
      safe_file_stems(if (length(feature) == 0 || is.na(feature)) "figure" else feature)
    })
    sent_name <- "figure"
    observe({
      name <- default_name()
      if (identical(name, sent_name)) return()
      updateTextInput(session, "file_name", value = name)
      sent_name <<- name
    })
    observeEvent(input$export_format, {
      updateTextInput(session, "file_name", label = text_file_name_label(input$export_format))
    }, ignoreInit = TRUE)
    file_names <- reactive(list(
      figure = typed_file_name(input$file_name, default_name(), export_formats()[[export_settings()$style$export_format]]),
      zip = typed_file_name(input$zip_name, zip_default_name(), "zip")
    ))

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
      filename = function() file_names()$figure,
      content = function(file) {
        on.exit(download_done(session, "download"), add = TRUE)
        req(dataset())
        s <- export_settings()
        write_safely(function() export_figure(dataset(), s, file, format = s$style$export_format, limits = limits))
      }
    )

    output$download_zip <- downloadHandler(
      filename = function() file_names()$zip,
      content = function(file) {
        on.exit(download_done(session, "download_zip"), add = TRUE)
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

    exportTestValues(export_settings = export_settings(), file_names = file_names())

    export_settings
  })
}

#' The zip's name before the user changes it, without ending
#' @noRd
zip_default_name <- function() "figures"

#' The export formats for a drop-down
#'
#' The line under it says that text and shapes stay sharp in PDF and SVG
#' (see `text_export_size()`).
#' @noRd
export_format_choices <- function() {
  c("PNG" = "png", "TIFF" = "tiff", "PDF" = "pdf", "SVG" = "svg")
}
