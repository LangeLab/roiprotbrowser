#' The figure on screen
#'
#' The controls (feature search and screen image size) and the figure with
#' its messages, in two parts of the page that share one module ID.
#'
#' The screen copy of the image is made once per image and screen size,
#' saved as a PNG and sent by a private link that only this session can
#' use (it ends with the session). The figure is drawn with a stand-in and
#' the link swapped in (see `screen_figure()`), so a feature change sends
#' only the ROIs and the legend. If the startup check failed, the image is
#' put inside the figure instead.
#'
#' The feature search runs on the server, so it stays fast with thousands
#' of features.
#'
#' @param id Module ID.
#' @param dataset,messages Reactives from `mod_dataset_server()`.
#' @param image The image reactive from `mod_upload_server()` (the
#'   reader's result), so a new ROI ID choice does not make the screen
#'   copy again.
#' @param by_link `TRUE` to send the image by link (see `image_by_link()`).
#' @noRd
mod_figure_controls_ui <- function(id) {
  ns <- NS(id)
  tagList(
    selectizeInput(
      ns("feature"), "Feature", choices = NULL,
      options = list(placeholder = "Type to search")
    ),
    selectInput(ns("screen_px"), "Screen image size (width)", choices = screen_px_choices(), selected = 2000),
    helpText(text_screen_size_help())
  )
}

#' @rdname mod_figure_controls_ui
#' @noRd
mod_figure_ui <- function(id) {
  ns <- NS(id)
  tagList(
    bslib::card(
      bslib::card_header("Figure"),
      uiOutput(ns("placeholder")),
      ggiraph::girafeOutput(ns("figure"), height = "auto"),
      p(class = "roiprot-figure-note", text_zoom_note())
    ),
    bslib::card(
      bslib::card_header("What the app found"),
      uiOutput(ns("messages"))
    )
  )
}

#' @rdname mod_figure_controls_ui
#' @noRd
mod_figure_server <- function(id, dataset, messages, image, by_link = TRUE) {
  moduleServer(id, function(input, output, session) {
    # the feature names, sent again only when they change; a feature the
    # user picked stays, otherwise the first one is shown
    sent <- NULL
    auto_picked <- NULL
    observe({
      d <- dataset()
      features <- if (is.null(d)) character() else names(d$features)
      if (identical(features, sent)) return()
      current <- isolate(input$feature)
      user_picked <- isTRUE(current %in% features) && !identical(current, auto_picked)
      selected <- if (user_picked) current else features[1]
      if (!user_picked) auto_picked <<- selected
      updateSelectizeInput(session, "feature", choices = features, selected = selected, server = TRUE)
      sent <<- features
    })

    settings <- reactive({
      d <- dataset()
      feature <- input$feature
      figure_settings(view = list(
        feature = if (isTRUE(feature %in% names(d$features))) feature else NA_character_
      ))
    })

    # the screen copy: made again only when the image or the screen size
    # changes (later also the crop, invert and grayscale)
    screen_image <- reactive({
      img <- image()
      req(img)
      figure_image(list(image = img), figure_settings(), width_px = as.numeric(input$screen_px))
    })

    links <- 0L # how many times the image was sent (for the tests)
    image_url <- reactive({
      bytes <- png::writePNG(screen_image()$image)
      links <<- links + 1L
      session$registerDataObj(
        name = "screen_image",
        data = bytes,
        filterFunc = function(data, req) {
          httpResponse(200L, "image/png", data, headers = list("Cache-Control" = "private, max-age=86400"))
        }
      )
    })

    figure <- reactive({
      d <- dataset()
      req(d)
      screen_figure(d, settings(), screen_image(), if (by_link) image_url())
    })
    output$figure <- ggiraph::renderGirafe(figure())
    output$placeholder <- renderUI({
      if (is.null(dataset())) div(class = "roiprot-placeholder", text_no_figure_yet())
    })

    output$messages <- renderUI({
      d <- dataset()
      shown <- messages()
      if (!is.null(d)) shown <- rbind(shown, figure_messages(d, settings()))
      messages_ui(shown)
    })

    exportTestValues(
      image_links = links,
      image_by_link = if (is.null(dataset())) NA else attr(figure(), "image_by_link")
    )
  })
}

#' Widths for the screen copy of the image
#' @noRd
screen_px_choices <- function() {
  c(
    "1,000 px (fastest)" = 1000, "2,000 px (default)" = 2000,
    "4,000 px (sharper zoom)" = 4000, "6,000 px (slow)" = 6000
  )
}
