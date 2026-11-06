#' The figure on screen
#'
#' The controls (feature search, number or category, screen image size,
#' and the style sections of `mod_figure_style_ui()`) and the figure with
#' its messages, in parts of the page that share one module ID. Every
#' control only changes the settings (see `app_settings()`), and the
#' figure is drawn again from them.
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
#' The screen copy is made again only when the image, the screen size,
#' the crop, invert or grayscale change; never for a style change. The
#' image opacity is set by the browser (see `image_opacity_input()`), so
#' the figure is not drawn again when it changes; a figure drawn for
#' another reason gets the current opacity. Typed numbers and texts are
#' used after a short pause.
#'
#' @param id Module ID.
#' @param dataset,messages Reactives from `mod_dataset_server()`.
#' @param image The image reactive from `mod_upload_server()` (the
#'   reader's result), so a new ROI ID choice does not make the screen
#'   copy again.
#' @param column_types A `reactiveVal` with the features switched between
#'   number and category (shared with `mod_dataset_server()`, which builds
#'   the dataset with them).
#' @param by_link `TRUE` to send the image by link (see `image_by_link()`).
#' @param restore A reactive with saved work to put back (see
#'   `mod_save_server()`): the feature, the style and label controls, the
#'   color ranges, legend titles, edited label texts, the crop, the screen
#'   size, the height and the open sections. It is put back after the
#'   dataset has the saved choices, and after a new image has dropped its
#'   crop.
#'
#' @return The server returns a list of reactives: `settings` (the current
#'   settings, including the image opacity) and `app` (the app's own
#'   settings: `screen_px`, `height_follows_image`, `open_sections`).
#' @noRd
mod_figure_controls_ui <- function(id) {
  ns <- NS(id)
  tagList(
    selectizeInput(
      ns("feature"), "Feature", choices = NULL,
      options = list(placeholder = "Type to search")
    ),
    conditionalPanel(
      "output.feature_type != ''", ns = ns,
      radioButtons(
        ns("feature_type"), "This feature is",
        choices = c("Numbers" = "number", "Categories" = "category"), inline = TRUE
      )
    ),
    selectInput(ns("screen_px"), "Screen image size (width)", choices = screen_px_choices(), selected = "2000"),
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
mod_figure_server <- function(id, dataset, messages, image, column_types = reactiveVal(list()), by_link = TRUE,
                              restore = reactive(NULL)) {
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
    feature <- reactive({
      d <- dataset()
      if (isTRUE(input$feature %in% names(d$features))) input$feature else NA_character_
    })

    # ---- number or category ----
    feature_type <- reactive({
      d <- dataset()
      if (is.null(d) || is.na(feature())) "" else d$column_types[[feature()]]
    })
    output$feature_type <- feature_type
    outputOptions(output, "feature_type", suspendWhenHidden = FALSE)
    observe({
      if (feature_type() != "") updateRadioButtons(session, "feature_type", selected = feature_type())
    })
    # a switch that cannot be made (text values as numbers) is not kept;
    # its warning is shown while the feature is shown
    type_warning <- reactiveVal(NULL)
    observeEvent(input$feature_type, {
      d <- dataset()
      f <- feature()
      wanted <- input$feature_type
      if (is.null(d) || is.na(f) || identical(d$column_types[[f]], wanted)) return()
      switched <- set_column_types(d, structure(list(wanted), names = f))
      if (switched$column_types[[f]] != wanted) {
        type_warning(list(feature = f, messages = switched$messages[nrow(switched$messages), ]))
        updateRadioButtons(session, "feature_type", selected = d$column_types[[f]])
        return()
      }
      type_warning(NULL)
      types <- column_types()
      types[[f]] <- wanted
      column_types(types)
    }, ignoreInit = TRUE)

    # ---- color range, remembered per feature ----
    # the app fills Min and Max for a feature when it is shown (and when
    # saved work is put back, a moment before its feature is shown). A typed
    # range belongs to the feature the fields were last filled for; the
    # browser's echo of a range the app wrote for another feature is not
    # typed (see `feature_fills()`)
    color_range <- reactiveVal(list())
    range_feature <- NA_character_
    range_fills <- feature_fills()
    fill_range <- function(f, range) {
      range <- as_range(range)
      range_feature <<- f
      range_fills$add(f, range)
      updateNumericInput(session, "color_min", value = range$min)
      updateNumericInput(session, "color_max", value = range$max)
    }
    observeEvent(feature(), fill_range(feature(), color_range()[[feature()]]))
    typed_range <- debounce(reactive(list(min = input$color_min, max = input$color_max)), 600)
    observeEvent(typed_range(), {
      f <- range_feature
      range <- as_range(typed_range())
      if (is.na(f) || range_fills$from_other(f, range)) return()
      ranges <- color_range()
      ranges[[f]] <- if (all(is.na(unlist(range)))) NULL else range
      color_range(ranges)
    }, ignoreInit = TRUE)
    output$color_range_help <- renderUI({
      d <- dataset()
      values <- if (is.null(d) || is.na(feature())) NULL else d$features[[feature()]]
      range <- if (is.numeric(values) && !all(is.na(values))) range(values, na.rm = TRUE)
      helpText(text_color_range_help(range))
    })

    # ---- legend title, kept per feature ----
    # the field shows the feature's edited title (empty, with the feature's
    # name as a hint, when there is none) when the feature changes or saved
    # work is put back; never in reply to typing, as for the label text. As
    # for the color range, a typed title belongs to the feature the field
    # was last filled for, and an echo of a title written for another
    # feature is not typed
    legend_titles <- reactiveVal(list())
    refill_title <- reactiveVal(0)
    title_feature <- NA_character_
    title_fills <- feature_fills()
    observe({
      f <- feature()
      refill_title()
      title <- if (is.na(f)) "" else isolate(legend_titles())[[f]] %||% ""
      title_feature <<- f
      title_fills$add(f, title)
      updateTextInput(session, "legend_title", value = title, placeholder = if (is.na(f)) "" else f)
    })
    typed_title <- debounce(reactive(input$legend_title), 600)
    observeEvent(typed_title(), {
      f <- title_feature
      text <- typed_title()
      titles <- legend_titles()
      if (is.na(f) || identical(text, titles[[f]] %||% "") || title_fills$from_other(f, text)) return()
      titles[[f]] <- if (nzchar(trimws(text))) text else NULL
      legend_titles(titles)
    }, ignoreInit = TRUE)

    # ---- labels: edited texts per ROI ID ----
    label_edits <- reactiveVal(list())
    observe({
      d <- dataset()
      req(d)
      ids <- d$rois$id[!is.na(d$rois$id)]
      current <- isolate(input$label_roi)
      updateSelectInput(session, "label_roi", choices = ids, selected = if (isTRUE(current %in% ids)) current else ids[1])
    })
    # the text the chosen label shows now
    shown_label <- reactive({
      d <- dataset()
      roi <- input$label_roi
      req(d, roi, input$labels_show)
      s <- figure_settings(view = list(feature = feature()), labels = list(show = input$labels_show, texts = label_edits()))
      texts <- label_texts(d, s)
      if (roi %in% names(texts)) texts[[roi]] else ""
    })
    # the field shows the chosen label's text when the label, what labels
    # show, the feature or the data change, or after "Use the automatic
    # text"; never in reply to typing, or a reply arriving while the user
    # types on would write over the newer letters
    refill_label <- reactiveVal(0)
    observe({
      input$label_roi
      input$labels_show
      feature()
      dataset()
      refill_label()
      updateTextInput(session, "label_text", value = isolate(shown_label()))
    })
    typed_label <- debounce(reactive(input$label_text), 600)
    observeEvent(typed_label(), {
      roi <- input$label_roi
      text <- typed_label()
      if (!isTRUE(nzchar(roi)) || identical(text, shown_label())) return()
      edits <- label_edits()
      edits[[roi]] <- text
      label_edits(edits)
    }, ignoreInit = TRUE)
    observeEvent(input$label_reset, {
      edits <- label_edits()
      edits[[input$label_roi]] <- NULL
      label_edits(edits)
      refill_label(refill_label() + 1)
    })
    observeEvent(input$label_new_placement, {
      seed <- input$label_seed
      updateNumericInput(session, "label_seed", value = if (isTRUE(seed >= 0)) floor(seed) + 1 else 1)
    })

    # ---- crop ----
    crop <- reactiveVal(NULL)
    crop_message <- reactiveVal(NULL)
    # a new image starts without a crop (before anything is drawn with it)
    observeEvent(image(), {
      crop(NULL)
      crop_message(NULL)
    }, priority = 10)
    image_size <- reactive({
      img <- image()
      req(img)
      list(image = list(width = img$width, height = img$height))
    })
    area <- reactive(crop_area(image_size(), crop()))
    observe({
      a <- area()
      updateNumericInput(session, "crop_left", value = a$x_min)
      updateNumericInput(session, "crop_right", value = a$x_max)
      updateNumericInput(session, "crop_bottom", value = a$y_min)
      updateNumericInput(session, "crop_top", value = a$y_max)
    })
    observeEvent(input$crop_apply, {
      edges <- list(left = input$crop_left, right = input$crop_right, bottom = input$crop_bottom, top = input$crop_top)
      typed <- typed_crop(edges, image_size())
      crop_message(typed$message)
      if (is.null(typed$message)) crop(typed$crop)
    })
    observeEvent(input$crop_view, {
      crop_message(NULL)
      crop(view_to_crop(input$crop_view, area(), image_size()))
    })
    observeEvent(input$crop_reset, {
      crop_message(NULL)
      crop(NULL)
    })

    # ---- the settings ----
    typed <- debounce(reactive(list(
      outline_width_pt = input$outline_width_pt, scale_bar_um = input$scale_bar_um,
      font_size_pt = input$font_size_pt, width_mm = input$width_mm,
      label_font_size_pt = input$label_font_size_pt, label_seed = input$label_seed
    )), 600)

    # ---- the figure height: follows the image's shape until one is typed ----
    typed_height <- debounce(reactive(input$height_mm), 600)
    # only what changes the layout: the image's shape, the width, the legend
    fitted_height <- reactive({
      d <- dataset()
      req(d)
      f <- feature()
      ranges <- color_range()
      s <- app_settings(
        view = list(feature = f, crop = crop()),
        style = list(
          legend = input$legend, font = input$font, font_size_pt = typed()$font_size_pt, width_mm = typed()$width_mm
        ),
        color_range = if (is.na(f)) list() else ranges[intersect(f, names(ranges))],
        legend_titles = if (is.na(f)) list() else legend_titles()[intersect(f, names(legend_titles()))]
      )$settings
      fit_height_mm(d, s)
    })
    # the box "Height follows the image's shape", as the server has it: saved
    # work sets it at once, before the browser's box has changed
    height_auto <- reactiveVal(TRUE)
    observeEvent(input$height_auto, height_auto(isTRUE(input$height_auto)))
    # heights the app wrote into the field, with the time: the browser sends
    # each one back within moments
    sent_heights <- list()
    observe({
      req(height_auto())
      height <- fitted_height()
      sent_heights <<- c(sent_heights, list(list(value = height, time = Sys.time())))
      if (length(sent_heights) > 10) sent_heights <<- sent_heights[-1]
      updateNumericInput(session, "height_mm", value = height)
    })
    own_height <- function(value) {
      any(vapply(sent_heights, function(h) {
        isTRUE(h$value == value) && difftime(Sys.time(), h$time, units = "secs") < 5
      }, logical(1)))
    }
    # the last height typed by the user (or put back from saved work)
    kept_height <- reactiveVal(NULL)
    # a height typed by the user: it no longer follows the image. Before the
    # fitted height is written (priority), so a new fitted height at the same
    # moment (e.g. after a typed color range) does not replace it. A fitted
    # height that reaches the browser just after the user typed one is the
    # app's own: the typed height is put back
    observeEvent(input$height_mm, {
      value <- input$height_mm
      if (own_height(value)) {
        kept <- kept_height()
        if (!height_auto() && !is.null(kept) && !isTRUE(kept == value)) {
          updateNumericInput(session, "height_mm", value = kept)
        }
        return()
      }
      kept_height(value)
      if (height_auto()) {
        height_auto(FALSE)
        updateCheckboxInput(session, "height_auto", value = FALSE)
      }
    }, ignoreInit = TRUE, priority = 1)
    height <- reactive({
      if (height_auto() && !is.null(dataset())) fitted_height() else typed_height()
    })

    built <- reactive({
      t <- typed()
      app_settings(
        view = list(feature = feature(), crop = crop()),
        style = list(
          # set by the browser: a change does not draw the figure again
          image_opacity = if (by_link) isolate(input$image_opacity) else input$image_opacity,
          background_color = input$background_color, invert = input$invert, grayscale = input$grayscale,
          roi_opacity = input$roi_opacity, outline_color = input$outline_color,
          outline_width_pt = t$outline_width_pt, show_no_id = input$show_no_id,
          number_palette = input$number_palette, reverse_palette = input$reverse_palette,
          category_palette = input$category_palette, missing_color = input$missing_color,
          hide_missing = input$hide_missing, legend = input$legend, scale_bar = input$scale_bar, scale_bar_um = t$scale_bar_um,
          scale_bar_position = input$scale_bar_position, scale_bar_color = input$scale_bar_color,
          font = input$font, font_size_pt = t$font_size_pt, width_mm = t$width_mm, height_mm = height()
        ),
        color_range = color_range(),
        legend_titles = legend_titles(),
        labels = list(
          show = input$labels_show, texts = label_edits(), seed = t$label_seed,
          font = input$label_font, font_size_pt = t$label_font_size_pt, color = input$label_color,
          halo_color = if (isFALSE(input$label_halo)) NA_character_ else input$label_halo_color
        )
      )
    })
    settings <- reactive(built()$settings)
    # with the image opacity as it is now (for the export)
    current_settings <- reactive({
      s <- settings()
      if (!is.null(input$image_opacity)) s$style$image_opacity <- as.numeric(input$image_opacity)
      s
    })

    # ---- saved work put back ----
    # after the dataset has the saved choices (priority 20) and the feature
    # list is sent (priority 0), so the saved feature is the last one chosen
    observeEvent(restore(), {
      content <- restore()$content
      for (control in saved_controls(content)) update_control(session, control)
      # the box first, so the height written next is not taken for a typed
      # one, and a fitted height is not written over it
      follows <- content$app$height_follows_image
      height_auto(follows)
      updateCheckboxInput(session, "height_auto", value = follows)
      if (!follows) {
        kept_height(content$style$height_mm)
        updateNumericInput(session, "height_mm", value = content$style$height_mm)
      }
      if (content$about$save_type == "style") return()

      d <- dataset()
      features <- if (is.null(d)) character() else names(d$features)
      f <- content$view$feature
      if (isTRUE(f %in% features)) {
        updateSelectizeInput(session, "feature", choices = features, selected = f, server = TRUE)
      } else {
        f <- feature()
      }
      color_range(content$color_range)
      fill_range(f, if (!is.na(f)) content$color_range[[f]])
      legend_titles(content$legend_titles)
      refill_title(refill_title() + 1)
      label_edits(content$labels$texts)
      refill_label(refill_label() + 1)
      crop(content$view$crop)
      crop_message(NULL)
      updateSelectInput(session, "screen_px", selected = content$app$screen_px)
      sections <- content$app$open_sections
      if (length(sections) > 0) {
        bslib::accordion_panel_set("sections", sections)
      } else {
        bslib::accordion_panel_close("sections", TRUE)
      }
    }, priority = -5)

    # ---- the screen copy and the figure ----
    # the screen copy: made again only when the image, the screen size,
    # the crop, invert or grayscale change
    screen_image <- reactive({
      img <- image()
      req(img)
      s <- figure_settings(
        view = list(crop = crop()),
        style = list(invert = isTRUE(input$invert), grayscale = isTRUE(input$grayscale))
      )
      figure_image(list(image = img), s, width_px = screen_width_px(input$screen_px))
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

    renders <- 0L # how many times the figure was drawn (for the tests)
    figure <- reactive({
      d <- dataset()
      req(d)
      renders <<- renders + 1L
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
      shown <- rbind(shown, built()$messages)
      if (!is.null(crop_message())) shown <- add_message(shown, "problem", crop_message())
      warning <- type_warning()
      if (!is.null(warning) && identical(warning$feature, feature())) shown <- rbind(shown, warning$messages)
      messages_ui(shown)
    })

    exportTestValues(
      image_links = links,
      figure_renders = renders,
      image_by_link = if (is.null(dataset())) NA else attr(figure(), "image_by_link"),
      settings = current_settings()
    )

    list(
      settings = current_settings,
      app = reactive(list(
        screen_px = input$screen_px, height_follows_image = height_auto(),
        open_sections = as.character(input$sections)
      ))
    )
  })
}

#' A color range as two numbers, `NA` for an empty field
#'
#' @param range `list(min, max)` from the settings or the fields, or
#'   `NULL` (no range).
#' @noRd
as_range <- function(range) {
  one <- function(v) if (length(v) == 1 && is.numeric(v)) as.numeric(v) else NA_real_
  list(min = one(range$min), max = one(range$max))
}

#' What the app wrote into fields that belong to one feature
#'
#' The browser sends back each value the app writes into a field, a moment
#' later; by then another feature may be shown (saved work fills the
#' fields for its feature just before that feature is shown). So the app
#' notes each value it writes, with its feature and the time: a value that
#' comes back within `seconds` and was written for another feature is the
#' app's own, not typed. Like the fitted height's check in
#' `mod_figure_server()`.
#'
#' @param seconds How long a written value counts as the app's own.
#' @return A list of two functions: `add(feature, value)` notes a value
#'   written for a feature; `from_other(feature, value)` is `TRUE` when the
#'   value was written for another feature within `seconds`.
#' @noRd
feature_fills <- function(seconds = 5) {
  fills <- list()
  list(
    add = function(feature, value) {
      fills <<- c(utils::tail(fills, 9), list(list(feature = feature, value = value, time = Sys.time())))
    },
    from_other = function(feature, value) {
      any(vapply(fills, function(x) {
        !identical(x$feature, feature) && identical(x$value, value) &&
          difftime(Sys.time(), x$time, units = "secs") < seconds
      }, logical(1)))
    }
  )
}

#' Widths for the screen copy of the image
#'
#' "max" keeps every pixel of the uploaded image (or of the crop).
#' @noRd
screen_px_choices <- function() {
  c(
    "1,000 px" = "1000", "2,000 px (default)" = "2000", "4,000 px" = "4000",
    "6,000 px" = "6000", "9,000 px" = "9000", "Max (every pixel of the image)" = "max"
  )
}

#' The width for the screen copy from the drop-down's value
#'
#' @param x A value of `screen_px_choices()`.
#' @return A number of pixels; `Inf` for "max" (the copy is never larger
#'   than the image or the crop).
#' @noRd
screen_width_px <- function(x) {
  if (identical(x, "max")) Inf else as.numeric(x)
}
