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
#' The browser keeps the zoom and pan when the figure is drawn again (a
#' feature or style change), as long as it shows the same image and crop;
#' the figure carries which ones (`view_area`). Only the image zooms, not
#' the legend, if the startup check passed (`zoom_image`, #37).
#'
#' A click on an ROI opens a popup with its details (see [roi_summary()]);
#' a name in its lists shows that feature, and the Figure card's header,
#' which names the feature shown, gets a link one step back (#27). A row
#' clicked in the Filter features table (#21, `show_feature`) does the same. With
#' a filter on the Filter features table (`filtered`), the feature search lists
#' only the features that pass, and the feature shown.
#'
#' @param id Module ID.
#' @param dataset,messages Reactives from `mod_dataset_server()`.
#' @param image The image reactive from `mod_dataset_server()` (the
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
#' @param zoom_image `TRUE` to zoom only the image, not the legend (see
#'   `zoom_image_only()`); the figure carries it (`zoom_image`) for the
#'   browser.
#' @param show_feature A reactive with a feature to show, picked elsewhere
#'   (a row of the Filter features table, `mod_feature_table_server()`), as
#'   `list(feature, n)` (`n` counts the picks, so the same feature picked
#'   again counts too); or `NULL`.
#' @param filtered A reactive with the features that pass the feature
#'   table's filter, or `NULL` for all (see `mod_feature_table_server()`).
#' @param opening A reactive, `TRUE` while saved work is being opened (see
#'   `mod_save_server()`): the figure is not drawn meanwhile, and a message
#'   covers it; it is drawn once when the work is all back.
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
      class = "roiprot-figure-card",
      # names the feature shown, with the back link after a name in an
      # ROI's popup was clicked; stays at the top while the figure scrolls
      bslib::card_header(
        class = "roiprot-figure-header",
        span("Figure"), uiOutput(ns("figure_header"), inline = TRUE)
      ),
      uiOutput(ns("placeholder")),
      uiOutput(ns("opening")),
      p(class = "roiprot-figure-note", text_zoom_note()),
      ggiraph::girafeOutput(ns("figure"), height = "auto")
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
                              restore = reactive(NULL), zoom_image = TRUE, show_feature = reactive(NULL),
                              filtered = reactive(NULL), opening = reactive(FALSE)) {
  moduleServer(id, function(input, output, session) {
    # the feature names, sent again only when they change; a feature the
    # user picked stays, otherwise the first one is shown. Each feature is
    # listed by its label (a protein with its gene and protein group, so
    # either can be searched). When the names of a Spectronaut report's
    # proteins come from another column, the feature shown, its color
    # range, legend title and number or category switch follow the
    # protein to its new name
    sent <- NULL
    sent_keys <- NULL
    filter_sent <- NULL
    # the list as sent: with a filter, only the features that pass, and
    # those given (the feature shown or on its way), so it stays shown
    listed <- function(choices, also = NULL) {
      keep <- isolate(filtered())
      if (is.null(keep)) return(choices)
      choices[choices %in% c(keep, also)]
    }
    auto_picked <- NULL
    # after a name in an ROI's popup was clicked: the feature shown before
    # (for the back link) and the one clicked (see "click an ROI" below)
    back_to <- reactiveVal(NA_character_)
    jumped_to <- reactiveVal(NA_character_)
    observe({
      d <- dataset()
      choices <- feature_choices(d)
      features <- unname(choices)
      keep <- filtered()
      if (identical(choices, sent) && identical(keep, filter_sent)) return()
      renamed <- renamed_features(sent_keys, d$feature_keys)
      current <- rename_features(isolate(input$feature), renamed)
      if (length(renamed) > 0) {
        auto_picked <<- rename_features(auto_picked, renamed)
        isolate({
          color_range(rename_features(color_range(), renamed, names_of = TRUE))
          range_feature(rename_features(range_feature(), renamed))
          legend_titles(rename_features(legend_titles(), renamed, names_of = TRUE))
          italic_titles(rename_features(italic_titles(), renamed))
          title_feature(rename_features(title_feature(), renamed))
          marker_range_fields$feature(rename_features(marker_range_fields$feature(), renamed))
          marker_title_feature(rename_features(marker_title_feature(), renamed))
          column_types(rename_features(column_types(), renamed, names_of = TRUE))
          back_to(rename_features(back_to(), renamed))
          jumped_to(rename_features(jumped_to(), renamed))
        })
      }
      user_picked <- isTRUE(current %in% features) && !identical(current, auto_picked)
      selected <- if (user_picked) current else features[1]
      if (!user_picked) auto_picked <<- selected
      send_features(listed(choices, selected), selected)
      # `sent` is the whole list: the figure waits only for a new one (see
      # feature()), not for a new filter
      sent <<- choices
      filter_sent <<- keep
      sent_keys <<- d$feature_keys
    })
    # the list sent with a feature picked; it is shown once the browser
    # sends it back (see feature() below)
    send_features <- function(choices, selected) {
      updateSelectizeInput(session, "feature", choices = choices, selected = selected, server = TRUE)
      waiting_for <<- if (length(selected) == 1) selected else NA_character_
    }
    # when the list is sent again with a feature picked (a name in an ROI's
    # popup, the back link, saved work), the field is empty for a moment on
    # the way. That is not "no feature": the figure and everything else keep
    # the feature shown until the new one comes in, so the figure is not
    # drawn with every ROI grey in between (#35). The same when the
    # features themselves change (another Quantity or "Feature names from",
    # #33): the field still has the old name, which the new list does not
    # have, until the feature picked comes in; and while the new list is
    # not sent yet, the figure waits for it.
    last_feature <- NA_character_
    waiting_for <- NA_character_
    feature <- reactive({
      d <- dataset()
      f <- input$feature
      features <- names(d$features)
      if (isTRUE(f %in% features)) {
        last_feature <<- f
        waiting_for <<- NA_character_
        return(f)
      }
      on_the_way <- ((is.null(f) || identical(f, "")) && isTRUE(last_feature %in% features)) ||
        isTRUE(waiting_for %in% features) ||
        (length(features) > 0 && !identical(feature_choices(d), sent))
      req(!on_the_way, cancelOutput = TRUE)
      last_feature <<- NA_character_
      NA_character_
    })
    # the feature shown, or the one on its way; unlike feature(), it never
    # stops, for an observer that runs once (saved work put back)
    feature_now <- function() {
      tryCatch(feature(), shiny.silent.error = function(e) {
        features <- names(isolate(dataset())$features)
        if (isTRUE(waiting_for %in% features)) waiting_for else if (isTRUE(last_feature %in% features)) last_feature else NA_character_
      })
    }

    # ---- number or category ----
    feature_type <- reactive({
      d <- dataset()
      if (is.null(d) || is.na(feature())) "" else d$column_types[[feature()]]
    })
    output$feature_type <- feature_type
    outputOptions(output, "feature_type", suspendWhenHidden = FALSE)
    # the app writes the switch too, whenever the dataset is built again
    # (another feature, another type). The browser answers with what the app
    # wrote, and that is not a switch by the user: taken for one, it was set
    # on the dataset, which built it again and wrote the switch again, and
    # the two types flipped without end, about a figure a second, losing the
    # typed size and label on the way (#24). The browser takes the app's
    # writes in order and answers each one that changes the switch, so an
    # answer that matches a write still waiting is the app's own, whichever
    # feature it was written for: after files are uploaded, the first
    # feature (e.g. a Region column, a category) is shown and its type
    # written, and saved work then shows another feature, a number; the
    # browser's answer for the first one can come only once the other is
    # shown (with a large image, many seconds later), and taken for a switch
    # by the user, it made the number a category. A write the browser will
    # not answer (the switch shows that type already) is not kept, so a
    # switch by the user to that type is never taken for an answer.
    type_sent <- list() # each list(type, time); time is set once sent
    # the type the switch shows once the browser has the app's writes and
    # has sent the user's switches: the last one written, or the user's
    # switch that came after it (NULL: the browser's own value)
    switch_shows <- NULL
    send_type <- function(type) {
      if (identical(type, switch_shows %||% isolate(input$feature_type))) return()
      switch_shows <<- type
      type_sent <<- utils::tail(c(type_sent, list(list(type = type, time = NA))), 10)
      updateRadioButtons(session, "feature_type", selected = type)
      # an answer comes within a moment of the write reaching the browser,
      # which is at the end of this round, however long the figure takes
      session$onFlushed(function() {
        type_sent <<- lapply(type_sent, function(s) {
          if (is.na(s$time)) s$time <- Sys.time()
          s
        })
      }, once = TRUE)
    }
    observe({
      type <- feature_type()
      if (type != "") send_type(type)
    })
    # a switch that cannot be made (text values as numbers) is not kept;
    # its warning is shown while the feature is shown
    type_warning <- reactiveVal(NULL)
    observeEvent(input$feature_type, {
      wanted <- input$feature_type
      # the app's own write, answered by the browser: not a switch. An
      # answer comes within a moment; what is left after that was never
      # answered (two writes that cancel out before the browser sends)
      recent <- vapply(
        type_sent, function(s) is.na(s$time) || difftime(Sys.time(), s$time, units = "secs") < 10, logical(1)
      )
      type_sent <<- type_sent[recent]
      answer <- match(TRUE, vapply(type_sent, function(s) identical(s$type, wanted), logical(1)))
      if (!is.na(answer)) {
        type_sent <<- type_sent[-seq_len(answer)]
        return()
      }
      switch_shows <<- wanted
      d <- dataset()
      f <- feature()
      if (is.null(d) || is.na(f) || identical(d$column_types[[f]], wanted)) return()
      switched <- set_column_types(d, structure(list(wanted), names = f))
      if (switched$column_types[[f]] != wanted) {
        type_warning(list(feature = f, messages = switched$messages[nrow(switched$messages), ]))
        send_type(d$column_types[[f]])
        return()
      }
      type_warning(NULL)
      types <- column_types()
      types[[f]] <- wanted
      column_types(types)
    }, ignoreInit = TRUE)

    # ---- color range, remembered per feature ----
    # the app fills Min and Max with a feature's range only while that
    # feature is shown, and a typed range belongs to the feature the fields
    # were last filled for. Saved work does not fill them for its feature
    # before it is shown: the browser sends back what the app writes a
    # moment later, and that reply would come in while the other feature is
    # still shown. What the browser sends is kept with the feature the
    # fields were filled for at that moment, not when the 600 ms wait ends:
    # a reply that is still waiting when the user goes to another feature
    # (e.g. with the back link) stays with its own feature (#35). debounce()
    # reads the fields at once (at priority 100), so the fields are given
    # their feature before that (priority 200): values that come in with a
    # new feature are the new feature's. The fields are filled only when
    # another feature is shown, not each time the dataset is made again
    # with the same one (e.g. by the number or category switch): a range
    # typed just before, still in its 600 ms wait, would be emptied (#38)
    # The same for the marker's fields (#39): one range per feature, so a
    # feature has the same range as the fill or as the marker.
    color_range <- reactiveVal(list())
    range_fields <- function(min_id, max_id, shown) {
      for_feature <- reactiveVal(NA_character_)
      fill <- function(f) {
        range <- as_range(if (!is.na(f)) color_range()[[f]])
        for_feature(f)
        updateNumericInput(session, min_id, value = range$min)
        updateNumericInput(session, max_id, value = range$max)
      }
      observeEvent(shown(), {
        if (!identical(shown(), for_feature())) fill(shown())
      }, priority = 200)
      typed_range <- debounce(reactive(list(
        min = input[[min_id]], max = input[[max_id]], feature = isolate(for_feature())
      )), 600)
      observeEvent(typed_range(), {
        f <- typed_range()$feature
        range <- as_range(typed_range())
        if (is.na(f)) return()
        ranges <- color_range()
        ranges[[f]] <- if (all(is.na(unlist(range)))) NULL else range
        color_range(ranges)
      }, ignoreInit = TRUE)
      list(feature = for_feature, fill = fill)
    }
    range_help <- function(shown) {
      renderUI({
        d <- dataset()
        f <- shown()
        values <- if (is.null(d) || is.na(f)) NULL else d$features[[f]]
        range <- if (is.numeric(values) && !all(is.na(values))) range(values, na.rm = TRUE)
        helpText(text_color_range_help(range))
      })
    }
    fill_range_fields <- range_fields("color_min", "color_max", feature)
    range_feature <- fill_range_fields$feature
    fill_range <- fill_range_fields$fill
    output$color_range_help <- range_help(feature)

    # ---- legend title, kept per feature ----
    # the field shows the feature's edited title (empty, with the feature's
    # name as a hint, when there is none) when the feature changes or saved
    # work is put back; never in reply to typing, as for the label text. As
    # for the color range, it is filled only for the feature shown, and a
    # typed title belongs to the feature the field was filled for when the
    # browser sent it. Also as for the color range, the field is not filled
    # again when the dataset is made again with the same feature (#38)
    # The same for the marker's field (#39): one title per feature.
    # The box "Title in italics" (e.g. a gene) is kept per feature too, and
    # shown with the title: a click belongs to the feature the box was set
    # for, and the box set for a feature is not a click
    legend_titles <- reactiveVal(list())
    italic_titles <- reactiveVal(character())
    refill_title <- reactiveVal(0)
    title_field <- function(id, italic_id, shown) {
      for_feature <- reactiveVal(NA_character_)
      refilled <- 0
      observe({
        f <- shown()
        n <- refill_title()
        if (identical(f, isolate(for_feature())) && n == refilled) return()
        refilled <<- n
        for_feature(f)
        title <- if (is.na(f)) "" else isolate(legend_titles())[[f]] %||% ""
        updateTextInput(session, id, value = title, placeholder = if (is.na(f)) "" else f)
        updateCheckboxInput(session, italic_id, value = isTRUE(f %in% isolate(italic_titles())))
      }, priority = 200) # before debounce() reads the field, as for the color range
      typed_title <- debounce(reactive(list(text = input[[id]], feature = isolate(for_feature()))), 600)
      observeEvent(typed_title(), {
        f <- typed_title()$feature
        text <- typed_title()$text
        titles <- legend_titles()
        if (is.na(f) || is.null(text) || identical(text, titles[[f]] %||% "")) return()
        titles[[f]] <- if (nzchar(trimws(text))) text else NULL
        legend_titles(titles)
      }, ignoreInit = TRUE)
      observeEvent(input[[italic_id]], {
        f <- for_feature()
        on <- isTRUE(input[[italic_id]])
        now <- italic_titles()
        if (is.na(f) || identical(on, f %in% now)) return()
        italic_titles(if (on) c(now, f) else setdiff(now, f))
      }, ignoreInit = TRUE)
      for_feature
    }
    title_feature <- title_field("legend_title", "legend_italic", feature)

    # ---- the marker: a second feature (#39) ----
    # its own search over every feature (the Filter features table's filter does not
    # narrow it), with no marker as long as it is empty. The list is sent
    # again only when the features change; the feature picked stays (also
    # renamed, as for the feature). While the list is on its way with a
    # renamed feature picked, the field still has the old name, or is empty
    # for a moment: that is not "no marker", so the figure waits (as for the
    # feature, #35). Only for a new name: with the name the field already
    # has, the browser may send nothing back, and the wait would never end
    # (a marker taken away by the user would not be)
    # (and while a new list is not sent yet: `marker_lists` counts the lists
    # sent, so the marker is looked at again once it is)
    marker_sent <- NULL
    marker_keys <- NULL
    marker_waiting_for <- NA_character_
    marker_lists <- reactiveVal(0L)
    observe({
      d <- dataset()
      choices <- feature_choices(d)
      if (identical(choices, marker_sent)) return()
      renamed <- renamed_features(marker_keys, d$feature_keys)
      current <- rename_features(isolate(input$marker_feature), renamed)
      selected <- if (isTRUE(current %in% unname(choices))) current else character()
      send_marker_features(choices, selected)
      marker_sent <<- choices
      marker_keys <<- d$feature_keys
      marker_lists(isolate(marker_lists()) + 1L)
    })
    send_marker_features <- function(choices, selected) {
      updateSelectizeInput(session, "marker_feature", choices = choices, selected = selected, server = TRUE)
      new_name <- length(selected) == 1 && !identical(selected, isolate(input$marker_feature))
      marker_waiting_for <<- if (new_name) selected else NA_character_
    }
    marker_feature <- reactive({
      marker_lists()
      d <- dataset()
      features <- names(d$features)
      req(length(features) == 0 || identical(feature_choices(d), marker_sent), cancelOutput = TRUE)
      f <- input$marker_feature
      if (isTRUE(f %in% features)) {
        marker_waiting_for <<- NA_character_
        return(f)
      }
      req(!isTRUE(marker_waiting_for %in% features), cancelOutput = TRUE)
      NA_character_
    })
    # the marker shown, or the one on its way (see feature_now())
    marker_now <- function() {
      tryCatch(marker_feature(), shiny.silent.error = function(e) marker_waiting_for)
    }
    marker_type <- reactive({
      d <- dataset()
      m <- marker_feature()
      if (is.null(d) || is.na(m)) "" else d$column_types[[m]]
    })
    output$marker_type <- marker_type
    outputOptions(output, "marker_type", suspendWhenHidden = FALSE)
    marker_range_fields <- range_fields("marker_color_min", "marker_color_max", marker_feature)
    output$marker_color_range_help <- range_help(marker_feature)
    marker_title_feature <- title_field("marker_legend_title", "marker_legend_italic", marker_feature)

    # ---- the units (#42): one for the fill's legend, one for the marker's,
    # whichever feature they show (not kept per feature). As for the legend
    # title, the fields are written only when saved work is put back, never
    # in reply to typing, and a typed unit counts once the typing stops. An
    # empty field is no unit, `NA` as by default, so it is not unsaved work
    units <- reactiveVal(list(unit = NA_character_, marker_unit = NA_character_))
    unit_field <- function(id) {
      typed_unit <- debounce(reactive(input[[id]]), 600)
      observeEvent(typed_unit(), {
        text <- typed_unit()
        value <- if (nzchar(trimws(text))) text else NA_character_
        now <- units()
        if (identical(now[[id]], value)) return()
        now[[id]] <- value
        units(now)
      }, ignoreInit = TRUE)
    }
    unit_field("unit")
    unit_field("marker_unit")

    # ---- labels: edited texts per ROI ID ----
    label_edits <- reactiveVal(list())
    observe({
      d <- dataset()
      req(d)
      ids <- d$rois$id[!is.na(d$rois$id)]
      current <- isolate(input$label_roi)
      updateSelectInput(session, "label_roi", choices = ids, selected = if (isTRUE(current %in% ids)) current else ids[1])
    })
    # the text the chosen label shows now (`edits`: with the user's edits,
    # or the automatic text)
    label_now <- function(edits) {
      d <- dataset()
      roi <- input$label_roi
      req(d, roi, input$labels_show)
      s <- figure_settings(view = list(feature = feature()), labels = list(show = input$labels_show, texts = edits))
      texts <- label_texts(d, s)
      if (roi %in% names(texts)) texts[[roi]] else ""
    }
    shown_label <- reactive(label_now(label_edits()))
    automatic_label <- reactive(label_now(list()))
    # the field shows the chosen label's text when the label, what labels
    # show or its automatic text change (with the feature or the data), or
    # after "Use the automatic text" and saved work; never in reply to
    # typing, or a reply arriving while the user types on would write over
    # the newer letters. Not when the dataset is only made again with the
    # same text (e.g. by the number or category switch): a text typed just
    # before, still in its 600 ms wait, would be written over (#24, as #38)
    refill_label <- reactiveVal(0)
    filled_for <- NULL
    observe({
      key <- list(roi = input$label_roi, show = input$labels_show, text = automatic_label(), n = refill_label())
      if (identical(key, filled_for)) return()
      filled_for <<- key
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
    image_number <- reactiveVal(0L)
    # a new image starts without a crop (before anything is drawn with it)
    observeEvent(image(), {
      image_number(image_number() + 1L)
      crop(NULL)
      crop_message(NULL)
    }, priority = 10)
    image_size <- reactive({
      img <- image()
      req(img)
      list(image = list(width = img$width, height = img$height))
    })
    area <- reactive(crop_area(image_size(), crop()))
    # which image and which part of it the figure shows: the browser keeps
    # the zoom when the figure is drawn again with the same one, and resets
    # it otherwise (see `inst/app/www/figure_controls.js`)
    view_area <- reactive(paste(c(image_number(), unlist(area())), collapse = " "))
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
      label_font_size_pt = input$label_font_size_pt, label_seed = input$label_seed,
      marker_size_pt = input$marker_size_pt,
      legend_title_size_pt = input$legend_title_size_pt, legend_text_size_pt = input$legend_text_size_pt,
      legend_bar_length_mm = input$legend_bar_length_mm, legend_bar_thickness_mm = input$legend_bar_thickness_mm
    )), 600)

    # ---- the figure size: with the ratio locked, the size typed last stays
    # and the other follows the image's shape (#17) ----
    typed_height <- debounce(reactive(input$height_mm), 600)
    # the settings that change the layout: the image's shape, the legends
    # (the marker's too, the units under their titles, and their sizes,
    # #44), the fonts, and the size given (`size`: width_mm or height_mm)
    layout_settings <- function(size) {
      f <- feature()
      m <- marker_feature()
      shown <- stats::na.omit(c(f, m))
      ranges <- color_range()
      titles <- legend_titles()
      app_settings(
        view = c(list(feature = f, marker_feature = m, crop = crop()), units()),
        style = c(list(
          legend = input$legend, font = input$font, font_size_pt = typed()$font_size_pt,
          marker_shape = input$marker_shape, marker_size_pt = typed()$marker_size_pt
        ), typed()[legend_size_names()], size),
        color_range = ranges[intersect(shown, names(ranges))],
        legend_titles = titles[intersect(shown, names(titles))],
        italic_titles = intersect(italic_titles(), shown)
      )$settings
    }
    fitted_height <- reactive({
      d <- dataset()
      req(d)
      fit_height_mm(d, layout_settings(list(width_mm = typed()$width_mm)))
    })
    fitted_width <- reactive({
      d <- dataset()
      req(d)
      fit_width_mm(d, layout_settings(list(height_mm = typed_height())))
    })
    # the box "Lock the ratio to the image", as the server has it: saved
    # work sets it at once, before the browser's box has changed
    height_auto <- reactiveVal(TRUE)
    observeEvent(input$height_auto, height_auto(isTRUE(input$height_auto)))
    # the size typed last ("width" or "height"): it stays while the ratio is
    # locked, and the other follows
    size_kept <- reactiveVal("width")
    follows <- function(size) height_auto() && size_kept() != size

    # Sizes the app wrote into a field that the browser has not sent back
    # yet, in order: the browser sends each one back, and it is not taken
    # for a typed one. A value that comes back is the browser's reply to
    # that write; the writes before it are answered too (the browser sends
    # them in order). How long a reply takes does not matter: while the app
    # is busy (e.g. putting saved work back, each part working out the sizes
    # again), replies can wait several seconds, and one taken for a typed
    # size would swap the size kept, and the app would then write the other
    # field, and so on (#24, #39). Writes older than a minute no longer
    # count, so a typed value is never taken for a reply that never came
    # (the browser sends nothing back when the field already had the value).
    # The same value is not written twice in a row. A fitted size that
    # reaches the browser just after the user typed one is put back to the
    # typed one.
    size_field <- function(size) {
      input_id <- paste0(size, "_mm")
      waiting <- list() # each list(value, time)
      kept <- reactiveVal(NULL)
      send <- function(value) {
        waiting <<- utils::tail(c(waiting, list(list(value = value, time = Sys.time()))), 50)
        updateNumericInput(session, input_id, value = value)
      }
      list(
        kept = kept,
        write = function(value) {
          last <- if (length(waiting) > 0) waiting[[length(waiting)]]$value
          if (!isTRUE(last == value)) send(value)
        },
        # a value from the browser; TRUE when the user typed it
        typed = function(value) {
          recent <- vapply(waiting, function(w) difftime(Sys.time(), w$time, units = "secs") < 60, logical(1))
          waiting <<- waiting[recent]
          reply <- match(TRUE, vapply(waiting, function(w) isTRUE(w$value == value), logical(1)))
          if (!is.na(reply)) {
            waiting <<- waiting[-seq_len(reply)]
            if (!follows(size) && !is.null(kept()) && !isTRUE(kept() == value)) send(kept())
            return(FALSE)
          }
          waiting <<- list()
          kept(value)
          TRUE
        }
      )
    }
    width_field <- size_field("width")
    height_field <- size_field("height")
    observe({
      req(follows("height"))
      height_field$write(fitted_height())
    })
    observe({
      req(follows("width"))
      width_field$write(fitted_width())
    })
    # a size typed by the user is kept, and the other one follows (with the
    # ratio locked). Before the fitted size is written (priority), so a new
    # fitted size at the same moment (e.g. after a typed color range) does
    # not replace it
    observeEvent(input$height_mm, {
      if (height_field$typed(input$height_mm)) size_kept("height")
    }, ignoreInit = TRUE, priority = 1)
    observeEvent(input$width_mm, {
      if (width_field$typed(input$width_mm)) size_kept("width")
    }, ignoreInit = TRUE, priority = 1)
    height <- reactive({
      if (follows("height") && !is.null(dataset())) fitted_height() else typed_height()
    })
    width <- reactive({
      if (follows("width") && !is.null(dataset())) fitted_width() else typed()$width_mm
    })

    built <- reactive({
      t <- typed()
      app_settings(
        view = c(list(feature = feature(), marker_feature = marker_feature(), crop = crop()), units()),
        style = list(
          # set by the browser: a change does not draw the figure again
          image_opacity = if (by_link) isolate(input$image_opacity) else input$image_opacity,
          background_color = input$background_color, invert = input$invert, grayscale = input$grayscale,
          roi_opacity = input$roi_opacity, outline_color = input$outline_color,
          outline_width_pt = t$outline_width_pt, show_no_id = input$show_no_id,
          number_palette = input$number_palette, reverse_palette = input$reverse_palette,
          category_palette = input$category_palette, missing_color = input$missing_color,
          hide_missing = input$hide_missing,
          marker_shape = input$marker_shape, marker_size_pt = t$marker_size_pt,
          marker_outline_color = if (isFALSE(input$marker_outline)) NA_character_ else input$marker_outline_color,
          marker_number_palette = input$marker_number_palette, marker_reverse_palette = input$marker_reverse_palette,
          marker_category_palette = input$marker_category_palette,
          legend = input$legend, legend_title_size_pt = t$legend_title_size_pt,
          legend_text_size_pt = t$legend_text_size_pt, legend_bar_length_mm = t$legend_bar_length_mm,
          legend_bar_thickness_mm = t$legend_bar_thickness_mm,
          scale_bar = input$scale_bar, scale_bar_um = t$scale_bar_um,
          scale_bar_position = input$scale_bar_position, scale_bar_color = input$scale_bar_color,
          font = input$font, font_size_pt = t$font_size_pt, width_mm = width(), height_mm = height()
        ),
        color_range = color_range(),
        legend_titles = legend_titles(),
        italic_titles = italic_titles(),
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
      # the lock first, so the sizes written next are not taken for typed
      # ones, and a fitted size is not written over a kept one
      locked <- content$app$height_follows_image
      height_auto(locked)
      updateCheckboxInput(session, "height_auto", value = locked)
      size_kept(content$app$size_kept)
      for (size in c("width", "height")) {
        if (locked && size != content$app$size_kept) next
        field <- if (size == "width") width_field else height_field
        value <- content$style[[paste0(size, "_mm")]]
        field$kept(value)
        field$write(value)
      }
      if (content$about$save_type == "style") return()

      d <- dataset()
      features <- if (is.null(d)) character() else names(d$features)
      f <- content$view$feature
      if (isTRUE(f %in% features)) {
        send_features(listed(feature_choices(d), f), f)
      } else {
        f <- feature_now()
      }
      # the saved marker feature, or none: saved work without one takes a
      # marker shown now away (#39)
      m <- content$view$marker_feature
      send_marker_features(feature_choices(d), if (isTRUE(m %in% features)) m else character())
      # the fields show the range of the feature shown now (or on its way);
      # the saved feature's range comes in when it is shown
      color_range(content$color_range)
      fill_range(feature_now())
      marker_range_fields$fill(marker_now())
      legend_titles(content$legend_titles)
      italic_titles(content$italic_titles)
      refill_title(refill_title() + 1)
      # the units (#42): work saved before them has none
      saved_units <- list(unit = content$view$unit, marker_unit = content$view$marker_unit)
      units(saved_units)
      for (id in names(saved_units)) updateTextInput(session, id, value = saved_units[[id]] %|NA|% "")
      label_edits(content$labels$texts)
      refill_label(refill_label() + 1)
      crop(content$view$crop)
      crop_message(NULL)
      updateSelectInput(session, "screen_px", selected = content$app$screen_px)
      sections <- renamed_sections(content$app$open_sections)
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
    drawn <- character() # the feature of each drawing, NA for none (for the tests)
    # what the figure is drawn from; it is drawn again only when one of
    # them changes. Sending the feature list again with the same feature
    # (e.g. for the Filter features table's filter, #21) empties the feature field
    # for a moment and then gives back the same settings: no new drawing.
    # While a feature is on its way (see feature()), they cannot be had, so
    # nothing is drawn in between (#35)
    figure_parts <- reactive({
      d <- dataset()
      req(d)
      list(
        dataset = d, settings = settings(), screen_image = screen_image(),
        image_url = if (by_link) image_url(), view_area = view_area()
      )
    })
    drawn_parts <- NULL
    redraw <- reactiveVal(0L)
    observe({
      # while saved work is opened, nothing is drawn: each part that comes
      # back would draw it again (about 1 s each with a large image); it is
      # drawn once, when the work is all back (a message covers it meanwhile)
      if (isTRUE(opening())) return()
      # no dataset (e.g. a file taken away): no figure
      parts <- if (!is.null(dataset())) figure_parts()
      if (identical(parts, drawn_parts)) return()
      drawn_parts <<- parts
      redraw(isolate(redraw()) + 1L)
    })
    figure <- reactive({
      redraw()
      x <- drawn_parts
      req(x)
      d <- x$dataset
      s <- x$settings
      renders <<- renders + 1L
      drawn <<- c(drawn, s$view$feature)
      widget <- screen_figure(d, s, x$screen_image, x$image_url)
      widget$x$view_area <- x$view_area
      widget$x$zoom_image <- zoom_image
      widget
    })
    output$figure <- ggiraph::renderGirafe(figure())

    # ---- click an ROI for its details (#27) ----
    # ggiraph sends the clicked ROI's ID (or its label's). The selection is
    # cleared at once, so the ROI keeps no selected look and a second click
    # on it opens the popup again. A click does not draw the figure again,
    # so the zoom stays; the popup is not saved with the work
    observeEvent(input$figure_selected, {
      session$sendCustomMessage(paste0(session$ns("figure"), "_set"), character(0))
      d <- dataset()
      ids <- input$figure_selected
      if (is.null(d) || length(ids) != 1) return()
      summary <- roi_summary(d, ids, feature(), marker = marker_now())
      if (!is.null(summary)) showModal(roi_details_modal(summary, session$ns("details_feature"), units()))
    })
    # a name in the popup's lists: the map shows it, with one step back to
    # the feature shown before; the back link goes once used or when the
    # user picks another feature
    jump_to <- function(f) {
      d <- dataset()
      current <- feature_now()
      if (is.null(d) || !isTRUE(f %in% names(d$features)) || identical(f, current)) return()
      back_to(current)
      jumped_to(f)
      send_features(listed(feature_choices(d), f), f)
    }
    observeEvent(input$details_feature, {
      removeModal()
      jump_to(input$details_feature)
    })
    # a row clicked in the Filter features table (#21): the same, with the same way back
    observeEvent(show_feature(), jump_to(show_feature()$feature))
    # (the list is sent again with the clicked name, and may be empty for a
    # moment on the way: that is not another pick)
    observeEvent(feature(), {
      f <- feature()
      if (!is.na(f) && !identical(f, jumped_to())) {
        back_to(NA_character_)
        jumped_to(NA_character_)
      }
    }, ignoreInit = TRUE)
    observeEvent(input$feature_back, {
      d <- dataset()
      f <- back_to()
      back_to(NA_character_)
      jumped_to(NA_character_)
      if (is.null(d) || !isTRUE(f %in% names(d$features))) return()
      send_features(listed(feature_choices(d), f), f)
    })
    output$figure_header <- renderUI({
      f <- feature()
      back <- back_to()
      tagList(
        if (!is.na(f)) span(class = "roiprot-figure-feature", f),
        if (!is.na(back)) feature_link(session$ns("feature_back"), back, text_back_to(back), "roiprot-back-link")
      )
    })

    output$opening <- renderUI({
      if (isTRUE(opening())) {
        div(
          class = "roiprot-opening", role = "status",
          div(
            class = "roiprot-opening-text",
            tags$span(class = "spinner-border", `aria-hidden` = "true"), text_opening_saved_work()
          )
        )
      }
    })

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
      figure_features = drawn,
      image_by_link = if (is.null(dataset())) NA else attr(figure(), "image_by_link"),
      settings = current_settings()
    )

    list(
      settings = current_settings,
      app = reactive(list(
        screen_px = input$screen_px, height_follows_image = height_auto(), size_kept = size_kept(),
        open_sections = as.character(input$sections)
      ))
    )
  })
}

#' The popup with an ROI's details (#27)
#'
#' @param summary From [roi_summary()].
#' @param input_id The input a clicked name is sent to.
#' @param units `list(unit, marker_unit)`, after the values of the feature
#'   shown and the second feature (#42); the lists show none, as their
#'   features are not on the legend.
#' @noRd
roi_details_modal <- function(summary, input_id, units = list()) {
  s <- summary
  # the list above the other ROIs shows how far above (the values in a
  # tooltip); the highest list shows the values
  feature_list <- function(rows, which) {
    above <- which == "above"
    if (nrow(rows) == 0) {
      if (!above) return(NULL)
      return(div(class = "roiprot-roi-list", p(class = "roiprot-roi-none", text_roi_none_above(s$proteins))))
    }
    div(
      class = "roiprot-roi-list",
      h6(text_roi_list_title(nrow(rows), which, s$proteins)),
      tags$ol(lapply(seq_len(nrow(rows)), function(i) {
        f <- rows$feature[i]
        tags$li(
          title = if (above) text_roi_above_tooltip(rows$value[i], rows$median[i]),
          feature_link(input_id, f, f),
          span(class = "roiprot-roi-value", if (above) text_roi_above(rows$above[i]) else format_value(rows$value[i]))
        )
      }))
    )
  }
  ranked <- nrow(s$highest) > 0
  modalDialog(
    title = tagList(
      span(text_roi_details_title(s$id)),
      tags$button(type = "button", class = "btn-close", `data-bs-dismiss` = "modal", `aria-label` = text_roi_close())
    ),
    div(
      class = "roiprot-roi-details",
      p(text_roi_values(s$n_values, s$n_features, s$proteins)),
      if (!s$in_table) p(class = "roiprot-roi-no-row", text_roi_no_row()),
      if (!is.null(s$shown)) p(strong(text_roi_shown(s$shown, units$unit %||% NA))),
      if (!is.null(s$marker)) p(strong(text_roi_marker(s$marker, units$marker_unit %||% NA))),
      if (ranked) {
        div(class = "roiprot-roi-lists", feature_list(s$above_others, "above"), feature_list(s$highest, "highest"))
      } else if (s$in_table) {
        p(text_roi_none_ranked())
      },
      if (nzchar(help <- text_roi_lists_help(ranked, s$n_categories, s$log2, s$n_measurements, s$fold_change, s$proteins))) helpText(help)
    ),
    footer = NULL, easyClose = TRUE, size = "l"
  )
}

#' A feature name that is clicked like a link: it sends the feature to
#' `input_id` (see `inst/app/www/figure_controls.js`)
#' @noRd
feature_link <- function(input_id, feature, text, class = NULL) {
  tags$button(
    type = "button", class = paste(c("btn btn-link roiprot-feature-link", class), collapse = " "),
    `data-feature-input` = input_id, `data-feature` = feature, text
  )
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
