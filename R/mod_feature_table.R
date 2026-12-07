#' The Filter features table, in a sidebar on the right of the figure (#21)
#'
#' The app calls it "Filter features"; "Feature data" is the user's data
#' file.
#'
#' One row per feature with its metadata (see `feature_table()`), sortable
#' and searchable (DT, searched and sorted on the server, so thousands of
#' precursors stay quick). A click on a row shows that feature on the map,
#' with the way back of the ROI popup's lists (#27); the row of the feature
#' shown is selected. "Columns" shows or hides the columns ("Feature" is
#' always shown).
#'
#' **Filter** (box 4): conditions on the uploaded columns, added one by
#' one: below, above or further from 0 than a typed number, or values to
#' pick from a text column (see `filter_features()`). Every condition must
#' hold. They narrow the table's rows and the feature search (`filtered`);
#' the feature on the map stays shown when it does not pass, with a note,
#' until another is picked. Each condition is listed in words with a cross
#' to remove it, and how many features pass. "Add the filtered features to
#' the batch export" (box 5) puts them in the batch export
#' (`add_to_batch`), keeping those already in it.
#'
#' "Download the filtered features" (box 6) gives a CSV of the rows as they are shown:
#' filtered, searched and sorted, with all columns, also those hidden (see
#' `write_feature_table()`).
#'
#' The sidebar opens and closes like the left one. It starts closed, with
#' a short line on how to add feature metadata, so the figure keeps the
#' full width; it opens on its own when feature metadata is linked.
#'
#' @param id Module ID.
#' @param main The page's main part (the figure), next to the sidebar.
#' @param dataset A reactive with the dataset (see `mod_dataset_server()`).
#' @param shown A reactive with the feature shown on the map.
#' @param show_feature A `reactiveVal` the clicked feature is put in, as
#'   `list(feature, n)` (see `mod_figure_server()`).
#' @param filtered A `reactiveVal` the features that pass the filter are
#'   put in (`NULL` without a condition), for the feature search (see
#'   `mod_figure_server()`).
#' @param add_to_batch A `reactiveVal` the features to add to the batch
#'   list are put in, as `list(features, n)` (see `mod_export_server()`).
#' @param restore A reactive with saved work to put back (see
#'   `mod_save_server()`): the filter conditions (box 7).
#'
#' @return The server returns a list: `conditions`, a reactive with the
#'   filter's conditions.
#' @noRd
mod_feature_table_ui <- function(id, main) {
  ns <- NS(id)
  bslib::layout_sidebar(
    # bslib puts it on the main part (the figure's)
    class = "roiprot-feature-layout",
    fillable = FALSE,
    border = FALSE,
    border_radius = FALSE,
    sidebar = bslib::sidebar(
      id = ns("panel"), position = "right", open = FALSE, width = 440,
      class = "roiprot-feature-panel",
      title = text_feature_table_title(),
      conditionalPanel(
        "!output.has_table", ns = ns,
        p(class = "roiprot-feature-table-empty", text_feature_table_empty())
      ),
      conditionalPanel(
        "output.has_table", ns = ns,
        div(
          class = "roiprot-filter",
          selectizeInput(
            ns("filter_column"), text_filter_label(), choices = NULL,
            options = list(placeholder = "Choose a column")
          ),
          conditionalPanel(
            "output.filter_kind == 'number'", ns = ns,
            div(
              class = "roiprot-filter-number",
              selectInput(ns("filter_op"), NULL, choices = filter_ops()),
              numericInput(ns("filter_value"), NULL, value = NA)
            )
          ),
          conditionalPanel(
            "output.filter_kind == 'text'", ns = ns,
            selectizeInput(
              ns("filter_values"), NULL, choices = NULL, multiple = TRUE,
              options = list(plugins = list("remove_button"), placeholder = "Values to keep")
            )
          ),
          conditionalPanel(
            "output.filter_kind != ''", ns = ns,
            actionButton(ns("filter_add"), "Add condition", class = "btn-sm btn-secondary")
          ),
          uiOutput(ns("filter_status")),
          conditionalPanel(
            "output.filter_active", ns = ns,
            actionButton(ns("add_batch"), text_add_to_batch_label(), class = "btn-sm btn-primary roiprot-add-batch"),
            uiOutput(ns("batch_note"))
          )
        ),
        selectizeInput(
          ns("columns"), "Columns", choices = NULL, multiple = TRUE,
          options = list(plugins = list("remove_button"), placeholder = "Only the feature names")
        ),
        DT::DTOutput(ns("table")),
        div(class = "roiprot-feature-download", downloadLink(ns("download"), text_download_table_label()))
      )
    ),
    main
  )
}

#' @rdname mod_feature_table_ui
#' @noRd
mod_feature_table_server <- function(id, dataset, shown = reactive(NA_character_), show_feature = reactiveVal(NULL),
                                     filtered = reactiveVal(NULL), add_to_batch = reactiveVal(NULL),
                                     restore = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    all_rows <- reactive(feature_table(dataset()))
    metadata <- reactive(dataset()$metadata)

    # ---- filter ----
    conditions <- reactiveVal(list())
    in_use <- reactive(usable_conditions(metadata(), conditions()))
    passing <- reactive(if (length(in_use()) > 0) filter_features(metadata(), in_use()))
    # the table's rows that pass, and the features for the feature search
    ft <- reactive(feature_table_filter(all_rows(), passing()))
    observe({
      t <- ft()
      filtered(if (!is.null(t) && !is.null(passing())) t$features)
    })
    # saved work: its conditions (a style file has none, and leaves them)
    observeEvent(restore(), {
      content <- restore()$content
      if (identical(content$about$save_type, "style")) return()
      add_problem(NULL)
      conditions(content$filter %||% list())
    })

    output$filter_active <- reactive(length(in_use()) > 0)
    outputOptions(output, "filter_active", suspendWhenHidden = FALSE)

    # "Add the filtered features to the batch export"; the line saying so
    # goes when the filter changes
    batch_note <- reactiveVal(NULL)
    batch_adds <- 0L
    observeEvent(input$add_batch, {
      t <- ft()
      if (is.null(t) || is.null(passing())) return()
      batch_adds <<- batch_adds + 1L
      add_to_batch(list(features = t$features, n = batch_adds))
      batch_note(text_added_to_batch(length(t$features)))
    })
    observeEvent(in_use(), batch_note(NULL), ignoreInit = TRUE)
    output$batch_note <- renderUI({
      if (!is.null(batch_note())) p(class = "roiprot-filter-note", batch_note())
    })

    # new feature metadata: the conditions it cannot use are left out
    observeEvent(metadata(), {
      kept <- usable_conditions(metadata(), conditions())
      if (length(kept) != length(conditions())) conditions(kept)
    })

    # the column to filter by: its kind, and a text column's values
    filter_kind <- reactive({
      type <- metadata()$column_types[input$filter_column %||% ""]
      if (length(type) != 1 || is.na(type)) "" else unname(type)
    })
    output$filter_kind <- filter_kind
    outputOptions(output, "filter_kind", suspendWhenHidden = FALSE)
    filter_columns_sent <- NULL
    observe({
      m <- metadata()
      choices <- if (!is.null(m)) names(m$values) else character()
      if (identical(choices, filter_columns_sent)) return()
      filter_columns_sent <<- choices
      updateSelectizeInput(session, "filter_column", choices = choices, selected = character(0), server = TRUE)
    })
    observeEvent(input$filter_column, {
      if (filter_kind() != "text") return()
      values <- metadata()$values[[input$filter_column]]
      updateSelectizeInput(session, "filter_values", choices = sort_text(unique(values[!is.na(values)])), server = TRUE)
    })

    add_problem <- reactiveVal(NULL)
    observeEvent(input$filter_add, {
      kind <- filter_kind()
      cond <- if (kind == "number") {
        filter_condition(input$filter_column, input$filter_op, typed_number(input$filter_value) %||% NA_real_)
      } else {
        filter_condition(input$filter_column, "is", as.character(input$filter_values))
      }
      if (length(usable_conditions(metadata(), list(cond))) == 0) {
        add_problem(if (kind == "number") text_filter_needs_number() else text_filter_needs_values())
        return()
      }
      add_problem(NULL)
      conditions(c(conditions(), list(cond)))
    })
    # the cross next to a condition (its place in the list)
    observeEvent(input$filter_remove, {
      i <- input$filter_remove$i
      now <- conditions()
      if (isTRUE(i >= 1 && i <= length(now))) conditions(now[-i])
    })

    output$filter_status <- renderUI({
      t <- ft()
      shown_now <- shown()
      used <- in_use()
      tagList(
        if (!is.null(add_problem())) p(class = "roiprot-filter-problem", add_problem()),
        if (length(used) > 0) {
          tagList(
            tags$ul(
              class = "roiprot-filter-conditions",
              lapply(seq_along(used), function(i) {
                tags$li(
                  span(condition_text(used[[i]])),
                  tags$button(
                    type = "button", class = "btn-close roiprot-filter-remove",
                    `aria-label` = paste("Remove", condition_text(used[[i]])),
                    onclick = sprintf(
                      "Shiny.setInputValue('%s', {i: %d, at: Date.now()}, {priority: 'event'})",
                      session$ns("filter_remove"), i
                    )
                  )
                )
              })
            ),
            p(class = "roiprot-filter-count", text_filter_count(length(t$features), length(all_rows()$features))),
            if (isTRUE(!is.na(shown_now) && !shown_now %in% t$features)) {
              p(class = "roiprot-filter-note", text_filter_shown_outside(shown_now))
            }
          )
        }
      )
    })

    output$has_table <- reactive(!is.null(all_rows()))
    outputOptions(output, "has_table", suspendWhenHidden = FALSE)

    # opens on its own when feature metadata is linked
    had_table <- FALSE
    observe({
      has <- !is.null(all_rows())
      if (has && !had_table) bslib::toggle_sidebar("panel", open = TRUE)
      had_table <<- has
    })

    # "Columns": the ones shown at first, again when the columns change
    picked <- reactiveVal(NULL)
    choices_sent <- NULL
    observe({
      t <- all_rows()
      choices <- if (!is.null(t)) setdiff(names(t$table), "Feature")
      if (identical(choices, choices_sent)) return()
      choices_sent <<- choices
      picked(NULL)
      if (!is.null(t)) updateSelectizeInput(session, "columns", choices = choices, selected = setdiff(t$shown, "Feature"))
    })
    observeEvent(input$columns, picked(input$columns %||% character()), ignoreNULL = FALSE, ignoreInit = TRUE)

    # the table is drawn again only when its columns change; new values
    # (e.g. another quantity) replace its rows, so its sorting, search and
    # page stay
    columns <- reactiveVal(NULL)
    observe({
      t <- ft()
      columns(if (!is.null(t)) feature_table_columns(t, picked()))
    })
    output$table <- DT::renderDT({
      cols <- columns()
      t <- isolate(ft())
      req(t, cols)
      feature_datatable(t, cols)
    }, server = TRUE)
    proxy <- DT::dataTableProxy("table")
    rows_sent <- NULL
    observe({
      t <- ft()
      cols <- isolate(columns())
      req(t, identical(cols, feature_table_columns(t, isolate(picked()))))
      # only once the table is drawn (DT stops on a table not there yet):
      # its state, not its rows, since a table with no rows has none (DT
      # sends [], which Shiny keeps as NULL), and the rows would never be
      # sent again once a filter passed nothing
      req(!is.null(isolate(input$table_state)))
      # back to the first page when the rows change (e.g. a new condition)
      n <- nrow(t$table)
      DT::replaceData(proxy, t$table[cols], resetPaging = !identical(n, rows_sent), rownames = FALSE, clearSelection = "none")
      rows_sent <<- n
    })

    # a click on a row shows its feature; the row of the feature shown is
    # selected (also after the search or the back link)
    clicks <- 0L
    observeEvent(input$table_rows_selected, {
      t <- ft()
      row <- input$table_rows_selected
      if (is.null(t) || length(row) != 1) return()
      f <- t$features[row]
      if (identical(f, shown())) return()
      clicks <<- clicks + 1L
      show_feature(list(feature = f, n = clicks))
    })
    observe({
      t <- ft()
      columns()
      # once the table is drawn (and again after each search)
      req(t, input$table_rows_all)
      row <- match(shown(), t$features)
      if (!identical(as.integer(isolate(input$table_rows_selected)), as.integer(row[!is.na(row)]))) {
        DT::selectRows(proxy, if (is.na(row)) NULL else row)
      }
    })

    # "Download the filtered features": the rows as shown (filtered, searched, sorted), in
    # their order on screen, with all columns
    output$download <- downloadHandler(
      filename = function() feature_table_file_name(),
      content = function(file) {
        t <- ft()
        req(t)
        write_feature_table(t, input$table_rows_all, file)
      },
      contentType = "text/csv"
    )

    list(conditions = conditions)
  })
}

#' The Filter features table as DT shows it
#'
#' @param ft From `feature_table()`.
#' @param columns The columns to show.
#' @noRd
feature_datatable <- function(ft, columns) {
  data <- ft$table[columns]
  numbers <- columns[ft$types[columns] == "number"]
  table <- DT::datatable(
    data,
    rownames = FALSE, selection = list(mode = "single", target = "row"), style = "bootstrap5",
    class = "compact hover", escape = TRUE,
    options = list(
      # the table in a box of its own that scrolls both ways (custom.css)
      pageLength = 25, lengthChange = FALSE, dom = 'f<"roiprot-dt-scroll"t>ip', autoWidth = FALSE,
      language = list(search = "Search:", info = "_START_ to _END_ of _TOTAL_ features",
                      infoFiltered = "(of _MAX_)", infoEmpty = "No features")
    )
  )
  if (length(numbers) > 0) table <- DT::formatSignif(table, numbers, digits = 3)
  table
}
