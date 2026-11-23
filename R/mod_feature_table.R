#' The feature table, in a sidebar on the right of the figure (#21)
#'
#' One row per feature with its metadata (see `feature_table()`), sortable
#' and searchable (DT, searched and sorted on the server, so thousands of
#' precursors stay quick). A click on a row shows that feature on the map,
#' with the way back of the ROI popup's lists (#27); the row of the feature
#' shown is selected. "Columns" shows or hides the columns ("Feature" is
#' always shown).
#'
#' The sidebar opens and closes like the left one. It starts closed, with
#' a short line on how to add a metadata table, so the figure keeps the
#' full width; it opens on its own when a metadata table is linked.
#'
#' @param id Module ID.
#' @param main The page's main part (the figure), next to the sidebar.
#' @param dataset A reactive with the dataset (see `mod_dataset_server()`).
#' @param shown A reactive with the feature shown on the map.
#' @param show_feature A `reactiveVal` the clicked feature is put in, as
#'   `list(feature, n)` (see `mod_figure_server()`).
#'
#' @return The server returns nothing yet.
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
        selectizeInput(
          ns("columns"), "Columns", choices = NULL, multiple = TRUE,
          options = list(plugins = list("remove_button"), placeholder = "Only the feature names")
        ),
        DT::DTOutput(ns("table"))
      )
    ),
    main
  )
}

#' @rdname mod_feature_table_ui
#' @noRd
mod_feature_table_server <- function(id, dataset, shown = reactive(NA_character_), show_feature = reactiveVal(NULL)) {
  moduleServer(id, function(input, output, session) {
    ft <- reactive(feature_table(dataset()))
    output$has_table <- reactive(!is.null(ft()))
    outputOptions(output, "has_table", suspendWhenHidden = FALSE)

    # opens on its own when a metadata table is linked
    had_table <- FALSE
    observe({
      has <- !is.null(ft())
      if (has && !had_table) bslib::toggle_sidebar("panel", open = TRUE)
      had_table <<- has
    })

    # "Columns": the ones shown at first, again when the columns change
    picked <- reactiveVal(NULL)
    choices_sent <- NULL
    observe({
      t <- ft()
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
    observe({
      t <- ft()
      cols <- isolate(columns())
      req(t, identical(cols, feature_table_columns(t, isolate(picked()))))
      DT::replaceData(proxy, t$table[cols], resetPaging = FALSE, rownames = FALSE, clearSelection = "none")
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
  })
}

#' The feature table as DT shows it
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
