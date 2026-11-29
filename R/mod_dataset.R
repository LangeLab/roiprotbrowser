#' What the app found: ROI ID and scale choices
#'
#' Builds the dataset from the uploaded files (see `app_dataset()`) and
#' shows the choices the app made, so they can be changed:
#' * drop-downs for the ROI ID (annotation name or class, and the table
#'   column, except for a Spectronaut report, where the ROI names are found
#'   in the sample names), showing the app's choice, or "Choose" when it
#'   needs one;
#' * for a Spectronaut report: "Quantity" (only when it has several, e.g.
#'   PG.Quantity for proteins and EG.TotalQuantity for precursors), "Feature
#'   names from" (gene names, protein groups or protein names) and the box
#'   "Show log2 values" (unticked for a new table, ticked for the demo's);
#' * for a SpatialData file: "Show log2 values" (unticked for a new file)
#'   and, while it is ticked, "Pseudo count" (1 at first; an empty field
#'   is 1 too);
#' * with a feature metadata table, the column with the feature names (the
#'   app's choice: the one that matches the most features);
#' * a picker when the QuPath project file has several images, or the
#'   SpatialData file (then the ROI ID is not shown: it comes from the
#'   file);
#' * fields for the downsample factor and the pixel size, when there is no
#'   project file or its sizes do not fit the image (the pixel size also
#'   when it is not known). `mod_dataset_scale_ui()` draws them; the
#'   sidebar puts them right under the project file's upload field, since
#'   they stand in for it. A link ("Type the downsample factor and
#'   pixel size", with an arrow) opens and closes them; they start closed,
#'   so all the file fields fit on the screen (open when saved work brings
#'   numbers for them).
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
#' @param restore A reactive with saved work to put back (see
#'   `mod_save_server()`): its choices made by hand.
#' @param demo From `app_demo_data()`: the demo data, or `NULL`. Its table
#'   (the same file, by checksum) starts with log2 values.
#'
#' @return The server returns a list: `dataset` (a reactive with the
#'   dataset or `NULL`), `image` (a reactive with the image in use: the
#'   upload's, or the SpatialData file's for the image chosen), `messages`
#'   (a reactive with its messages) and
#'   `choices` (a reactive with the choices made by hand: `id_source`,
#'   `id_column`, `feature_names`, `log2`, `quantity`, `image_name`,
#'   `metadata_column`, `downscale`, `pixel_size_um`, `pseudo_count`;
#'   `NULL` where the app chose).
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
      "output.show_spectronaut", ns = ns,
      # only for a report with several quantities, e.g. proteins and precursors
      conditionalPanel(
        "output.show_quantity", ns = ns,
        selectInput(ns("quantity"), "Quantity", choices = NULL)
      ),
      selectInput(ns("feature_names"), "Feature names from", choices = spectronaut_name_choices_all())
    ),
    # one box for a Spectronaut report and a SpatialData file; the pseudo
    # count only for a SpatialData file, while the box is ticked
    conditionalPanel(
      "output.show_log2", ns = ns,
      checkboxInput(ns("log2"), "Show log2 values", value = FALSE),
      conditionalPanel("output.show_spectronaut", ns = ns, helpText(text_log2_help())),
      conditionalPanel(
        "!output.show_spectronaut", ns = ns, helpText(text_log2_help_spatialdata()),
        conditionalPanel(
          "input.log2", ns = ns,
          numericInput(ns("pseudo_count"), text_pseudo_count_label(), value = 1, min = 0),
          helpText(text_pseudo_count_help())
        )
      )
    ),
    conditionalPanel(
      "output.show_image_name", ns = ns,
      selectInput(ns("image_name"), "Image in the QuPath project", choices = NULL)
    ),
    conditionalPanel(
      "output.show_metadata", ns = ns,
      selectizeInput(
        ns("metadata_column"), text_metadata_column_label(), choices = NULL,
        options = list(placeholder = "Choose")
      )
    )
  )
}

#' @rdname mod_dataset_ui
#' @noRd
mod_dataset_scale_ui <- function(id) {
  ns <- NS(id)
  # each field is one block, like the upload fields around it
  # (mod_upload_ui()); the block is inside the panel, which takes no part
  # in the layout (display: contents), so the spacing rules can reach it
  tagList(
    # closed at first, so all the file fields fit on the screen
    conditionalPanel(
      "output.show_scale_link", ns = ns, class = "roiprot-scale-panel",
      div(class = "roiprot-scale-link", actionLink(ns("scale_by_hand"), text_scale_link(FALSE)))
    ),
    conditionalPanel(
      "output.show_downscale", ns = ns, class = "roiprot-scale-panel",
      div(
        class = "roiprot-upload",
        numericInput(ns("downscale"), text_downscale_label(), value = NA, min = 1),
        helpText(text_scale_fields_help())
      )
    ),
    conditionalPanel(
      "output.show_pixel_size", ns = ns, class = "roiprot-scale-panel",
      div(
        class = "roiprot-upload",
        numericInput(ns("pixel_size_um"), upload_label(text_pixel_size_label()), value = NA, min = 0)
      )
    )
  )
}

#' @rdname mod_dataset_ui
#' @noRd
mod_dataset_server <- function(id, upload, column_types = reactive(list()), limits = upload_limits(),
                               restore = reactive(NULL), demo = NULL) {
  moduleServer(id, function(input, output, session) {
    choices <- reactiveValues(
      id_source = NULL, id_column = NULL, feature_names = NULL, log2 = NULL, quantity = NULL, image_name = NULL,
      metadata_column = NULL
    )
    # a new ROI file or table: the app chooses the ROI ID again
    observeEvent(list(upload$rois(), upload$table()), {
      choices$id_source <- NULL
      choices$id_column <- NULL
    })
    # a new table starts with its first quantity, gene names and the
    # report's values; the demo's table with log2 values (saved work put
    # back afterwards has its own choice)
    observeEvent(upload$table(), {
      choices$feature_names <- NULL
      demo_report <- !is.null(demo$table_md5) && identical(upload$files()$table$md5, demo$table_md5) &&
        identical(upload$table()$format, "spectronaut")
      choices$log2 <- if (demo_report) TRUE
      choices$quantity <- NULL
    })
    # a new metadata table: the app finds its ID column again
    observeEvent(upload$metadata(), choices$metadata_column <- NULL, ignoreNULL = FALSE)
    observeEvent(upload$project(), choices$image_name <- NULL, ignoreNULL = FALSE)
    observeEvent(upload$spatialdata(), choices$image_name <- NULL, ignoreNULL = FALSE)
    # a new SpatialData file starts with its values as they are (saved work
    # put back afterwards has its own choice)
    observeEvent(upload$spatialdata(), choices$log2 <- NULL)
    spatialdata <- reactive(!is.null(upload$spatialdata()))

    # a SpatialData file read again for the image chosen; the upload's when
    # that cannot be read (app_dataset() then says why)
    sd_part <- reactive({
      part <- upload$spatialdata()
      chosen <- spatialdata_image(part, choices$image_name, limits)
      if (is.null(chosen$image)) part else chosen
    })
    image <- reactive(if (spatialdata()) sd_part()$image else upload$image())

    # whether the scale fields are open (see the link below)
    opened <- reactiveVal(FALSE)

    typed <- debounce(reactive(list(
      downscale = typed_number(input$downscale),
      pixel_size_um = typed_number(input$pixel_size_um),
      pseudo_count = typed_number(input$pseudo_count)
    )), 600)

    # saved work: its hand choices, before the other modules put back theirs
    observeEvent(restore(), {
      saved <- restore()$content$input_files$choices
      if (is.null(saved)) return()
      for (name in c("id_source", "id_column", "feature_names", "quantity", "image_name", "metadata_column")) {
        choices[[name]] <- if (is.na(saved[[name]] %||% NA)) NULL else saved[[name]]
      }
      choices$log2 <- if (isTRUE(saved$log2)) TRUE
      updateNumericInput(session, "downscale", value = saved$downscale)
      updateNumericInput(session, "pixel_size_um", value = saved$pixel_size_um)
      updateNumericInput(session, "pseudo_count", value = saved$pseudo_count %||% NA %|NA|% 1)
      # saved numbers are shown open, so the user sees they are in use
      if (!is.na(saved$downscale %||% NA) || !is.na(saved$pixel_size_um %||% NA)) opened(TRUE)
    }, priority = 20)

    built <- reactive({
      parts <- list(
        image = upload$image(), rois = upload$rois(), project = upload$project(), table = upload$table(),
        spatialdata = sd_part(), metadata = upload$metadata(), source = upload$source()
      )
      app_dataset(parts, c(reactiveValuesToList(choices), typed(), list(column_types = column_types())), limits)
    })
    dataset <- reactive(built()$dataset)

    # show the app's choices in the drop-downs
    metadata_sent <- NULL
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
      if (identical(d$table$format, "spectronaut")) {
        if (length(d$table$quantity_choices) > 1) {
          updateSelectInput(session, "quantity", choices = d$table$quantity_choices, selected = d$table$quantity)
        }
        updateSelectInput(session, "feature_names", choices = d$table$name_choices, selected = d$table$feature_names)
      }
      if (d$table$format %in% c("spectronaut", "spatialdata")) updateCheckboxInput(session, "log2", value = d$table$log2)
      project <- upload$project()
      if (!is.null(project) && nrow(project$images) > 1) {
        updateSelectInput(
          session, "image_name", label = text_image_name_label(FALSE),
          choices = c("Choose" = "", project$images$name), selected = d$scale$image_name %|NA|% ""
        )
      }
      metadata <- upload$metadata()
      if (!is.null(metadata) && !is.null(d$metadata)) {
        # sent only when it changes, and as it is (a metadata table has few
        # columns): the dataset is built several times while saved work is
        # put back, and a list loaded from the server (server = TRUE) that
        # is sent again while the last one is still loading leaves the
        # field empty
        update <- list(
          choices = names(metadata$table), selected = if (is.na(d$metadata$id_column)) character(0) else d$metadata$id_column
        )
        if (!identical(update, metadata_sent)) {
          updateSelectizeInput(session, "metadata_column", choices = update$choices, selected = update$selected)
          metadata_sent <<- update
        }
      }
      if (length(d$spatialdata$image_names) > 1) {
        updateSelectInput(
          session, "image_name", label = text_image_name_label(TRUE),
          choices = d$spatialdata$image_names, selected = d$spatialdata$image_name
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
    pick("feature_names", function(d) d$table$feature_names)
    pick("quantity", function(d) d$table$quantity)
    pick("metadata_column", function(d) d$metadata$id_column)
    observeEvent(input$log2, {
      d <- dataset()
      if (!is.null(d) && !identical(isTRUE(input$log2), isTRUE(d$table$log2))) choices$log2 <- isTRUE(input$log2)
    }, ignoreInit = TRUE)

    # the ROI ID of a SpatialData file comes from the file
    output$show_id <- reactive(!is.null(dataset()) && is.null(dataset()$spatialdata))
    # a Spectronaut report has no column to choose: the ROI names are found
    # in the sample names
    output$show_id_column <- reactive({
      table <- upload$table()
      !is.null(table) && !identical(table$format, "spectronaut")
    })
    output$show_spectronaut <- reactive(identical(dataset()$table$format, "spectronaut"))
    output$show_log2 <- reactive(isTRUE(dataset()$table$format %in% c("spectronaut", "spatialdata")))
    output$show_quantity <- reactive(length(dataset()$table$quantity_choices) > 1)
    output$show_metadata <- reactive(!is.null(dataset()$metadata))
    output$show_image_name <- reactive({
      project <- upload$project()
      (!is.null(project) && nrow(project$images) > 1) || length(dataset()$spatialdata$image_names) > 1
    })
    # The scale fields: while the scale is not known (no project file, or
    # one that does not give it) or a number is typed in them (it wins), a
    # link under the project file opens and closes them. A SpatialData file
    # gives the factor, so only the pixel size can be needed.
    factor_needed <- reactive({
      d <- dataset()
      if (identical(upload$source(), "spatialdata")) return(FALSE)
      is.null(upload$project()) || !is.null(typed_number(input$downscale)) ||
        (!is.null(d) && d$scale$status %in% c("type factor", "does not fit"))
    })
    pixel_size_needed <- reactive({
      d <- dataset()
      factor_needed() || !is.null(typed_number(input$pixel_size_um)) ||
        (!is.null(d) && is.na(d$scale$pixel_width_um))
    })
    observeEvent(input$scale_by_hand, opened(!opened()))
    observeEvent(list(opened(), upload$source()), {
      updateActionLink(session, "scale_by_hand", label = text_scale_link(opened(), identical(upload$source(), "spatialdata")))
    })
    output$show_downscale <- reactive(factor_needed() && opened())
    output$show_pixel_size <- reactive(pixel_size_needed() && opened())
    output$show_scale_link <- pixel_size_needed
    for (name in c(
      "show_id", "show_id_column", "show_spectronaut", "show_log2", "show_quantity", "show_image_name", "show_metadata",
      "show_downscale", "show_pixel_size", "show_scale_link"
    )) {
      outputOptions(output, name, suspendWhenHidden = FALSE)
    }

    list(
      dataset = dataset, image = image, messages = reactive(built()$messages),
      choices = reactive(c(reactiveValuesToList(choices), typed()))
    )
  })
}

#' The choices for "ROI ID from"
#' @param needs_choice Add an empty "Choose" first.
#' @noRd
id_source_choices <- function(needs_choice) {
  choices <- c("Annotation name" = "name", "Annotation class" = "class")
  if (needs_choice) c("Choose" = "", choices) else choices
}

#' Every choice for "Feature names from" (a report shows those it has)
#' @noRd
spectronaut_name_choices_all <- function() {
  spectronaut_name_choices(data.frame(groups = "a", genes = "a", names = "a"))
}

#' A typed number, or `NULL` when the field is empty
#' @noRd
typed_number <- function(x) {
  if (is.null(x) || length(x) != 1 || is.na(x)) NULL else x
}
