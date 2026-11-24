#' "Try it with demo data" and "See a finished figure" (#32)
#'
#' With `run_app(demo_data = "path")`, "Home" has a "Try it with demo data"
#' button and, when the demo folder has saved work, a "See a finished
#' figure" link (see `home_page()`); the sidebar has a "Try it with demo
#' data" link above the uploads (`demo_link()`). They are plain links with
#' `data-roiprot-demo="files"` or `"saved"`; a click sends it to the
#' server (`inst/app/www/demo_data.js`).
#'
#' A click shows "Browse and make figures" and loads the demo: the four
#' files as if uploaded (`use_demo()` of `mod_upload_server()`), or the
#' saved work as if opened in "Continue saved work". Nothing is uploaded,
#' and the demo folder is never deleted. When files are already loaded,
#' the app asks first, since they would be replaced.
#'
#' @param id Module ID.
#' @param demo From `app_demo_data()`: the demo data, or `NULL`.
#' @param upload The list returned by `mod_upload_server()`.
#' @param open_saved `open` of `mod_save_server()`.
#'
#' @return The server returns a reactive with the messages to show next to
#'   the figure: the demo folder's note while its image is in use.
#' @noRd
mod_demo_server <- function(id, demo, upload, open_saved) {
  moduleServer(id, function(input, output, session) {
    if (is.null(demo)) return(reactive(new_messages()))

    load_demo <- function(kind) {
      bslib::nav_select("page", "figure", session = session$rootScope())
      if (kind == "files") {
        upload$use_demo(demo$files)
      } else {
        open_saved(demo$saved$path, note = text_from_demo)
      }
    }

    asked <- reactiveVal(NULL) # what to load once the user says yes
    observeEvent(input$open, {
      kind <- input$open
      if (!(length(kind) == 1 && kind %in% c("files", "saved"))) return()
      if (kind == "saved" && is.null(demo$saved)) return()
      # (a feature metadata table alone does not need asking)
      if (!any(files_in(upload$files())[setdiff(names(files_in(list())), "metadata")])) return(load_demo(kind))
      asked(kind)
      showModal(modalDialog(
        title = text_demo_replace_title(),
        text_demo_replace(),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(session$ns("confirm"), text_demo_replace_ok(), class = "roiprot-button")
        ),
        easyClose = TRUE
      ))
    })
    observeEvent(input$confirm, {
      removeModal()
      kind <- asked()
      asked(NULL)
      if (!is.null(kind)) load_demo(kind)
    })

    reactive({
      image <- upload$files()$image
      if (is.null(demo$note) || is.null(image) || !identical(image$md5, demo$image_md5)) return(new_messages())
      new_messages("note", text_demo_note(demo$note))
    })
  })
}

#' The sidebar's "Try it with demo data" link
#'
#' A plain link (see `mod_demo_server()`); shown only with demo data.
#' @noRd
demo_link <- function() {
  tags$a(href = "#", `data-roiprot-demo` = "files", text_demo_button())
}
