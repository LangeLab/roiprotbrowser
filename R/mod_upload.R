#' Upload the four files
#'
#' Four file inputs, each with Shiny's progress bar. Each file is read once
#' with its reader when it arrives; a file that cannot be used gets its
#' problem shown next to it. Notes and warnings are shown with the
#' dataset's messages, next to the figure.
#'
#' A file over its size limit is stopped in the browser before it is sent
#' (`inst/app/www/upload_size.js`), with a message saying what to do.
#' Uploads stay in Shiny's temporary folder; each one is deleted when it is
#' replaced and when the session ends.
#'
#' @param id Module ID.
#' @param limits From `upload_limits()`.
#'
#' @return The server returns a list of reactives, one per file: `image`,
#'   `rois`, `project`, `table` (the reader's result, or `NULL`).
#' @noRd
mod_upload_ui <- function(id, limits = upload_limits()) {
  ns <- NS(id)
  inputs <- list(
    image = list("Image (PNG, JPEG or TIFF)", c(".png", ".jpg", ".jpeg", ".tif", ".tiff")),
    rois = list("ROI shapes (GeoJSON from QuPath)", c(".geojson", ".json")),
    project = list("QuPath project file (recommended)", ".qpproj"),
    table = list("Feature table (CSV or TSV)", c(".csv", ".tsv", ".txt"))
  )
  kinds <- upload_kinds()
  tagList(lapply(names(inputs), function(kind) {
    tagList(
      upload_input(ns(kind), inputs[[kind]][[1]], inputs[[kind]][[2]], limits[[kinds[[kind]]$limit]]),
      div(class = "roiprot-upload-status", uiOutput(ns(paste0(kind, "_status"))))
    )
  }))
}

#' @rdname mod_upload_ui
#' @noRd
mod_upload_server <- function(id, limits = upload_limits()) {
  moduleServer(id, function(input, output, session) {
    readers <- list(image = read_image, rois = read_rois, project = read_qupath_project, table = read_feature_table)
    parts <- reactiveValues()
    problems <- reactiveValues()
    folders <- new.env(parent = emptyenv()) # the upload folder of each file
    session$onSessionEnded(function() {
      for (folder in as.list(folders)) remove_upload(folder)
    })

    lapply(names(readers), function(kind) {
      observeEvent(input[[kind]], {
        file <- input[[kind]]
        remove_upload(folders[[kind]])
        folders[[kind]] <- dirname(file$datapath)
        result <- withProgress(
          message = text_reading(kind),
          read_safely(readers[[kind]](file$datapath, limits = limits))
        )
        problem <- result$messages$level == "problem"
        parts[[kind]] <- if (any(problem)) NULL else result
        problems[[kind]] <- result$messages[problem, ]
      })

      # stopped in the browser: nothing was sent, the last good file stays
      observeEvent(input[[paste0(kind, "_too_large")]], {
        k <- upload_kinds()[[kind]]
        size_mb <- input[[paste0(kind, "_too_large")]]$size / 1024^2
        problems[[kind]] <- new_messages("problem", text_too_large(k$what, size_mb, limits[[k$limit]], k$advice))
      })

      output[[paste0(kind, "_status")]] <- renderUI(messages_ui(problems[[kind]]))
    })

    exportTestValues(folders = as.list(folders))
    sapply(names(readers), function(kind) reactive(parts[[kind]]), simplify = FALSE)
  })
}

#' Delete an upload folder
#'
#' Only a folder inside R's temporary folder (where Shiny puts uploads) is
#' deleted.
#'
#' @param folder The folder, or `NULL`.
#' @noRd
remove_upload <- function(folder) {
  if (is.null(folder) || !dir.exists(folder)) return(invisible(FALSE))
  temp <- normalizePath(tempdir(), winslash = "/")
  folder <- normalizePath(folder, winslash = "/")
  if (!startsWith(folder, paste0(temp, "/"))) return(invisible(FALSE))
  unlink(folder, recursive = TRUE)
  invisible(TRUE)
}
