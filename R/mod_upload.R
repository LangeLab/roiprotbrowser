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
#' The name and checksum of each file in use are kept for saved work (see
#' `mod_save_server()`). Files from saved work ("Everything") are read the
#' same way, with a note next to their field.
#'
#' @param id Module ID.
#' @param limits From `upload_limits()`.
#' @param after_project UI put right under the project file's field (the
#'   typed scale fields, `mod_dataset_scale_ui()`), or `NULL`.
#'
#' @return The server returns a list: one reactive per file, `image`,
#'   `rois`, `project`, `table` (the reader's result, or `NULL`); `files`, a
#'   reactive with each file's `name`, `md5` and `path` (`NULL` if none, or
#'   if it could not be read; a project from saved work has no path); and
#'   `use_saved(files, project)`, which takes the files of saved work: the
#'   `image`, `rois` and `table` as `list(path, name)` (`NULL` clears that
#'   file), and the `project` as `list(part, fingerprint)` or `NULL`.
#' @noRd
mod_upload_ui <- function(id, limits = upload_limits(), after_project = NULL) {
  ns <- NS(id)
  inputs <- list(
    image = list("Image (PNG, JPEG or TIFF)", c(".png", ".jpg", ".jpeg", ".tif", ".tiff")),
    rois = list("ROI shapes (GeoJSON from QuPath)", c(".geojson", ".json")),
    project = list("QuPath project file (recommended)", ".qpproj"),
    table = list("Feature table (CSV or TSV, or a Spectronaut report)", c(".csv", ".tsv", ".txt"))
  )
  kinds <- upload_kinds()
  tagList(lapply(names(inputs), function(kind) {
    # one block, so the sidebar's gap does not come between the field and its message
    block <- div(
      class = "roiprot-upload",
      upload_input(ns(kind), inputs[[kind]][[1]], inputs[[kind]][[2]], limits[[kinds[[kind]]$limit]]),
      div(class = "roiprot-upload-status", uiOutput(ns(paste0(kind, "_status"))))
    )
    if (kind == "project") tagList(block, after_project) else block
  }))
}

#' @rdname mod_upload_ui
#' @noRd
mod_upload_server <- function(id, limits = upload_limits()) {
  moduleServer(id, function(input, output, session) {
    readers <- list(image = read_image, rois = read_rois, project = read_qupath_project, table = read_feature_table)
    parts <- reactiveValues()
    files <- reactiveValues() # name, checksum and path of each file in use
    status <- reactiveValues() # shown next to each field
    folders <- new.env(parent = emptyenv()) # the upload folder of each file
    session$onSessionEnded(function() {
      for (folder in as.list(folders)) remove_upload(folder)
    })

    # reads a file once, and keeps its folder until it is replaced
    take_file <- function(kind, path, name, note = NULL) {
      remove_upload(folders[[kind]])
      folders[[kind]] <- dirname(path)
      result <- withProgress(
        message = text_reading(kind),
        read_safely(readers[[kind]](path, limits = limits))
      )
      problem <- result$messages$level == "problem"
      ok <- !any(problem)
      parts[[kind]] <- if (ok) result else NULL
      files[[kind]] <- if (ok) c(file_fingerprint(path, name), list(path = path))
      status[[kind]] <- if (ok && !is.null(note)) new_messages("note", note) else result$messages[problem, ]
    }
    clear_file <- function(kind) {
      remove_upload(folders[[kind]])
      folders[[kind]] <- NULL
      parts[[kind]] <- NULL
      files[[kind]] <- NULL
      status[[kind]] <- NULL
    }

    lapply(names(readers), function(kind) {
      observeEvent(input[[kind]], {
        file <- input[[kind]]
        take_file(kind, file$datapath, file$name)
      })

      # stopped in the browser: nothing was sent, the last good file stays
      observeEvent(input[[paste0(kind, "_too_large")]], {
        k <- upload_kinds()[[kind]]
        size_mb <- input[[paste0(kind, "_too_large")]]$size / 1024^2
        status[[kind]] <- new_messages("problem", text_too_large(k$what, size_mb, limits[[k$limit]], k$advice))
      })

      output[[paste0(kind, "_status")]] <- renderUI(messages_ui(status[[kind]]))
    })

    # the files of saved work, read as if uploaded; the project file is not
    # in saved work, only what the app read from it
    use_saved <- function(saved, project) {
      for (kind in c("image", "rois", "table")) {
        f <- saved[[kind]]
        if (is.null(f)) clear_file(kind) else take_file(kind, f$path, f$name, text_from_saved_work(f$name))
      }
      clear_file("project")
      if (!is.null(project)) {
        parts$project <- project$part
        files$project <- project$fingerprint
        status$project <- new_messages("note", text_from_saved_work(project$fingerprint$name))
      }
    }

    exportTestValues(folders = as.list(folders))
    c(
      sapply(names(readers), function(kind) reactive(parts[[kind]]), simplify = FALSE),
      list(files = reactive(reactiveValuesToList(files)), use_saved = use_saved)
    )
  })
}

#' Which of the four files are in
#'
#' A file is in when the app has it and could read it: no file, or a file
#' with a problem, is not in. Files from saved work are in too. The
#' "You'll need" lines on the "How to use" tab are ticked from this
#' (`inst/app/www/help_checklists.js`).
#'
#' @param files The list given by `files()` of `mod_upload_server()`.
#' @return A named logical vector: `image`, `rois`, `project`, `table`.
#' @noRd
files_in <- function(files) {
  kinds <- c("image", "rois", "project", "table")
  vapply(kinds, function(kind) !is.null(files[[kind]]), logical(1))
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
