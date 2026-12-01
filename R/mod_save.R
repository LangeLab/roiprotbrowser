#' Save and reopen work
#'
#' Two parts of the page that share one module ID: the field to open saved
#' work, under the uploads (`mod_save_open_ui()`), and the choice of what
#' to save with its button, at the end of the sidebar (`mod_save_ui()`).
#' Saved work is downloaded and opened again later; nothing is kept on the
#' server (see `saved_work` for what a file holds).
#'
#' Opening:
#' * a style file is applied at once;
#' * a settings file waits until the files it was saved with are uploaded
#'   (in any order, before or after opening it), then the settings are put
#'   back as far as they fit the files (see `fit_saved_work()`);
#' * an "Everything" zip brings its files with it (see
#'   `mod_upload_server()`), so the settings are put back at once.
#'
#' Putting back means writing the saved state into the modules: the number
#' or category switches here, then the reading choices
#' (`mod_dataset_server()`, priority 20), then the figure and export
#' controls (`mod_figure_server()` and `mod_export_server()`, priority -5).
#'
#' Unsaved work: the browser warns before the tab is closed while the work
#' differs both from what the app shows on its own for the files and from
#' what was last saved or opened (see `work_state()`). A settings or
#' "Everything" file counts as saved; a style file does not, since it does
#' not keep the work with the data.
#'
#' @param id Module ID.
#' @param limits From `upload_limits()`.
#' @param upload The list returned by `mod_upload_server()`.
#' @param found The list returned by `mod_dataset_server()`.
#' @param settings The settings reactive from `mod_export_server()`.
#' @param app The app's own settings, from `mod_figure_server()`.
#' @param column_types The `reactiveVal` with the number or category
#'   switches (see `app_server()`).
#' @param restore A `reactiveVal` that gets the saved work to put back,
#'   as `list(content, n)` (`n` counts, so the same work can be put back
#'   twice); the other modules watch it.
#' @param filter A reactive with the Filter features table's filter conditions
#'   (see `mod_feature_table_server()`), saved with the work.
#' @param opening A `reactiveVal` set to `TRUE` while saved work (settings
#'   or everything) is being opened: from the click until the work is all
#'   back (it then matches what was opened, see `work_state()`), the file
#'   cannot be opened, or at most `opening_timeout()` seconds. The figure
#'   shows a message meanwhile (see `mod_figure_server()`). While a
#'   settings file waits for its files, it is not.
#'
#' @return The server returns a list: `messages`, a reactive with the
#'   messages about the work put back (for "What the app found"), and
#'   `open(path, note)`, which opens saved work from a file that stays
#'   where it is (the demo's example, "See a finished figure"), as if it
#'   were opened here; `note` is the note next to each upload field (a
#'   function of the file's name).
#' @noRd
mod_save_open_ui <- function(id, limits = upload_limits()) {
  ns <- NS(id)
  # one block, like the uploads above it (mod_upload_ui())
  div(
    class = "roiprot-upload",
    upload_input(ns("open"), "Continue saved work (optional)", c(".json", ".zip"), limits$saved_mb),
    div(class = "roiprot-upload-status", uiOutput(ns("open_status"))),
    helpText(text_open_help())
  )
}

#' @rdname mod_save_open_ui
#' @noRd
mod_save_ui <- function(id, limits = upload_limits()) {
  ns <- NS(id)
  tagList(
    radioButtons(ns("type"), "What to save", choices = save_type_choices()),
    download_button(ns("save"), "Save", text_download_busy_save()),
    helpText(text_save_help(limits$saved_mb)),
    uiOutput(ns("messages"))
  )
}

#' @rdname mod_save_open_ui
#' @noRd
mod_save_server <- function(id, upload, found, settings, app, column_types, restore, limits = upload_limits(),
                            filter = reactive(list()), opening = reactiveVal(FALSE)) {
  moduleServer(id, function(input, output, session) {
    fingerprints <- reactive(lapply(upload$files(), function(f) f[c("name", "md5")]))

    # ---- unsaved work ----
    work <- reactive(work_state(settings(), app(), found$choices(), column_types(), filter()))
    # what the app shows on its own for these files: the first feature,
    # every setting as it starts
    untouched <- reactive({
      d <- found$dataset()
      first <- if (is.null(d) || length(d$features) == 0) NA_character_ else names(d$features)[1]
      work_state(figure_settings(view = list(feature = first)))
    })
    last_saved <- reactiveVal(NULL)
    unsaved <- reactive(!work() %in% c(untouched(), last_saved()))
    sent_unsaved <- NULL
    observe({
      now <- unsaved()
      if (identical(now, sent_unsaved)) return()
      session$sendCustomMessage("roiprot_unsaved_work", now)
      sent_unsaved <<- now
    })

    # ---- saving ----
    save_messages <- reactiveVal(new_messages())
    output$messages <- renderUI(messages_ui(save_messages()))
    output$save <- downloadHandler(
      filename = function() saved_file_name(input$type),
      content = function(file) {
        on.exit(download_done(session, "save"), add = TRUE)
        type <- input$type
        result <- tryCatch(
          {
            content <- saved_work(type, settings(), app = app(), inputs = list(
              files = fingerprints(), choices = found$choices(), column_types = column_types(),
              project_images = upload$project()$images, filter = filter()
            ), dataset = found$dataset())
            if (type == "everything") {
              files <- upload$files()
              data_files <- lapply(
                c(image = "image", rois = "rois", table = "table", spatialdata = "spatialdata", metadata = "metadata"),
                function(k) files[[k]]$path
              )
              withProgress(message = "Saving your work", {
                write_saved_work(content, file, data_files, upload$image()$format %||% "png", limits)
              })
            } else {
              write_saved_work(content, file)
            }
          },
          error = function(e) e
        )
        if (inherits(result, "error")) {
          text <- if (inherits(result, "roiprot_problem")) conditionMessage(result) else text_save_failed(conditionMessage(result))
          save_messages(new_messages("problem", text))
          stop(text, call. = FALSE)
        }
        save_messages(new_messages())
        if (type != "style") last_saved(work())
      }
    )

    # ---- opening ----
    open_status <- reactiveVal(NULL)
    output$open_status <- renderUI(messages_ui(open_status()))
    pending <- reactiveVal(NULL) # settings waiting for their files
    restored <- 0L
    put_back <- function(content) {
      restored <<- restored + 1L
      # the work as it will be once every part is back (that takes a few
      # steps, and replies from the browser)
      if (content$about$save_type != "style") last_saved(saved_work_state(content))
      if (!is.null(content$input_files)) column_types(content$input_files$column_types)
      restore(list(content = content, n = restored))
    }
    restore_messages <- reactiveVal(new_messages())

    # opens saved work from a file: an upload (deleted once read) or the
    # demo's example (kept); `note` is the note next to each upload field
    open_saved <- function(path, uploaded = FALSE, note = text_from_saved_work) {
      opening_started(Sys.time())
      opening(TRUE)
      result <- withProgress(
        message = "Opening your saved work",
        read_safely(read_saved_work(path, limits))
      )
      if (uploaded) remove_upload(dirname(path))
      pending(NULL)
      if (is.null(result$content)) {
        open_status(result$messages)
        opening(FALSE)
        return()
      }
      content <- result$content
      if (content$about$save_type == "style") {
        opening(FALSE)
        open_status(new_messages("note", text_style_applied()))
        put_back(content)
        return()
      }
      open_status(NULL)
      # the switch above the upload fields: the kind of files it was saved with
      upload$set_source(if (is.null(content$input_files$files$spatialdata)) "qupath" else "spatialdata")
      if (content$about$save_type == "everything") {
        project <- saved_project_part(content)
        upload$use_saved(
          result$files,
          if (!is.null(project)) list(part = project, fingerprint = content$input_files$files$project),
          note
        )
      }
      pending(content)
    }
    observeEvent(input$open, open_saved(input$open$datapath, uploaded = TRUE))

    observeEvent(input$open_too_large, {
      k <- upload_kinds()$saved
      size_mb <- input$open_too_large$size / 1024^2
      open_status(new_messages("problem", text_too_large(k$what, size_mb, limits[[k$limit]], k$advice)))
    })

    # a new file after the work was put back: its messages are out of date
    observeEvent(fingerprints(), {
      if (is.null(pending())) restore_messages(new_messages())
    }, ignoreInit = TRUE)

    # put the settings back once the files they were saved with are in;
    # after a new image has dropped its crop (priority 10) and new files
    # have reset the reading choices (priority 0)
    observe({
      content <- pending()
      req(content)
      saved <- Filter(Negate(is.null), content$input_files$files)
      now <- fingerprints()
      waiting <- setdiff(names(saved), names(Filter(Negate(is.null), now)))
      if (length(waiting) > 0) {
        open_status(new_messages("note", text_saved_waiting(saved[waiting])))
        return()
      }
      parts <- list(
        image = upload$image(), rois = upload$rois(), project = upload$project(), table = upload$table(),
        spatialdata = upload$spatialdata(), metadata = upload$metadata(), source = upload$source()
      )
      fit <- fit_saved_work(content, parts, now, limits)
      pending(NULL)
      open_status(NULL)
      restore_messages(fit$messages)
      put_back(fit$content)
    }, priority = -10)

    # the message over the figure goes once the work is all back, or after
    # a while in any case (a setting that cannot come back must not keep it)
    opening_started <- reactiveVal(NULL)
    observe({
      req(isTRUE(opening()))
      waiting_for_files <- !is.null(pending()) && length(open_status()$text) > 0
      back <- is.null(pending()) && identical(work(), last_saved())
      late <- difftime(Sys.time(), opening_started() %||% Sys.time(), units = "secs") > opening_timeout()
      if (waiting_for_files || back || late) {
        opening(FALSE)
      } else {
        invalidateLater(250)
      }
    })

    exportTestValues(waiting = !is.null(pending()), unsaved = unsaved(), opening = isTRUE(opening()))

    list(messages = restore_messages, open = open_saved)
  })
}

#' How long the message over the figure stays at most while saved work is
#' opened, in seconds
#' @noRd
opening_timeout <- function() 20

#' The choices for "What to save"
#' @noRd
save_type_choices <- function() {
  c(
    "Settings only" = "settings",
    "Everything (with your files, as one zip)" = "everything",
    "Style only (to use with other data)" = "style"
  )
}

#' The name of a saved file, e.g. "roiprot-settings-2026-11-01.json"
#'
#' @param type "settings", "style" or "everything".
#' @param date The day of saving.
#' @noRd
saved_file_name <- function(type, date = Sys.Date()) {
  name <- c(settings = "settings", style = "style", everything = "work")[[type]]
  sprintf("roiprot-%s-%s.%s", name, format(date, "%Y-%m-%d"), if (type == "everything") "zip" else "json")
}
