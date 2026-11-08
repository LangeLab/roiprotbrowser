#' Show messages calmly
#'
#' Problems first, then warnings, then notes. Each level has its own look
#' (see `inst/app/www/custom.css`) and a word in front, so it does not rely
#' on color alone. Only problems look like errors.
#'
#' @param messages A messages table (see `new_messages()`).
#' @return A list of tags, or `NULL` when there are no messages.
#' @noRd
messages_ui <- function(messages) {
  if (is.null(messages) || nrow(messages) == 0) return(NULL)
  words <- c(note = "Note", warning = "Please check", problem = "Problem")
  rows <- order(-match(messages$level, message_levels))
  tags$ul(
    class = "roiprot-messages",
    lapply(rows, function(i) {
      level <- messages$level[i]
      tags$li(
        class = paste0("roiprot-message roiprot-", level),
        tags$span(class = "roiprot-message-level", words[[level]]),
        messages$text[i]
      )
    })
  )
}

#' A file input that knows its size limit
#'
#' The limit is written on the input, so the browser can stop a file that
#' is too large before it is sent (`inst/app/www/upload_size.js`).
#'
#' A part of the label in brackets at the end, e.g. "(PNG, JPEG or TIFF)",
#' is shown smaller and in grey (`.roiprot-label-detail` in `custom.css`),
#' so the name of the file stands out.
#'
#' @param id,label,accept As in [shiny::fileInput()].
#' @param max_mb The size limit, in MB.
#' @noRd
upload_input <- function(id, label, accept, max_mb) {
  input <- fileInput(id, upload_label(label), accept = accept, buttonLabel = "Choose file", placeholder = "No file yet")
  htmltools::tagQuery(input)$find("input")$filter(function(x, i) identical(x$attribs$type, "file"))$
    addAttrs(`data-max-mb` = max_mb)$allTags()
}

#' A file input's label, with the part in brackets at the end in its own
#' span (see `upload_input()`)
#' @noRd
upload_label <- function(label) {
  parts <- regmatches(label, regexec("^(.*?) (\\(.*\\))$", label))[[1]]
  if (length(parts) != 3) return(label)
  tagList(parts[2], " ", tags$span(class = "roiprot-label-detail", parts[3]))
}

#' A download button that shows when its file is on its way
#'
#' A click shows `busy_text` below the button, with a spinner, and the
#' button cannot be clicked again until the server says the file is made
#' (`download_done()`, at the end of the download handler); so the user
#' sees that the click worked and does not make the file twice
#' (`inst/app/www/download_busy.js`). The line below the button is a status
#' region, so screen readers read the words too.
#'
#' @param id,label As in [shiny::downloadButton()].
#' @param busy_text The words to show while the file is being made.
#' @noRd
download_button <- function(id, label, busy_text) {
  button <- downloadButton(id, label, class = "btn-sm")
  tagList(
    htmltools::tagAppendAttributes(button, `data-busy-text` = busy_text),
    tags$div(
      id = paste0(id, "_busy"), class = "roiprot-download-busy", role = "status",
      tags$span(class = "spinner-border spinner-border-sm", `aria-hidden` = "true"),
      tags$span(class = "roiprot-download-busy-text")
    )
  )
}

#' Tell the browser that a download's file is made
#'
#' Called at the end of a download handler, also when making the file
#' failed, so the button of `download_button()` works again and its line
#' goes away.
#'
#' @param session The (module) session.
#' @param id The button's ID, without the module's prefix.
#' @noRd
download_done <- function(session, id) {
  session$sendCustomMessage("roiprot_download_done", session$ns(id))
}
