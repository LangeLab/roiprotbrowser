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
#' @param id,label,accept As in [shiny::fileInput()].
#' @param max_mb The size limit, in MB.
#' @noRd
upload_input <- function(id, label, accept, max_mb) {
  input <- fileInput(id, label, accept = accept, buttonLabel = "Choose file", placeholder = "No file yet")
  htmltools::tagQuery(input)$find("input")$filter(function(x, i) identical(x$attribs$type, "file"))$
    addAttrs(`data-max-mb` = max_mb)$allTags()
}
