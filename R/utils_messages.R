#' Messages from the file readers
#'
#' Every reader returns a table of messages next to its data. Each message
#' has a level and a plain-language text:
#' * "note": good to know, nothing to do;
#' * "warning": something may be wrong, the work can go on;
#' * "problem": the file cannot be used. Problems stop the reader (see
#'   `stop_problem()`), so they only appear in the table made by
#'   `read_safely()`.
#'
#' @param level,text Character vectors of the same length.
#'
#' @return A data frame with columns `level` and `text`.
#' @noRd
new_messages <- function(level = character(), text = character()) {
  stopifnot(all(level %in% message_levels))
  data.frame(level = level, text = text)
}

message_levels <- c("note", "warning", "problem")

#' Add one message to a messages table
#'
#' @param messages A table made by `new_messages()`.
#' @inheritParams new_messages
#' @noRd
add_message <- function(messages, level, text) {
  rbind(messages, new_messages(level, text))
}

#' Stop with a plain-language problem
#'
#' The error has class `roiprot_problem`, so the app can tell it apart from
#' a bug and show `text` as it is.
#'
#' @param text What happened and what to do, in plain words.
#' @noRd
stop_problem <- function(text) {
  stop(structure(
    class = c("roiprot_problem", "error", "condition"),
    list(message = text, call = NULL)
  ))
}

#' Run a reader and never stop
#'
#' A problem becomes a message with level "problem". Any other error (a bug,
#' or a file broken in an unexpected way) becomes a calm problem message too,
#' with the technical text at the end.
#'
#' @param expr A reader call, e.g. `read_image(path)`.
#'
#' @return The reader's result if it worked; otherwise a list with only
#'   `messages`, holding one problem.
#' @noRd
read_safely <- function(expr) {
  tryCatch(
    expr,
    roiprot_problem = function(e) {
      list(messages = new_messages("problem", conditionMessage(e)))
    },
    error = function(e) {
      list(messages = new_messages("problem", paste0(
        "This file could not be read. Please check that it is the right file ",
        "and export it again if needed. (Details: ", conditionMessage(e), ")"
      )))
    }
  )
}
