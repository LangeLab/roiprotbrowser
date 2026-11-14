#' Sort text the same way on every computer
#'
#' Sorts by the letters' bytes ("radix"), so the order does not depend on
#' the computer's language. The text is turned into UTF-8 first: radix
#' sorting stops with "Character encoding must be UTF-8, Latin-1 or bytes"
#' when the first text has letters such as "\u00b5" in the computer's own
#' encoding, which happens on Windows computers where R does not run in
#' UTF-8 (e.g. Windows Server 2019).
#'
#' @param x Character vector.
#' @return `x`, sorted (the values as given, not converted).
#' @noRd
sort_text <- function(x) {
  x[order(enc2utf8(as.character(x)), method = "radix")]
}

#' Format a whole number with thousands separators
#'
#' @param x A number.
#' @noRd
format_count <- function(x) {
  format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
}

#' List a few examples for a message
#'
#' When some are left out, "and N more" is added so the list matches the
#' count in the message (e.g. "a, b, c and 2 more").
#'
#' @param x Character vector.
#' @param n How many to show at most.
#' @param more Add "and N more" when some are left out. Use `FALSE` when the
#'   message already says "e.g.".
#' @noRd
format_examples <- function(x, n = 3, more = TRUE) {
  shown <- paste(x[seq_len(min(n, length(x)))], collapse = ", ")
  if (more && length(x) > n) {
    shown <- sprintf("%s and %s more", shown, format_count(length(x) - n))
  }
  shown
}

#' "1 detection", "2 detections"
#'
#' @param n A count.
#' @param word The word for one.
#' @noRd
count_text <- function(n, word) {
  paste(format_count(n), if (n == 1) word else paste0(word, "s"))
}

#' A single text value, or NA
#'
#' Anything that is not one value (e.g. missing, a list) is `NA`; so is
#' empty text.
#'
#' @param x A value read from a file.
#' @noRd
as_text <- function(x) {
  if (length(x) != 1 || is.list(x)) return(NA_character_)
  x <- as.character(x)
  if (is.na(x) || x == "") NA_character_ else x
}

#' Replace NA with a default value
#' @noRd
`%|NA|%` <- function(x, y) {
  ifelse(is.na(x), y, x)
}

#' First value that is not NA, position by position
#'
#' @param ... Vectors of the same length (or length 1).
#' @noRd
first_present <- function(...) {
  values <- list(...)
  out <- values[[1]]
  for (v in values[-1]) {
    missing <- is.na(out)
    out[missing] <- rep_len(v, length(out))[missing]
  }
  out
}

#' Make text safe to show in HTML (e.g. a tooltip)
#'
#' @param x Character vector.
#' @noRd
escape_html <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}
