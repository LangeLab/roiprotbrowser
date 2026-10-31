#' Format a whole number with thousands separators
#'
#' @param x A number.
#' @noRd
format_count <- function(x) {
  format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
}

#' List a few examples for a message
#'
#' @param x Character vector.
#' @param n How many to show at most.
#' @noRd
format_examples <- function(x, n = 3) {
  paste(x[seq_len(min(n, length(x)))], collapse = ", ")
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
