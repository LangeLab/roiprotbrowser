#' Upload limits
#'
#' All upload limits, in one place. Sizes are in MB (1 MB = 1024 x 1024
#' bytes); the image also has a pixel limit, because pixels decide memory use.
#'
#' @return A named list.
#' @noRd
upload_limits <- function() {
  list(
    image_pixels = 100e6,
    image_mb = 300,
    geojson_mb = 50,
    qpproj_mb = 10,
    table_mb = 200
  )
}

#' Stop if a file is over its size limit
#'
#' @param path File to check.
#' @param limit_mb The limit, in MB.
#' @param what What the file is, for the message (e.g. "This image").
#' @param advice What to do instead, one sentence.
#' @noRd
check_file_size <- function(path, limit_mb, what, advice) {
  if (!file.exists(path)) {
    stop_problem(paste0(what, " could not be found. Please upload it again."))
  }
  size_mb <- file.size(path) / 1024^2
  if (size_mb > limit_mb) {
    stop_problem(sprintf(
      "%s is %s MB; the limit is %s MB. %s",
      what, format_count(ceiling(size_mb)), format_count(limit_mb), advice
    ))
  }
  invisible(size_mb)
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
#' @param x Character vector.
#' @param n How many to show at most.
#' @noRd
format_examples <- function(x, n = 3) {
  paste(x[seq_len(min(n, length(x)))], collapse = ", ")
}
