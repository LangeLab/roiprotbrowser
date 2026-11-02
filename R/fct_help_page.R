#' The "Prepare your files" page
#'
#' How to export the files from QuPath, and what the app checks. The text
#' is a Markdown file, `inst/app/help/prepare_files.md`, so it can be
#' edited by hand. Words in double curly brackets there (e.g.
#' `{{image_mb}}`) are filled in with the upload limits, so the page gives
#' the limits the app checks. The note at the top of the file (where the
#' screenshots go) is left out of the page.
#'
#' @param limits From `upload_limits()`.
#' @return The page as HTML.
#' @noRd
help_page <- function(limits = upload_limits()) {
  path <- app_sys("app", "help", "prepare_files.md")
  text <- paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  text <- sub("^\\s*<!--(?s).*?-->", "", text, perl = TRUE)
  values <- help_page_values(limits)
  for (name in names(values)) text <- gsub(sprintf("{{%s}}", name), values[[name]], text, fixed = TRUE)
  html <- markdown::mark(text = text)
  Encoding(html) <- "UTF-8"
  HTML(html)
}

#' The limits as the help page gives them, e.g. `image_mb = "300"`
#' @noRd
help_page_values <- function(limits) {
  sizes <- limits[c("image_mb", "geojson_mb", "qpproj_mb", "table_mb", "saved_mb", "settings_mb")]
  c(list(image_pixels_million = format_count(limits$image_pixels / 1e6)), lapply(sizes, format_count))
}
