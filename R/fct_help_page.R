#' The "Prepare your files" page
#'
#' How to export the files from QuPath, and what the app checks. The text
#' is a Markdown file, `inst/app/help/prepare_files.md`, so it can be
#' edited by hand. Words in double curly brackets there (e.g.
#' `{{image_mb}}`) are filled in with the upload limits, so the page gives
#' the limits the app checks. The note at the top of the file (where the
#' screenshots go) is left out of the page. Each section is a row, the text
#' on the left and boxes on the right (the `.roiprot-row` and
#' `.roiprot-box` classes in `custom.css`).
#'
#' @param limits From `upload_limits()`.
#' @return The page as HTML.
#' @noRd
help_page <- function(limits = upload_limits()) {
  # The screenshots are linked (served from www/help), not embedded: the
  # Markdown renderer would look for them from the working directory.
  html <- markdown::mark(text = help_file_text("prepare_files.md", limits), options = "-embed_resources")
  Encoding(html) <- "UTF-8"
  HTML(html)
}

#' The "How to use" page
#'
#' The steps (the sidebar's, and the optional Filter features table), a few things worth knowing (zoom and
#' crop, clicking an ROI, screen vs. file) and the three ways to save. The
#' page is an HTML file, `inst/app/help/use_the_app.html`, with a small
#' drawing of the app and cards (styled by the `.roiprot-guide` classes in
#' `custom.css`); it can be edited by hand like the Markdown one, with the
#' same curly-bracket words.
#'
#' @inheritParams help_page
#' @return The page as HTML.
#' @noRd
guide_page <- function(limits = upload_limits()) {
  HTML(help_file_text("use_the_app.html", limits))
}

#' The "Home" page
#'
#' The first tab, shown when the app opens: what the app does, "Start with
#' your own files" (to the image's upload field), links to the two help
#' tabs and the three steps of the workflow. The page is an HTML file,
#' `inst/app/help/home.html` (styled by the `.roiprot-home` classes in
#' `custom.css`), that can be edited by hand like the other two.
#'
#' With demo data, "Try it with demo data" goes next to "Start with your
#' own files", with the demo's note (after "Demo data.", as next to the
#' figure) and "See a finished figure" (when the
#' demo has saved work) under them (see `mod_demo_server()`). Without demo
#' data, neither is there.
#'
#' @inheritParams help_page
#' @param demo From `app_demo_data()`: the demo data, or `NULL`.
#' @return The page as HTML.
#' @noRd
home_page <- function(limits = upload_limits(), demo = NULL) {
  HTML(help_file_text("home.html", limits, home_demo_values(demo)))
}

#' The parts of "Home" for the demo data: `demo_button` and `demo_more`
#' (the note and "See a finished figure"), empty without demo data
#' @noRd
home_demo_values <- function(demo) {
  if (is.null(demo)) return(list(demo_button = "", demo_more = ""))
  button <- sprintf(
    "<a href=\"#\" class=\"btn roiprot-button roiprot-button-outline\" data-roiprot-demo=\"files\">%s</a>",
    text_demo_button()
  )
  more <- c(
    # "Demo data." first, as next to the figure, so the note is not read as
    # being about the user's own files
    if (!is.null(demo$note)) htmltools::htmlEscape(text_demo_note(demo$note)),
    if (!is.null(demo$saved)) sprintf("<a href=\"#\" data-roiprot-demo=\"saved\">%s</a>", text_demo_saved_link())
  )
  list(
    demo_button = button,
    demo_more = if (length(more) == 0) "" else sprintf("<p class=\"roiprot-home-demo\">%s</p>", paste(more, collapse = " "))
  )
}

#' A help file's text, without the note at its top, with the limits (and
#' any `extra` words) filled in
#' @noRd
help_file_text <- function(file, limits, extra = list()) {
  path <- app_sys("app", "help", file)
  text <- paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  text <- sub("^\\s*<!--(?s).*?-->", "", text, perl = TRUE)
  values <- c(help_page_values(limits), extra)
  for (name in names(values)) text <- gsub(sprintf("{{%s}}", name), values[[name]], text, fixed = TRUE)
  Encoding(text) <- "UTF-8"
  text
}

#' The limits as the help page gives them, e.g. `image_mb = "300"`
#' @noRd
help_page_values <- function(limits) {
  sizes <- limits[c("image_mb", "geojson_mb", "qpproj_mb", "table_mb", "metadata_mb", "spatialdata_mb", "saved_mb", "settings_mb")]
  c(list(image_pixels_million = format_count(limits$image_pixels / 1e6)), lapply(sizes, format_count))
}
