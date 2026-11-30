#' Fonts shipped with the package
#'
#' The figure uses only these fonts, so its text looks the same on screen
#' and in every exported file, on any computer. They are open-licensed
#' (SIL Open Font License; see `inst/fonts/`) and have the same letter
#' widths as Arial and Times New Roman.
#'
#' @return Named: the font file name for each font.
#' @noRd
shipped_fonts <- function() {
  c("Liberation Sans" = "LiberationSans", "Liberation Serif" = "LiberationSerif")
}

#' Register the shipped fonts
#'
#' Makes the fonts known to systemfonts, which ragg, svglite and ggiraph
#' use, under their own names (e.g. "Liberation Sans"). Called when the
#' package loads.
#' @noRd
register_fonts <- function() {
  for (name in names(shipped_fonts())) {
    file <- function(face) {
      system.file("fonts", paste0(shipped_fonts()[[name]], "-", face, ".ttf"), package = "roiprotbrowser")
    }
    # italic for the legend titles of genes and transcripts; there is
    # no bold italic text in the figure, so it falls back to bold
    systemfonts::register_font(
      name, plain = file("Regular"), bold = file("Bold"), italic = file("Italic"), bolditalic = file("Bold")
    )
  }
}

#' Let cairo find the shipped fonts
#'
#' The PDF export uses cairo (`grDevices::cairo_pdf()`), which finds fonts
#' through fontconfig, not through systemfonts, so it does not know the
#' registered fonts and uses look-alikes (e.g. Arial). This writes a small
#' fontconfig file that adds the shipped fonts' folder to the usual
#' fontconfig file (one already set in `FONTCONFIG_FILE`, R's own, or the
#' system's) and points `FONTCONFIG_FILE` to it.
#' fontconfig reads it the first time cairo draws text in the R session,
#' so this is done when the package loads. If cairo drew text before (a
#' plot made before the package was loaded), PDFs keep the look-alikes
#' until R is restarted; [export_figure()] checks the fonts in each PDF
#' and says so.
#'
#' R for Windows has a cairo without FreeType, which never reads this file
#' (see `cairo_reads_font_files()`).
#'
#' @param folder Where to write the file.
#' @return The fontconfig file, invisibly.
#' @noRd
cairo_font_config <- function(folder = tempdir()) {
  config <- file.path(folder, "roiprotbrowser-fonts.conf")
  base <- c(
    Sys.getenv("FONTCONFIG_FILE"),
    file.path(R.home(), "fontconfig", "fonts", "fonts.conf"),
    "/etc/fonts/fonts.conf"
  )
  base <- base[nzchar(base) & file.exists(base) & base != config]
  writeLines(c(
    "<?xml version=\"1.0\"?>",
    "<!DOCTYPE fontconfig SYSTEM \"fonts.dtd\">",
    "<fontconfig>",
    sprintf("  <dir>%s</dir>", escape_html(system.file("fonts", package = "roiprotbrowser"))),
    if (length(base) > 0) sprintf("  <include ignore_missing=\"yes\">%s</include>", escape_html(base[1])),
    "</fontconfig>"
  ), config)
  Sys.setenv(FONTCONFIG_FILE = config)
  invisible(config)
}

#' Whether cairo can use the shipped font files
#'
#' R's cairo finds fonts through fontconfig (and so the shipped fonts,
#' see `cairo_font_config()`) only when R was built with cairo and
#' FreeType. R for Windows is not: its cairo takes fonts by name from
#' Windows' own list, which does not have the shipped fonts (#13).
#'
#' @return `TRUE` or `FALSE`.
#' @noRd
cairo_reads_font_files <- function() {
  nzchar(grDevices::grSoftVersion()[["cairoFT"]])
}

#' Fonts with the same letter widths as the shipped ones
#'
#' Their names as Windows knows them. Liberation Sans and Liberation Serif
#' were made with the same letter widths as these, so text drawn with them
#' takes the same space.
#'
#' @return Named by the shipped font they stand in for.
#' @noRd
font_look_alikes <- function() {
  c("Liberation Sans" = "Arial", "Liberation Serif" = "Times New Roman")
}

#' The figure with look-alike fonts, for a cairo that cannot read font files
#'
#' A cairo without FreeType does not find the shipped fonts by name, and
#' uses Arial for both, so serif text would get other letter widths and the
#' layout would change. Asking for the look-alikes by name (see
#' `font_look_alikes()`) keeps the layout: the text in the theme, the
#' labels and the scale bar.
#'
#' @param plot A ggplot from [make_figure()]. It is not changed.
#' @return A copy of the plot.
#' @noRd
use_font_look_alikes <- function(plot) {
  fonts <- font_look_alikes()
  swap <- function(family) fonts[[family]]
  is_shipped <- function(family) isTRUE(family %in% names(fonts))
  elements <- Filter(function(e) inherits(e, "element_text") && is_shipped(e$family), as.list(plot$theme))
  if (length(elements) > 0) {
    plot <- plot + do.call(ggplot2::theme, lapply(elements, function(e) ggplot2::element_text(family = swap(e$family))))
  }
  plot$layers <- lapply(plot$layers, function(layer) {
    params <- layer$aes_params
    if (!is_shipped(params$family)) return(layer)
    params$family <- swap(params$family)
    # a new layer on top of the old one, so the plot passed in keeps its fonts
    ggplot2::ggproto(NULL, layer, aes_params = params)
  })
  plot
}

#' The fonts a PDF file uses
#'
#' Reads the font names written in the file (PDF writes them as plain
#' text, e.g. "/BaseFont /ABCDEF+LiberationSans"), without the prefix
#' that marks a font cut down to the letters used.
#'
#' @param file A PDF file.
#' @return The font names, each once.
#' @noRd
pdf_font_names <- function(file) {
  bytes <- readBin(file, "raw", file.size(file))
  text <- rawToChar(bytes[bytes != as.raw(0)])
  Encoding(text) <- "bytes"
  text <- iconv(text, "latin1", "ASCII", sub = "?")
  found <- regmatches(text, gregexpr("/BaseFont\\s*/[A-Za-z0-9+_.-]+", text))[[1]]
  unique(sub("^[A-Z]{6}\\+", "", sub("^/BaseFont\\s*/", "", found)))
}

.onLoad <- function(libname, pkgname) {
  register_fonts()
  # before anything draws with cairo in this R session
  try(cairo_font_config(), silent = TRUE)
}

#' The shipped fonts for the browser
#'
#' The figure on screen is an SVG that asks for "Liberation Sans" or
#' "Liberation Serif" by name, which most computers do not have. This
#' dependency serves the font files with an `@font-face` for each
#' (`inst/fonts/fonts.css`), so the browser uses the same fonts as the
#' export.
#'
#' @return An `htmlDependency`.
#' @noRd
font_dependency <- function() {
  htmltools::htmlDependency(
    name = "roiprotbrowser-fonts",
    version = getNamespaceVersion("roiprotbrowser")[[1]],
    src = system.file("fonts", package = "roiprotbrowser"),
    stylesheet = "fonts.css"
  )
}

#' The fonts for ggiraph's drawing
#'
#' ggiraph uses a gdtools font set: the font names for the drawing and the
#' font files for the browser. By default it brings its own copies of the
#' Liberation fonts, from a per-user folder. This set names the shipped
#' fonts and serves the package's own files instead (`font_dependency()`),
#' so the browser uses exactly the files the export uses.
#'
#' @return A gdtools `font_set`.
#' @noRd
screen_font_set <- function() {
  fonts <- gdtools::font_set(sans = "Liberation Sans", serif = "Liberation Serif")
  fonts$dependencies <- list(font_dependency())
  fonts
}
