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
    regular <- file("Regular")
    bold <- file("Bold")
    # there is no italic text in the figure; italic falls back to upright
    systemfonts::register_font(name, plain = regular, bold = bold, italic = regular, bolditalic = bold)
  }
}

.onLoad <- function(libname, pkgname) {
  register_fonts()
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
