# Helpers for the figure tests. Everything is made from the made-up files.

# The made-up dataset: 6 ROIs on a 200 x 200 px image, 20x smaller than
# full size, 4.5 um per image pixel.
fixture_dataset <- function() {
  p <- fixture_parts()
  build_dataset(p$image, p$rois, p$project, p$table)
}

# Settings for one feature; other groups as in figure_settings().
settings_for <- function(feature = "Vim", view = list(), ...) {
  figure_settings(view = c(list(feature = feature), view), ...)
}

# Run the app's startup check again in this test: the cached result is
# cleared now and put back when the test ends.
local_screen_cache <- function(env = parent.frame()) {
  old <- as.list(screen_cache)
  rm(list = ls(screen_cache), envir = screen_cache)
  withr::defer({
    rm(list = ls(screen_cache), envir = screen_cache)
    list2env(old, screen_cache)
  }, envir = env)
}

# One nativeRaster pixel from red, green, blue and alpha (0 to 255).
# Black with alpha 128 has the same bits as R's NA.
pixel <- function(red, green, blue, alpha = 255) {
  value <- alpha * 2^24 + blue * 2^16 + green * 2^8 + red
  if (value == 2^31) return(NA_integer_)
  as.integer(if (value >= 2^31) value - 2^32 else value)
}

# A small nativeRaster from a matrix of pixels (rows from the top).
native_image <- function(pixels) {
  structure(as.integer(t(pixels)), dim = dim(pixels), class = "nativeRaster", channels = 4L)
}

# The pixels of a nativeRaster as a matrix (rows from the top).
image_matrix <- function(image) {
  matrix(as.integer(image), nrow = dim(image)[1], byrow = TRUE)
}

# The figure as the screen gets it from ggiraph (SVG inside HTML), with a
# fixed ID so two drawings can be compared.
girafe_html <- function(plot, width_mm = 120, height_mm = 100) {
  ggiraph::girafe(ggobj = plot, width_svg = width_mm / 25.4, height_svg = height_mm / 25.4, canvas_id = "figure")$x$html
}

# The drawing without the pictures in it (the image and the legend's color
# bar), so a drawing with the stand-in can be compared with the real one.
html_layout <- function(html) {
  html <- gsub("xlink:href=(['\"])data:image/png;base64,[A-Za-z0-9+/=]+\\1", "IMAGE", html)
  gsub("image-rendering=(['\"])[a-z-]+\\1 ", "", html)
}

# The layer data of the ROIs (the layer after the image).
roi_data <- function(plot) {
  ggplot2::layer_data(plot, 2)
}

# The layer data of the labels, or NULL when there are none.
label_data <- function(plot) {
  i <- which(vapply(plot$layers, function(l) inherits(l$geom, "GeomTextRepel"), logical(1)))
  if (length(i) == 0) return(NULL)
  ggplot2::layer_data(plot, i)
}

# Draw the figure with ggiraph's SVG device, as the screen does. (R's basic
# pdf device, which ggplotGrob() uses in tests, does not know the shipped
# fonts.)
draw_figure <- function(plot, width_mm = 120, height_mm = 100) {
  file <- withr::local_tempfile(fileext = ".svg")
  ggiraph::dsvg(file, width = width_mm / 25.4, height = height_mm / 25.4)
  device <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(device), add = TRUE)
  print(plot)
  invisible(TRUE)
}

# The made-up dataset with a phosphosite normalized to its protein (#39):
# values below and above 0, none for roi_4.
marker_dataset <- function() {
  d <- fixture_dataset()
  d$features$Vim_S72_norm <- c(-1.2, 0.4, 2.0, NA, -0.3, 0.9)
  d$column_types[["Vim_S72_norm"]] <- "number"
  d
}

# The layer data of the colored markers, or NULL when there are none.
marker_data <- function(plot) {
  marker_layer_data(plot, colored = TRUE)
}

# The layer data of the markers' outlines, or NULL when there are none.
marker_outline_data <- function(plot) {
  marker_layer_data(plot, colored = FALSE)
}

marker_layer_data <- function(plot, colored) {
  i <- which(vapply(plot$layers, function(l) {
    inherits(l$geom, "GeomInteractivePoint") && ("colour" %in% names(l$mapping)) == colored
  }, logical(1)))
  if (length(i) == 0) return(NULL)
  ggplot2::layer_data(plot, i)
}

# The colour scale (the marker's) after the figure is built.
built_colour_scale <- function(plot) {
  ggplot2::ggplot_build(plot)$plot$scales$get_scales("colour")
}

# The fill scale after the figure is built (limits and breaks known).
built_fill_scale <- function(plot) {
  ggplot2::ggplot_build(plot)$plot$scales$get_scales("fill")
}

# A number attribute of an SVG tag, e.g. svg_number("<text x='5.2'>", "x")
# (units such as "px" are dropped); numeric(0) when it has none.
svg_number <- function(tag, name) {
  value <- regmatches(tag, regexpr(sprintf("(?<= %s=')[^']+", name), tag, perl = TRUE))
  as.numeric(sub("(px|pt)$", "", value))
}

# The font size of an SVG text tag, in the drawing's units (a point of the
# figure): ggiraph writes it as an attribute in pt (font-size='6.00pt',
# 4/3 of the drawing's units, as the browser draws it), svglite in the
# style in the drawing's units (font-size: 8.00px;)
svg_font_size <- function(tag) {
  value <- regmatches(tag, regexpr("(?<=font-size[=:] ?'?)[0-9.]+(pt|px)?", tag, perl = TRUE))
  number <- as.numeric(sub("(pt|px)$", "", value))
  if (endsWith(value, "pt")) number * 4 / 3 else number
}

# The fonts a PDF made on this computer uses for the shipped `fonts` (e.g.
# "Liberation Sans"), as the PDF names them: the shipped ones, or their
# look-alikes where cairo cannot read font files (R for Windows, #13).
pdf_fonts_here <- function(fonts) {
  if (cairo_reads_font_files()) return(unname(shipped_fonts()[fonts]))
  unname(c("Liberation Sans" = "ArialMT", "Liberation Serif" = "TimesNewRomanPSMT")[fonts])
}
