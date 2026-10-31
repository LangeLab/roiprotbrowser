# Helpers for the figure tests. Everything is made from the made-up files.

# The made-up dataset: 6 ROIs on a 200 x 200 px image, 20x smaller than
# full size, 4.5 um per image pixel.
fixture_dataset <- function() {
  p <- fixture_parts()
  build_dataset(p$image, p$rois, p$project, p$table)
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

# The same image part with a 1-pixel stand-in, as the screen will use it.
stand_in <- function(image) {
  image$image <- native_image(matrix(pixel(0, 0, 0)))
  image$interpolate <- TRUE # keeps it 1 pixel in ggiraph's drawing
  image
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

# The fill scale after the figure is built (limits and breaks known).
built_fill_scale <- function(plot) {
  ggplot2::ggplot_build(plot)$plot$scales$get_scales("fill")
}
