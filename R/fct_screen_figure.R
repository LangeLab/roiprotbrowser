#' The figure on screen
#'
#' Draws the figure from [make_figure()] as an interactive ggiraph widget
#' (hover, zoom and pan in the browser). With a `url`, the image is not put
#' inside the drawing: the figure is drawn with a 1-pixel stand-in where
#' the image goes, and the stand-in is swapped for a link to the screen
#' copy of the image. The browser keeps the image, so a feature change
#' sends only the ROIs and the legend.
#'
#' On screen, the browser applies the image opacity, in the same step that
#' inserts the link; so the stand-in is drawn without opacity (its one
#' pixel is what the swap looks for).
#'
#' @param dataset A dataset from [build_dataset()].
#' @param settings Settings from [figure_settings()].
#' @param image The screen copy of the image part (see `figure_image()`).
#' @param url The link to the screen copy as a PNG, or `NULL` to put the
#'   image inside the drawing.
#'
#' @return A girafe widget, with the attribute `image_by_link` (`TRUE` if
#'   the image is linked, `FALSE` if it is inside).
#' @noRd
screen_figure <- function(dataset, settings, image, url = NULL) {
  settings <- check_figure_settings(settings)
  if (!is.null(url)) {
    opacity <- settings$style$image_opacity
    settings$style$image_opacity <- 1
    widget <- screen_girafe(make_figure(dataset, settings, stand_in_image(image)), settings$style)
    html <- insert_image_link(widget$x$html, url, opacity)
    if (!is.null(html)) {
      widget$x$html <- html
      return(structure(widget, image_by_link = TRUE))
    }
    # not expected after the startup check; the image goes inside instead
    message(text_link_not_found())
    settings$style$image_opacity <- opacity
  }
  structure(screen_girafe(make_figure(dataset, settings, image), settings$style), image_by_link = FALSE)
}

#' The ggiraph widget, at the figure's print size
#'
#' The drawing is made at the print size and scaled to the screen, so the
#' screen shows the same layout as the export. The shipped fonts come with
#' it, so the browser uses them too (see `screen_font_set()`).
#'
#' @param plot A ggplot from [make_figure()].
#' @param style The `style` settings.
#' @param canvas_id A fixed ID for the drawing (for comparing two
#'   drawings), or `NULL` for a new one each time.
#' @noRd
screen_girafe <- function(plot, style, canvas_id = NULL) {
  args <- list(
    ggobj = plot,
    width_svg = style$width_mm / 25.4,
    height_svg = style$height_mm / 25.4,
    font_set = screen_font_set(),
    options = list(
      ggiraph::opts_sizing(rescale = TRUE),
      ggiraph::opts_zoom(min = 1, max = 20),
      # a thin outline that stays 1.5 screen pixels at any zoom; labels
      # turn yellow instead of getting an outline around the letters
      ggiraph::opts_hover(css = ggiraph::girafe_css(
        css = "stroke:#ffd400;stroke-width:1.5px;vector-effect:non-scaling-stroke;",
        text = "fill:#ffd400;stroke:none;"
      )),
      ggiraph::opts_tooltip(
        css = "background:white;color:black;padding:4px 6px;border-radius:3px;font-size:12px;",
        use_fill = FALSE
      ),
      # a click sends the ROI's ID (`input$figure_selected`) for its
      # details (#27); the app clears the selection at once, so it gets
      # the hover look only
      ggiraph::opts_selection(
        type = "single", only_shiny = TRUE,
        css = ggiraph::girafe_css(
          css = "stroke:#ffd400;stroke-width:1.5px;vector-effect:non-scaling-stroke;",
          text = "fill:#ffd400;stroke:none;"
        )
      ),
      # the toolbar's "save as PNG" would save the screen copy, not the
      # export (ggiraph 0.9.6 hides a button only through `hidden`)
      ggiraph::opts_toolbar(saveaspng = FALSE, hidden = "saveaspng")
    )
  )
  if (!is.null(canvas_id)) args$canvas_id <- canvas_id
  do.call(ggiraph::girafe, args)
}

# ---- image by link ------------------------------------------------------------

#' The image part with a 1-pixel stand-in
#'
#' The image is placed by coordinates (see `image_layer()`), so the
#' stand-in lands exactly where the image would. `interpolate = TRUE`
#' keeps it one pixel in ggiraph's drawing; the link gets the same
#' "pixelated" look as the real image when it is swapped in.
#'
#' @param image The image part (see `figure_image()`).
#' @noRd
stand_in_image <- function(image) {
  image$image <- stand_in_pixel()
  image$interpolate <- TRUE
  image
}

#' One opaque black pixel
#' @noRd
stand_in_pixel <- function() {
  structure(-16777216L, dim = c(1L, 1L), class = "nativeRaster", channels = 4L)
}

#' How the stand-in looks in ggiraph's drawing
#'
#' Its data link (`data:image/png;base64,...`), worked out once by drawing
#' only the stand-in with ggiraph's own device, so the swap finds it
#' whatever way the installed ggiraph writes small images.
#' @noRd
stand_in_href <- function() {
  if (is.null(screen_cache$stand_in_href)) {
    file <- tempfile(fileext = ".svg")
    on.exit(unlink(file), add = TRUE)
    ggiraph::dsvg(file, width = 1, height = 1)
    device <- grDevices::dev.cur()
    grid::grid.draw(grid::rasterGrob(stand_in_pixel(), interpolate = TRUE))
    grDevices::dev.off(device)
    svg <- paste(readLines(file, warn = FALSE), collapse = "\n")
    screen_cache$stand_in_href <- regmatches(svg, regexpr("data:image/png;base64,[A-Za-z0-9+/=]+", svg))
  }
  screen_cache$stand_in_href
}

#' Swap the stand-in for the link
#'
#' Some ggiraph versions write `'...'` and some `"..."` around the image,
#' so both are tried. The link gets "pixelated", as ggiraph writes for the
#' real image (pixels drawn as sharp squares), and the opacity if it is
#' below 1.
#'
#' @param html The drawing (`widget$x$html`).
#' @param url The link to the image.
#' @param opacity The image opacity, 0 to 1.
#' @return The drawing with the link, or `NULL` if the stand-in is not in it.
#' @noRd
insert_image_link <- function(html, url, opacity = 1) {
  url <- gsub("&", "&amp;", url, fixed = TRUE) # "&" must be written as &amp; in SVG
  for (q in c("'", "\"")) {
    old <- paste0("xlink:href=", q, stand_in_href(), q)
    if (grepl(old, html, fixed = TRUE)) {
      new <- paste0(
        if (opacity < 1) paste0("opacity=", q, format(opacity, digits = 3), q, " "),
        "image-rendering=", q, "pixelated", q, " xlink:href=", q, url, q
      )
      return(sub(old, new, html, fixed = TRUE))
    }
  }
  NULL
}

# ---- the startup check -----------------------------------------------------------

#' Results worked out once per R session: the stand-in's look and the
#' startup check
#' @noRd
screen_cache <- new.env(parent = emptyenv())

#' Can the image be sent by link?
#'
#' Runs `check_image_link()` once per R session and says the result in the
#' log. If the check fails (e.g. a ggiraph update changed how images are
#' written), the app still works by putting the image inside the figure.
#'
#' @return `TRUE` or `FALSE`.
#' @noRd
image_by_link <- function() {
  if (is.null(screen_cache$by_link)) {
    version <- getNamespaceVersion("ggiraph")[[1]]
    ok <- tryCatch(check_image_link(), error = function(e) FALSE)
    screen_cache$by_link <- ok
    message(if (ok) text_link_check_passed(version) else text_link_check_failed(version))
  }
  screen_cache$by_link
}

#' Is the "by link" drawing the same as the "image inside" drawing?
#'
#' Draws a small made-up figure (two ROIs, labels, legend, scale bar) both
#' ways with the same canvas ID. In the drawing with the image inside, the
#' image (the first picture in the drawing; the legend's color bar comes
#' later) is replaced by the same link. The two must then be identical,
#' letter for letter.
#'
#' @return `TRUE` or `FALSE`.
#' @noRd
check_image_link <- function() {
  dataset <- check_dataset()
  settings <- figure_settings(view = list(feature = "value"), labels = list(show = "id and value"))
  image <- figure_image(dataset, settings)
  draw <- function(image) screen_girafe(make_figure(dataset, settings, image), settings$style, "check")$x$html
  linked <- insert_image_link(draw(stand_in_image(image)), "IMAGE")
  if (is.null(linked)) return(FALSE)
  inside <- sub(
    "xlink:href=(['\"])data:image/png;base64,[A-Za-z0-9+/=]+\\1", "xlink:href=\\1IMAGE\\1",
    draw(image)
  )
  identical(linked, inside)
}

# ---- zoom only the image (#37) --------------------------------------------------

#' Can the zoom move only the image?
#'
#' ggiraph zooms the whole drawing (the group `<id>_rootg`), legend
#' included. The browser sends the zoom to the image's part of the drawing
#' instead (see `inst/app/www/figure_controls.js`). Runs
#' `check_zoom_image()` once per R session and says the result in the
#' log. If the check fails (e.g. a ggiraph update draws the figure another
#' way), the whole figure zooms, as before.
#'
#' @return `TRUE` or `FALSE`.
#' @noRd
zoom_image_only <- function() {
  if (is.null(screen_cache$zoom_image)) {
    version <- getNamespaceVersion("ggiraph")[[1]]
    ok <- tryCatch(check_zoom_image(), error = function(e) FALSE)
    screen_cache$zoom_image <- ok
    message(if (ok) text_zoom_check_passed(version) else text_zoom_check_failed(version))
  }
  screen_cache$zoom_image
}

#' Does the drawing have the image's part where the browser looks for it?
#'
#' In the startup check's small figure (see `check_image_link()`): the
#' first picture (the image; the legend's color bar comes later) is in a
#' group directly in `<id>_rootg`, with a clip (the image's area); every
#' ROI and label (the parts with a `data-id`) is in that group, and the
#' legend's color bar is not.
#'
#' @param html The drawing (`widget$x$html`); by default the startup
#'   check's small figure.
#' @return `TRUE` or `FALSE`.
#' @noRd
check_zoom_image <- function(html = check_drawing()) {
  tags <- svg_tags(html)
  opening <- !tags$closing
  root <- which(opening & grepl("^<g\\b[^>]*\\bid=['\"][^'\"]*_rootg['\"]", tags$tag))
  images <- which(opening & tags$name == "image")
  ids <- which(opening & grepl("\\sdata-id=", tags$tag))
  if (length(root) != 1 || length(images) < 2 || length(ids) == 0) return(FALSE)
  panel <- tags$parent[images[1]]
  in_panel <- function(i) {
    i <- tags$parent[i]
    while (!is.na(i)) {
      if (i == panel) return(TRUE)
      i <- tags$parent[i]
    }
    FALSE
  }
  !is.na(panel) && tags$name[panel] == "g" && identical(tags$parent[panel], root) &&
    grepl("\\sclip-path=", tags$tag[panel]) &&
    all(vapply(ids, in_panel, logical(1))) && !in_panel(images[2])
}

#' The startup check's small figure, as ggiraph draws it (image inside)
#' @noRd
check_drawing <- function() {
  dataset <- check_dataset()
  settings <- figure_settings(view = list(feature = "value"), labels = list(show = "id and value"))
  image <- figure_image(dataset, settings)
  screen_girafe(make_figure(dataset, settings, image), settings$style, "check")$x$html
}

#' The tags of an SVG drawing, each with the tag around it
#'
#' Enough to follow ggiraph's drawing, which has no `>` inside its
#' attributes (it writes `&gt;`).
#'
#' @param html The drawing.
#' @return A list: `tag` (each tag's text), `name`, `closing` (`TRUE` for
#'   `</...>`) and `parent` (the index of the tag around it, `NA` for none).
#' @noRd
svg_tags <- function(html) {
  tag <- regmatches(html, gregexpr("<[^>]+>", html))[[1]]
  tag <- tag[!grepl("^<[?!]", tag)]
  closing <- startsWith(tag, "</")
  parent <- rep(NA_integer_, length(tag))
  open <- integer()
  for (i in seq_along(tag)) {
    if (closing[i]) {
      open <- open[-length(open)]
      next
    }
    if (length(open) > 0) parent[i] <- open[length(open)]
    if (!endsWith(tag[i], "/>")) open <- c(open, i)
  }
  list(tag = tag, name = sub("^</?([A-Za-z:_-]+).*$", "\\1", tag), closing = closing, parent = parent)
}

#' A small made-up dataset for the startup check
#'
#' Written as files and read with the readers, like an upload: a 40 x 30
#' pixel image and two square ROIs with a number feature, 1 um per pixel.
#' @noRd
check_dataset <- function() {
  folder <- tempfile("roiprot-check-")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  files <- file.path(folder, c("image.png", "rois.geojson", "features.csv"))

  width <- 40
  height <- 30
  pixels <- array(0, dim = c(height, width, 3))
  pixels[, , 1] <- rep(seq(0, 1, length.out = width), each = height)
  pixels[, , 3] <- seq(1, 0, length.out = height)
  png::writePNG(pixels, files[1])

  square <- function(name, x, y, size) {
    corners <- list(c(x, y), c(x + size, y), c(x + size, y + size), c(x, y + size), c(x, y))
    list(
      type = "Feature",
      geometry = list(type = "Polygon", coordinates = list(corners)),
      properties = list(objectType = "annotation", name = name)
    )
  }
  rois <- list(type = "FeatureCollection", features = list(square("A", 4, 4, 10), square("B", 22, 12, 12)))
  writeLines(jsonlite::toJSON(rois, auto_unbox = TRUE), files[2])
  writeLines(c("ROI,value", "A,1.5", "B,3"), files[3])

  build_dataset(files[1], files[2], NULL, files[3], downscale = 1, pixel_size_um = 1)
}
