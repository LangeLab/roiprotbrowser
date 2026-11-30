#' Export the figure as a file
#'
#' Writes the figure from [make_figure()] as a PNG, TIFF, PDF or SVG file,
#' at its print size (`style$width_mm` and `style$height_mm`) and dpi
#' (`style$dpi`), so it matches the screen.
#'
#' The image is cut from the full uploaded image to the crop (the whole
#' image if there is none) and shrunk to the pixels it fills at this size
#' and dpi, averaging the pixels it shrinks; it is never enlarged, so a
#' small crop keeps all its pixels. The image opacity is applied to the
#' image's pixels, over the background color, as the browser does on
#' screen.
#'
#' Text uses the shipped fonts: PNG and TIFF are drawn with ragg, PDF with
#' cairo (text stays text, with the fonts inside the file), SVG with
#' svglite (text stays text; the font file is inside, so browsers show it,
#' and drawing programs use the same font if installed, or one with the
#' same letter widths). In PDF and SVG files, text and shapes stay sharp
#' at any zoom; the image is still made of pixels.
#'
#' @param dataset A dataset from [build_dataset()].
#' @param settings Settings from [figure_settings()].
#' @param file The file to write.
#' @param format "png", "tiff", "pdf" or "svg". By default the file's
#'   ending (.png, .tif or .tiff, .pdf, .svg) decides; otherwise
#'   `settings$style$export_format`.
#' @param image The image part for the export (see `export_image()`);
#'   `NULL` makes it now. Files with the same crop, size, legend and dpi
#'   can share one.
#' @param limits From `upload_limits()`; `export_pixels` limits the size
#'   of PNG and TIFF files.
#'
#' @return Invisibly, a list: `file`, and `messages` (see
#'   `new_messages()`), e.g. a note when the crop has fewer pixels than
#'   the size and dpi need.
#' @export
#' @examples
#' \dontrun{
#' dataset <- build_dataset("image.png", "rois.geojson", "project.qpproj", "features.csv")
#' settings <- figure_settings(view = list(feature = "Gls"), style = list(dpi = 600))
#' export_figure(dataset, settings, "Gls.pdf")
#' }
export_figure <- function(dataset, settings = figure_settings(), file, format = NULL, image = NULL,
                          limits = upload_limits()) {
  settings <- check_figure_settings(settings)
  style <- settings$style
  if (is.null(format)) format <- file_format(file)
  if (is.null(format)) format <- style$export_format
  if (!format %in% names(export_formats())) stop_problem(text_export_format_unknown(format))
  messages <- new_messages()
  if (format %in% c("png", "tiff")) check_export_pixels(style, limits)
  if (is.null(image)) image <- export_image(dataset, settings)
  if (dim(image$image)[2] < image$needed_px) {
    messages <- add_message(messages, "note", text_export_few_pixels(dim(image$image)[2]))
  }

  plot <- make_figure(dataset, settings, image)
  write_figure(plot, file, format, settings)
  if (format == "pdf") {
    fonts <- pdf_font_names(file)
    other <- fonts[!startsWith(fonts, "Liberation")]
    if (length(other) > 0) {
      # on a cairo that cannot read font files (R for Windows) this is
      # expected: the look-alikes were asked for (see `write_figure()`)
      messages <- if (cairo_reads_font_files()) {
        add_message(messages, "warning", text_pdf_other_fonts(other))
      } else {
        add_message(messages, "note", text_pdf_look_alikes())
      }
    }
  }
  invisible(list(file = file, messages = messages))
}

#' Export one figure per feature, as a zip file
#'
#' Each feature gets its own file in the zip, drawn with the same settings
#' (see [export_figure()]): number features use their own color range
#' (from `settings$color_range`, or the range of their values), category
#' features the category palette. A marker (`view$marker_feature`, #39) is
#' the same on every figure. Files are named after the features (see
#' `export_file_names()`).
#'
#' @inheritParams export_figure
#' @param file The zip file to write.
#' @param features The features, one file each; by default
#'   `settings$batch$features`. Names that are not features are left out,
#'   with a warning.
#' @param format "png", "tiff", "pdf" or "svg"; by default
#'   `settings$style$export_format`.
#' @param progress `NULL`, or a function called after each file with the
#'   number done and the number of files (e.g. for a progress bar).
#'
#' @return Invisibly, a list: `file`, `files` (the names in the zip) and
#'   `messages`.
#' @export
#' @examples
#' \dontrun{
#' dataset <- build_dataset("image.png", "rois.geojson", "project.qpproj", "features.csv")
#' export_figures(dataset, figure_settings(), "figures.zip", features = c("Gls", "Vim"))
#' }
export_figures <- function(dataset, settings = figure_settings(), file, features = NULL, format = NULL,
                           progress = NULL, limits = upload_limits()) {
  settings <- check_figure_settings(settings)
  if (is.null(features)) features <- settings$batch$features
  if (is.null(format)) format <- settings$style$export_format
  if (!format %in% names(export_formats())) stop_problem(text_export_format_unknown(format))
  messages <- new_messages()
  unknown <- setdiff(features, names(dataset$features))
  if (length(unknown) > 0) messages <- add_message(messages, "warning", text_batch_unknown(unknown))
  features <- unique(setdiff(features, unknown))
  if (length(features) == 0) stop_problem(text_batch_no_features())
  if (format %in% c("png", "tiff")) check_export_pixels(settings$style, limits)

  folder <- tempfile("roiprot-export-")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  names <- export_file_names(features, format)
  each <- lapply(features, function(f) {
    s <- settings
    s$view$feature <- f
    s
  })
  # the image's width depends on the legend, so files are made in order of
  # it, and each image part is made once and kept only while it is needed
  widths <- vapply(each, function(s) export_image_px(dataset, s), numeric(1))
  image <- NULL
  for (n in seq_along(features)) {
    i <- order(widths)[n]
    if (is.null(image) || image$needed_px != widths[i]) {
      image <- NULL
      image <- export_image(dataset, each[[i]], widths[i])
    }
    written <- export_figure(dataset, each[[i]], file.path(folder, names[i]), format, image, limits)
    messages <- rbind(messages, written$messages)
    if (!is.null(progress)) progress(n, length(features))
  }
  zip::zip(file, names, root = folder, mode = "cherry-pick")
  invisible(list(file = file, files = names, messages = unique(messages)))
}

#' The image part for an exported file
#'
#' The crop, shrunk to the pixels the image fills at the figure's size and
#' dpi (see `image_box_mm()`), averaging pixels; never enlarged.
#'
#' @inheritParams make_figure
#' @param width_px The width it fills, if already known (from
#'   `export_image_px()`).
#' @return The image part (see `figure_image()`), with `needed_px`: the
#'   width the figure needs (more than the image has when the crop is
#'   small).
#' @noRd
export_image <- function(dataset, settings, width_px = export_image_px(dataset, settings)) {
  image <- figure_image(dataset, settings, width_px = width_px, smooth = TRUE)
  image$needed_px <- width_px
  image
}

#' How many pixels across the image fills in an exported file
#' @noRd
export_image_px <- function(dataset, settings) {
  max(1, round(image_box_mm(dataset, settings)$width / 25.4 * settings$style$dpi))
}

#' The size of a PNG or TIFF file, in pixels
#'
#' @param style The `style` settings.
#' @return `c(width, height)`.
#' @noRd
export_size_px <- function(style) {
  round(c(style$width_mm, style$height_mm) / 25.4 * style$dpi)
}

#' Stop if a PNG or TIFF file would be too large
#' @noRd
check_export_pixels <- function(style, limits) {
  size <- export_size_px(style)
  if (prod(size) > limits$export_pixels) stop_problem(text_export_too_large(size, limits$export_pixels))
}

#' The export formats and their file endings
#' @noRd
export_formats <- function() {
  c(png = "png", tiff = "tif", pdf = "pdf", svg = "svg")
}

#' The format a file name's ending stands for, or `NULL`
#' @noRd
file_format <- function(file) {
  if (!grepl(".", basename(file), fixed = TRUE)) return(NULL)
  ending <- tolower(sub(".*\\.", "", basename(file)))
  formats <- c(png = "png", tif = "tiff", tiff = "tiff", pdf = "pdf", svg = "svg")
  if (ending %in% names(formats)) formats[[ending]] else NULL
}

#' Safe file names for features
#'
#' Made from the feature names so they work on any computer: letters,
#' digits, "-", "_" and "." only ("\\u00b5" becomes "u", anything else
#' "_"), at most 80 characters, no names Windows keeps for itself (e.g.
#' "CON"), and each name once, also when upper and lower case are not told
#' apart (a number is added: "Gls_2").
#'
#' @param features Feature names.
#' @param format "png", "tiff", "pdf" or "svg".
#' @return File names, in the order of `features`.
#' @noRd
export_file_names <- function(features, format) {
  paste0(safe_file_stems(features), ".", export_formats()[[format]])
}

#' The name of a downloaded file: the typed name, or the default
#'
#' The typed name is made safe as in `export_file_names()`. An ending typed
#' with it (".png", ".tif", ".tiff", ".pdf", ".svg" or ".zip") is dropped,
#' since the ending follows the file format. An empty name, or one with
#' nothing usable in it, gives the default.
#'
#' @param typed The typed name (may be `NULL`).
#' @param default The default name, without ending (already safe).
#' @param ending The ending to add, e.g. "png", "tif" or "zip".
#' @return One file name.
#' @noRd
typed_file_name <- function(typed, default, ending) {
  typed <- if (length(typed) == 0 || is.na(typed[1])) "" else trimws(as.character(typed[1]))
  typed <- sub("\\.(png|tiff?|pdf|svg|zip)$", "", typed, ignore.case = TRUE)
  paste0(safe_file_stems(typed, fallback = default), ".", ending)
}

#' File names without ending, safe on any computer (see `export_file_names()`)
#'
#' @param x Names.
#' @param fallback The name used for a name with nothing usable in it.
#' @noRd
safe_file_stems <- function(x, fallback = "feature") {
  x <- gsub("\u00b5", "u", enc2utf8(as.character(x)), fixed = TRUE)
  x <- gsub("[^A-Za-z0-9._-]+", "_", x)
  x <- gsub("^[._]+|[._]+$", "", x)
  x <- sub("[._]+$", "", substr(x, 1, 80))
  x[is.na(x) | x == ""] <- fallback
  reserved <- c("CON", "PRN", "AUX", "NUL", paste0("COM", 1:9), paste0("LPT", 1:9))
  windows <- toupper(sub("\\..*", "", x)) %in% reserved
  x[windows] <- paste0(x[windows], "_")
  # each name once, ignoring case
  taken <- character()
  for (i in seq_along(x)) {
    name <- x[i]
    n <- 1
    while (tolower(name) %in% taken) {
      n <- n + 1
      name <- paste0(x[i], "_", n)
    }
    x[i] <- name
    taken <- c(taken, tolower(name))
  }
  x
}

#' Draw a figure into a file
#'
#' @param plot A ggplot from [make_figure()].
#' @param file The file to write.
#' @param format "png", "tiff", "pdf" or "svg".
#' @param settings Settings from [figure_settings()].
#' @noRd
write_figure <- function(plot, file, format, settings) {
  style <- settings$style
  width <- style$width_mm / 25.4
  height <- style$height_mm / 25.4
  # whole pixels, rounded (ragg would round down)
  px <- export_size_px(style)
  # cairo without FreeType (R for Windows) cannot use the shipped fonts:
  # ask for fonts with the same letter widths, so the layout stays the same
  if (format == "pdf" && !cairo_reads_font_files()) plot <- use_font_look_alikes(plot)
  switch(format,
    png = ragg::agg_png(file, width = px[1], height = px[2], units = "px", res = style$dpi),
    # LZW: lossless and opened by every program; no see-through layer
    tiff = ragg::agg_tiff(file, width = px[1], height = px[2], units = "px", res = style$dpi, compression = "lzw"),
    pdf = grDevices::cairo_pdf(file, width = width, height = height),
    svg = svglite::svglite(file, width = width, height = height)
  )
  device <- grDevices::dev.cur()
  tryCatch(print(plot), finally = grDevices::dev.off(device))
  if (format == "svg") embed_svg_fonts(file, unique(c(style$font, settings$labels$font)))
  invisible(file)
}

#' Put the shipped fonts inside an SVG file
#'
#' The SVG names the fonts (e.g. "Liberation Sans"), which most computers
#' do not have. This adds each font file to the SVG's style block, so a
#' browser shows the same font as the screen. The figure has no bold
#' text, so the regular faces are added, and the italic ones when the SVG
#' has italic text (a legend title in italics).
#'
#' @param file An SVG file written by svglite.
#' @param fonts The fonts used, names of `shipped_fonts()`.
#' @noRd
embed_svg_fonts <- function(file, fonts) {
  svg <- readLines(file, warn = FALSE, encoding = "UTF-8")
  styles <- c(Regular = "normal", if (any(grepl("font-style: italic", svg, fixed = TRUE))) c(Italic = "italic"))
  face <- function(font, kind) {
    path <- system.file("fonts", paste0(shipped_fonts()[[font]], "-", kind, ".ttf"), package = "roiprotbrowser")
    data <- jsonlite::base64_enc(readBin(path, "raw", file.size(path)))
    sprintf(
      paste0(
        "@font-face { font-family: \"%s\"; font-style: %s; ",
        "src: url(\"data:font/ttf;base64,%s\") format(\"truetype\"); }"
      ),
      font, styles[[kind]], gsub("\\s", "", data)
    )
  }
  faces <- unlist(lapply(fonts, function(font) vapply(names(styles), function(kind) face(font, kind), "")))
  at <- grep("<![CDATA[", svg, fixed = TRUE)[1]
  if (is.na(at)) return(invisible(FALSE))
  svg[at] <- sub("<![CDATA[", paste0("<![CDATA[\n", paste(faces, collapse = "\n")), svg[at], fixed = TRUE)
  writeLines(svg, file, useBytes = TRUE)
  invisible(TRUE)
}
