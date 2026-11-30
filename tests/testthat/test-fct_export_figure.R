# Exported files, made from the made-up files only. Files are written to a
# temporary folder that is deleted after each test.

test_that("each format is written at the figure's size and opens", {
  d <- fixture_dataset()
  s <- settings_for("Vim", labels = list(show = "id"), style = list(width_mm = 120, height_mm = 100, dpi = 200))
  folder <- withr::local_tempdir()
  size <- export_size_px(s$style)
  expect_identical(size, c(945, 787))

  png_file <- export_figure(d, s, file.path(folder, "a.png"))$file
  expect_identical(dim(png::readPNG(png_file))[2:1], as.integer(size))

  tiff_file <- export_figure(d, s, file.path(folder, "a.tif"))$file
  info <- magick::image_info(magick::image_read(tiff_file))
  expect_identical(info$format, "TIFF")
  expect_identical(c(info$width, info$height), as.integer(size))
  expect_identical(info$density, "200x200")
  expect_false(info$matte) # no see-through layer

  pdf_file <- export_figure(d, s, file.path(folder, "a.pdf"))$file
  expect_identical(readBin(pdf_file, "raw", 5), charToRaw("%PDF-"))
  expect_identical(pdf_font_names(pdf_file), pdf_fonts_here("Liberation Sans"))

  svg_file <- export_figure(d, s, file.path(folder, "a.svg"))$file
  svg <- paste(readLines(svg_file, encoding = "UTF-8"), collapse = "\n")
  expect_match(svg, "<svg", fixed = TRUE)
  expect_match(svg, ">roi_1</text>", fixed = TRUE) # text stays text
  expect_identical(lengths(regmatches(svg, gregexpr("<path", svg))), 6L) # one shape per ROI
  expect_match(svg, "viewBox='0 0 340.16 283.46'", fixed = TRUE) # 120 x 100 mm in points
})

test_that("the format comes from the file's ending, or from the settings", {
  d <- fixture_dataset()
  folder <- withr::local_tempdir()
  s <- settings_for("Vim", style = list(export_format = "pdf"))
  export_figure(d, s, file.path(folder, "a.png"))
  expect_identical(readBin(file.path(folder, "a.png"), "raw", 4), as.raw(c(0x89, 0x50, 0x4e, 0x47)))
  export_figure(d, s, file.path(folder, "no_ending"))
  expect_identical(readBin(file.path(folder, "no_ending"), "raw", 4), charToRaw("%PDF"))
  export_figure(d, s, file.path(folder, "b.pdf"), format = "svg")
  expect_match(readLines(file.path(folder, "b.pdf"), n = 1), "<?xml", fixed = TRUE)
  expect_error(export_figure(d, s, file.path(folder, "c"), format = "jpeg"), "png, tiff, pdf or svg", class = "roiprot_problem")

  expect_identical(file_format("x.TIF"), "tiff")
  expect_identical(file_format("x.tiff"), "tiff")
  expect_null(file_format("x.jpeg"))
  expect_null(file_format("x"))
})

test_that("the PDF and SVG files use the shipped fonts (or, in a PDF on Windows, look-alikes)", {
  d <- fixture_dataset()
  folder <- withr::local_tempdir()
  s <- settings_for("Vim", labels = list(show = "id", font = "Liberation Serif"))
  export_figure(d, s, file.path(folder, "a.pdf"))
  expect_setequal(pdf_font_names(file.path(folder, "a.pdf")), pdf_fonts_here(c("Liberation Sans", "Liberation Serif")))

  # both font files are inside the SVG, as data
  export_figure(d, s, file.path(folder, "a.svg"))
  svg <- paste(readLines(file.path(folder, "a.svg"), encoding = "UTF-8"), collapse = "\n")
  face <- "@font-face \\{ font-family: \"[^\"]+\"; font-style: normal; src: url\\(\"data:font/ttf;base64,"
  expect_length(regmatches(svg, gregexpr(face, svg))[[1]], 2)
  # no italic text, so no italic faces
  expect_no_match(svg, "font-style: italic", fixed = TRUE)
  expect_match(svg, "font-family: \"Liberation Serif\"", fixed = TRUE)
  # the embedded data is the font file itself
  data <- regmatches(svg, regexpr("(?<=base64,)[A-Za-z0-9+/=]+", svg, perl = TRUE))
  font <- system.file("fonts", "LiberationSans-Regular.ttf", package = "roiprotbrowser")
  expect_identical(jsonlite::base64_dec(data), readBin(font, "raw", file.size(font)))
})

test_that("an SVG with a legend title in italics has the italic face of its font inside", {
  d <- fixture_dataset()
  file <- file.path(withr::local_tempdir(), "a.svg")
  export_figure(d, settings_for("Vim", italic_titles = "Vim"), file)
  svg <- paste(readLines(file, encoding = "UTF-8"), collapse = "\n")
  expect_match(svg, ">Vim</text>", fixed = TRUE)
  italic <- regmatches(svg, regexpr(
    "(?<=font-family: \"Liberation Sans\"; font-style: italic; src: url\\(\"data:font/ttf;base64,)[A-Za-z0-9+/=]+",
    svg, perl = TRUE
  ))
  font <- system.file("fonts", "LiberationSans-Italic.ttf", package = "roiprotbrowser")
  expect_identical(jsonlite::base64_dec(italic), readBin(font, "raw", file.size(font)))
})

test_that("cairo is pointed to the shipped fonts, keeping the usual font settings", {
  folder <- withr::local_tempdir()
  withr::local_envvar(FONTCONFIG_FILE = "")
  base <- file.path(folder, "base.conf")
  writeLines("<fontconfig/>", base)
  withr::local_envvar(FONTCONFIG_FILE = base)
  config <- cairo_font_config(folder)
  expect_identical(Sys.getenv("FONTCONFIG_FILE"), config)
  text <- readLines(config, encoding = "UTF-8")
  expect_true(any(grepl(sprintf("<dir>%s</dir>", system.file("fonts", package = "roiprotbrowser")), text, fixed = TRUE)))
  expect_true(any(grepl(sprintf("<include ignore_missing=\"yes\">%s</include>", base), text, fixed = TRUE)))
  # made again, it does not include itself
  cairo_font_config(folder)
  expect_false(any(grepl(sprintf(">%s<", config), readLines(config, encoding = "UTF-8"), fixed = TRUE)))
})

test_that("a PDF with other fonts gets a warning", {
  d <- fixture_dataset()
  folder <- withr::local_tempdir()
  local_mocked_bindings(pdf_font_names = function(file) c("LiberationSans", "ArialMT"), cairo_reads_font_files = function() TRUE)
  written <- export_figure(d, settings_for("Vim"), file.path(folder, "a.pdf"))
  expect_identical(written$messages$level, c("note", "warning"))
  expect_match(written$messages$text[2], "uses ArialMT instead", fixed = TRUE)
})

test_that("where cairo cannot read font files, a PDF asks for look-alikes and says so calmly", {
  d <- fixture_dataset()
  folder <- withr::local_tempdir()
  local_mocked_bindings(pdf_font_names = function(file) c("ArialMT", "TimesNewRomanPSMT"), cairo_reads_font_files = function() FALSE)
  written <- export_figure(d, settings_for("Vim"), file.path(folder, "a.pdf"))
  expect_identical(written$messages$level, c("note", "note"))
  expect_match(written$messages$text[2], "PDFs use Arial and Times New Roman", fixed = TRUE)
  expect_false(any(grepl("restart R", written$messages$text, fixed = TRUE)))

  # once in a batch, not once per file
  zip_file <- file.path(folder, "b.zip")
  batch <- export_figures(d, settings_for("Vim"), zip_file, features = c("Gls", "Vim"), format = "pdf")
  expect_identical(sum(grepl("PDFs use Arial", batch$messages$text, fixed = TRUE)), 1L)
})

test_that("the look-alike fonts replace the shipped ones in the theme, the labels and the scale bar, in a copy", {
  d <- fixture_dataset()
  s <- settings_for("Vim", labels = list(show = "id", font = "Liberation Serif"), style = list(scale_bar = TRUE))
  plot <- make_figure(d, s)
  swapped <- use_font_look_alikes(plot)
  layer_fonts <- function(p) unlist(lapply(p$layers, function(l) l$aes_params$family))
  expect_setequal(layer_fonts(plot), c("Liberation Serif", "Liberation Sans"))
  expect_setequal(layer_fonts(swapped), c("Times New Roman", "Arial"))
  expect_identical(swapped$theme$legend.title$family, "Arial")
  expect_identical(swapped$theme$text$family, "Arial")
  # the plot passed in keeps its fonts
  expect_identical(plot$theme$legend.title$family, "Liberation Sans")
  expect_setequal(layer_fonts(plot), c("Liberation Serif", "Liberation Sans"))

  # Windows' cairo uses them by name: serif text keeps serif letter widths
  skip_if(cairo_reads_font_files(), "cairo reads the shipped font files here")
  file <- withr::local_tempfile(fileext = ".pdf")
  grDevices::cairo_pdf(file, 5, 4)
  print(swapped)
  grDevices::dev.off()
  expect_setequal(pdf_font_names(file), c("ArialMT", "TimesNewRomanPSMT"))
})

test_that("the image is cut to the crop and shrunk to the pixels it fills, never enlarged", {
  d <- fixture_dataset() # a 200 x 200 px image
  no_legend <- list(width_mm = 120, height_mm = 100, legend = FALSE)

  # 96 mm high (100 mm less the margins), so 96 mm wide: 189 px at 50 dpi
  s <- settings_for("Vim", style = c(no_legend, dpi = 50))
  expect_equal(image_box_mm(d, s), list(width = 96, height = 96))
  expect_identical(export_image_px(d, s), 189)
  image <- export_image(d, s)
  expect_identical(dim(image$image), c(189L, 189L))
  expect_identical(image$area, crop_area(d, NULL))

  # at 300 dpi it would need 1,134 px; the image has 200
  s <- settings_for("Vim", style = c(no_legend, dpi = 300))
  image <- export_image(d, s)
  expect_identical(dim(image$image), c(200L, 200L))
  expect_identical(image$needed_px, 1134)
  written <- export_figure(d, s, withr::local_tempfile(fileext = ".png"), image = image)
  expect_identical(written$messages$level, "note")
  expect_match(written$messages$text, "has 200 pixels across", fixed = TRUE)

  # a crop 100 px wide and 50 high keeps its own pixels
  crop <- list(x_min = 20, x_max = 120, y_min = 100, y_max = 150)
  s <- settings_for("Vim", view = list(crop = crop), style = c(no_legend, dpi = 600))
  image <- export_image(d, s)
  expect_identical(dim(image$image), c(50L, 100L))
  expect_identical(image$image, cut_image(d$image$image, crop_area(d, crop)))

  # in a narrower figure, the legend takes room from the image
  narrow <- list(width_mm = 110, height_mm = 100, dpi = 50)
  expect_identical(export_image_px(d, settings_for("Vim", style = c(narrow, legend = FALSE))), 189)
  expect_lt(export_image_px(d, settings_for("Vim", style = narrow)), 189)
})

test_that("the image in an exported PNG is not resampled again", {
  # every image pixel is drawn as exactly one file pixel: a 1-pixel
  # checkerboard comes out with its pixels black and white, not mixed
  p <- fixture_parts()
  size <- 189
  board <- outer(seq_len(size), seq_len(size), function(i, j) (i + j) %% 2 == 0)
  p$image <- fake_image(size, size)
  p$image$image[] <- as.integer(t(ifelse(board, pixel(255, 255, 255), pixel(0, 0, 0))))
  d <- build_dataset(p$image, p$rois, NULL, p$table, downscale = 4000 / size)
  s <- settings_for("Vim", style = list(width_mm = 120, height_mm = 100, legend = FALSE, dpi = 50, roi_opacity = 0))
  expect_identical(export_image_px(d, s), size)
  file <- withr::local_tempfile(fileext = ".png")
  export_figure(d, s, file)
  pixels <- png::readPNG(file)[, , 1]
  # the middle of the image, away from the scale bar
  middle <- pixels[60:120, 80:140]
  expect_gt(mean(middle == 1 | middle == 0), 0.99)
  expect_gt(mean(middle == 1), 0.4)
})

test_that("the export's image opacity gives the same color as the browser's", {
  # on screen, the browser draws the image with SVG opacity over the
  # background color: opacity x image + (1 - opacity) x background
  p <- fixture_parts()
  p$image$image[] <- pixel(200, 60, 20)
  d <- build_dataset(p$image, p$rois, p$project, p$table)
  s <- settings_for("Vim", style = list(
    image_opacity = 0.4, background_color = "#0000FF", roi_opacity = 0, legend = FALSE, scale_bar = FALSE,
    width_mm = 50, height_mm = 50, dpi = 100
  ))
  file <- withr::local_tempfile(fileext = ".png")
  export_figure(d, s, file)
  pixels <- round(png::readPNG(file) * 255)
  colors <- table(paste(pixels[, , 1], pixels[, , 2], pixels[, , 3]))
  most <- as.numeric(strsplit(names(which.max(colors)), " ")[[1]])
  browser <- 0.4 * c(200, 60, 20) + 0.6 * c(0, 0, 255)
  expect_lte(max(abs(most - browser)), 1)
})

test_that("the screen and the export draw the same shapes and texts in the same places", {
  d <- fixture_dataset()
  s <- settings_for("Vim", labels = list(show = "id and value"), style = list(width_mm = 120, height_mm = 100))
  screen <- screen_figure(d, s, figure_image(d, s, width_px = 100), url = "IMAGE")$x$html
  file <- withr::local_tempfile(fileext = ".svg")
  export_figure(d, s, file)
  export <- paste(readLines(file, encoding = "UTF-8"), collapse = "\n")

  # the image's place and size
  image_box <- function(svg) {
    tag <- regmatches(svg, regexpr("<image [^>]+>", svg))
    vapply(c("x", "y", "width", "height"), function(a) svg_number(tag, a), numeric(1))
  }
  expect_equal(image_box(export), image_box(screen), tolerance = 0.01)

  # each ROI: its outline and color
  shapes <- function(svg) {
    paths <- regmatches(svg, gregexpr("<path [^>]+>", svg))[[1]]
    lapply(paths, function(p) {
      d <- regmatches(p, regexpr("(?<= d=')[^']+", p, perl = TRUE))
      list(
        points = as.numeric(regmatches(d, gregexpr("[0-9.]+", d))[[1]]),
        fill = regmatches(p, regexpr("#[0-9A-F]{6}", p))
      )
    })
  }
  screen_shapes <- shapes(screen)
  export_shapes <- shapes(export)
  expect_length(export_shapes, 6)
  expect_length(screen_shapes, 6)
  for (i in seq_along(screen_shapes)) {
    expect_identical(export_shapes[[i]]$fill, screen_shapes[[i]]$fill)
    expect_equal(export_shapes[[i]]$points, screen_shapes[[i]]$points, tolerance = 0.01)
  }

  # each text (labels, legend, scale bar): its words, left edge and baseline
  texts <- function(svg) {
    tags <- regmatches(svg, gregexpr("<text [^>]+>[^<]*</text>", svg))[[1]]
    data.frame(
      text = sub(".*>([^<]*)</text>", "\\1", tags),
      left = vapply(tags, function(t) {
        x <- svg_number(t, "x")
        width <- svg_number(t, "textLength")
        anchor <- regmatches(t, regexpr("(?<=text-anchor=')[a-z]+", t, perl = TRUE))
        if (length(anchor) == 0) x else x - width * c(start = 0, middle = 0.5, end = 1)[[anchor]]
      }, numeric(1), USE.NAMES = FALSE),
      y = vapply(tags, svg_number, numeric(1), name = "y", USE.NAMES = FALSE)
    )
  }
  screen_texts <- texts(screen)
  export_texts <- texts(export)
  expect_identical(export_texts$text, screen_texts$text)
  expect_true(all(c("roi_1: 3.2", "Vim", "100 \u00b5m") %in% export_texts$text))
  expect_equal(export_texts$left, screen_texts$left, tolerance = 0.01)
  expect_equal(export_texts$y, screen_texts$y, tolerance = 0.01)
})

test_that("the screen and the export draw the marker in the same places, sizes and colors (#39)", {
  d <- marker_dataset()
  s <- settings_for(
    "Vim", view = list(marker_feature = "Vim_S72_norm"), style = list(width_mm = 120, height_mm = 100)
  )
  screen <- screen_figure(d, s, figure_image(d, s, width_px = 100), url = "IMAGE")$x$html
  file <- withr::local_tempfile(fileext = ".svg")
  export_figure(d, s, file)
  export <- paste(readLines(file, encoding = "UTF-8"), collapse = "\n")

  circles <- function(svg) {
    tags <- regmatches(svg, gregexpr("<circle [^>]+>", svg))[[1]]
    # ggiraph writes the radius in pt (r='2.81pt'): 4/3 of the drawing's
    # units, as the browser draws it; svglite in the drawing's units
    in_pt <- grepl(" r='[0-9.]+pt'", tags)
    data.frame(
      cx = vapply(tags, svg_number, numeric(1), name = "cx", USE.NAMES = FALSE),
      cy = vapply(tags, svg_number, numeric(1), name = "cy", USE.NAMES = FALSE),
      r = vapply(tags, svg_number, numeric(1), name = "r", USE.NAMES = FALSE) * ifelse(in_pt, 4 / 3, 1),
      color = vapply(tags, function(t) regmatches(t, regexpr("#[0-9A-F]{6}", t)), "", USE.NAMES = FALSE)
    )
  }
  on_screen <- circles(screen)
  exported <- circles(export)
  # 5 ROIs with a value: each an outline and a marker
  expect_identical(nrow(exported), 10L)
  expect_identical(nrow(on_screen), 10L)
  expect_equal(exported[c("cx", "cy", "r")], on_screen[c("cx", "cy", "r")], tolerance = 0.01)
  expect_identical(exported$color, on_screen$color)
  expect_true("#1A1A1A" %in% exported$color) # the outline
  # its legend title in both
  expect_match(export, ">Vim_S72_norm<", fixed = TRUE)
  expect_match(screen, ">Vim_S72_norm<", fixed = TRUE)
})

test_that("the screen and the export draw the legend at the same size, with the same text sizes (#44)", {
  d <- marker_dataset()
  s <- settings_for(
    "Vim", view = list(marker_feature = "Vim_S72_norm", unit = "log2 intensity"),
    style = list(
      width_mm = 120, height_mm = 100, legend_bar_length_mm = 30, legend_bar_thickness_mm = 3,
      legend_title_size_pt = 10, legend_text_size_pt = 6
    )
  )
  screen <- screen_figure(d, s, figure_image(d, s, width_px = 100), url = "IMAGE")$x$html
  file <- withr::local_tempfile(fileext = ".svg")
  export_figure(d, s, file)
  export <- paste(readLines(file, encoding = "UTF-8"), collapse = "\n")

  # the image, then the two color bars: 3 mm by 30 mm, in pt
  boxes <- function(svg) {
    tags <- regmatches(svg, gregexpr("<image [^>]+>", svg))[[1]]
    t(vapply(tags, function(tag) vapply(c("x", "y", "width", "height"), function(a) svg_number(tag, a), 0), numeric(4)))
  }
  expect_identical(nrow(boxes(export)), 3L)
  expect_equal(unname(boxes(export)), unname(boxes(screen)), tolerance = 0.01)
  expect_equal(unname(boxes(export)[2:3, c("width", "height")]), matrix(c(3, 3, 30, 30) / 25.4 * 72, 2), tolerance = 0.01)

  # the texts' sizes: ggiraph and svglite write the same number
  sizes <- function(svg) {
    tags <- regmatches(svg, gregexpr("<text [^>]+>[^<]*</text>", svg))[[1]]
    stats::setNames(vapply(tags, svg_font_size, 0, USE.NAMES = FALSE), sub(".*>([^<]*)</text>", "\\1", tags))
  }
  expect_identical(sizes(export), sizes(screen))
  expect_equal(sizes(export)[c("Vim", "Vim_S72_norm", "log2 intensity", "0")], c(Vim = 10, Vim_S72_norm = 10, "log2 intensity" = 8, "0" = 6))
})

test_that("each format is written with a marker (#39)", {
  d <- marker_dataset()
  s <- settings_for(
    "Vim", view = list(marker_feature = "Grade"), style = list(width_mm = 60, height_mm = 50, dpi = 100)
  )
  for (format in c("png", "tiff", "pdf", "svg")) {
    file <- withr::local_tempfile(fileext = paste0(".", format))
    expect_no_error(export_figure(d, s, file))
    expect_gt(file.size(file), 0)
  }
})

test_that("several features: every figure has the same marker (#39)", {
  d <- marker_dataset()
  s <- settings_for(
    "Vim",
    view = list(marker_feature = "Vim_S72_norm"),
    style = list(width_mm = 60, height_mm = 50, export_format = "svg"),
    legend_titles = list(Vim_S72_norm = "pS72 / Vim"),
    batch = list(features = c("Vim", "Gls"))
  )
  zip_file <- withr::local_tempfile(fileext = ".zip")
  export_figures(d, s, zip_file)
  folder <- withr::local_tempdir()
  zip::unzip(zip_file, exdir = folder)
  for (name in c("Vim.svg", "Gls.svg")) {
    svg <- paste(readLines(file.path(folder, name), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    expect_length(regmatches(svg, gregexpr("<circle ", svg))[[1]], 10)
    expect_match(svg, ">pS72 / Vim<", fixed = TRUE)
  }
})

test_that("several features: every figure gets the unit, and the marker's unit (#42)", {
  d <- marker_dataset()
  s <- settings_for(
    "Vim",
    view = list(marker_feature = "Vim_S72_norm", unit = "log2 intensity", marker_unit = "log2 ratio"),
    style = list(width_mm = 60, height_mm = 50, export_format = "svg"),
    batch = list(features = c("Vim", "Gls"))
  )
  zip_file <- withr::local_tempfile(fileext = ".zip")
  export_figures(d, s, zip_file)
  folder <- withr::local_tempdir()
  zip::unzip(zip_file, exdir = folder)
  for (name in c("Vim.svg", "Gls.svg")) {
    svg <- paste(readLines(file.path(folder, name), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    expect_match(svg, ">log2 intensity<", fixed = TRUE, label = name)
    expect_match(svg, ">log2 ratio<", fixed = TRUE, label = name)
  }
})

test_that("several features: every figure gets the legend's sizes, both legends (#44)", {
  d <- marker_dataset()
  s <- settings_for(
    "Vim",
    view = list(marker_feature = "Vim_S72_norm"),
    style = list(
      width_mm = 80, height_mm = 120, export_format = "svg",
      legend_bar_length_mm = 30, legend_bar_thickness_mm = 3, legend_title_size_pt = 12
    ),
    batch = list(features = c("Vim", "Gls"))
  )
  zip_file <- withr::local_tempfile(fileext = ".zip")
  export_figures(d, s, zip_file)
  folder <- withr::local_tempdir()
  zip::unzip(zip_file, exdir = folder)
  for (name in c("Vim.svg", "Gls.svg")) {
    svg <- paste(readLines(file.path(folder, name), warn = FALSE, encoding = "UTF-8"), collapse = "
")
    bars <- regmatches(svg, gregexpr("<image [^>]+>", svg))[[1]][-1]
    expect_equal(vapply(bars, svg_number, 0, name = "height", USE.NAMES = FALSE), rep(30 / 25.4 * 72, 2), tolerance = 0.01, label = name)
    expect_equal(vapply(bars, svg_number, 0, name = "width", USE.NAMES = FALSE), rep(3 / 25.4 * 72, 2), tolerance = 0.01, label = name)
    feature <- sub(".svg", "", name, fixed = TRUE)
    title <- regmatches(svg, regexpr(sprintf("<text [^>]+>%s</text>", feature), svg))
    expect_identical(svg_font_size(title), 12, label = name)
  }
})

test_that("the legend's color bar is smooth in the exported PNG", {
  d <- fixture_dataset()
  s <- settings_for("Vim", style = list(width_mm = 120, height_mm = 100, dpi = 300))
  file <- withr::local_tempfile(fileext = ".png")
  export_figure(d, s, file)
  pixels <- round(png::readPNG(file) * 255)
  # the color bar: the middle of the columns right of the image with many colors
  right <- seq(round(dim(pixels)[2] * 0.85), dim(pixels)[2])
  colors <- function(col) paste(pixels[, col, 1], pixels[, col, 2], pixels[, col, 3])
  counts <- vapply(right, function(col) length(unique(colors(col))), integer(1))
  expect_gt(max(counts), 200)
  bar <- round(mean(range(right[counts > 200])))
  # its rows: the longest run of colored (not white) rows
  colored <- rle(rowSums(abs(pixels[, bar, ] - 255)) > 30)
  longest <- which.max(ifelse(colored$values, colored$lengths, 0))
  last <- cumsum(colored$lengths)[longest]
  rows <- (last - colored$lengths[longest] + 3):(last - 2) # without the soft edges
  expect_gt(length(rows), 300)
  # neighbouring rows differ by a few color levels at most: no bands
  expect_lte(max(rowSums(abs(diff(pixels[rows, bar, ])))), 6)
})

test_that("a PNG or TIFF over the pixel limit is not made", {
  d <- fixture_dataset()
  s <- settings_for("Vim", style = list(width_mm = 100, height_mm = 100, dpi = 300))
  limits <- utils::modifyList(upload_limits(), list(export_pixels = 1e6))
  file <- withr::local_tempfile(fileext = ".png")
  expect_error(
    export_figure(d, s, file, limits = limits),
    "1,181 x 1,181 pixels; the limit is 1 million. Please choose a lower dpi",
    fixed = TRUE, class = "roiprot_problem"
  )
  expect_false(file.exists(file))
  # PDF and SVG have no pixel size
  expect_silent(export_figure(d, s, withr::local_tempfile(fileext = ".pdf"), limits = limits))
})

test_that("several features give a zip with one file each", {
  d <- fixture_dataset()
  s <- settings_for(
    "Vim",
    style = list(width_mm = 60, height_mm = 50, dpi = 100),
    color_range = list(Gls = list(min = 0, max = 100)),
    batch = list(features = c("Vim", "Grade", "Area \u00b5m^2 (QuPath)", "Gls"))
  )
  zip_file <- withr::local_tempfile(fileext = ".zip")
  done <- integer()
  written <- export_figures(d, s, zip_file, progress = function(n, total) done <<- c(done, n, total))
  names <- c("Vim.png", "Grade.png", "Area_um_2_QuPath.png", "Gls.png")
  expect_identical(written$files, names)
  expect_setequal(zip::zip_list(zip_file)$filename, names)
  expect_identical(done, c(1L, 4L, 2L, 4L, 3L, 4L, 4L, 4L))

  # each file is the figure of its feature, at the figure's size
  folder <- withr::local_tempdir()
  zip::unzip(zip_file, exdir = folder)
  for (name in names) expect_identical(dim(png::readPNG(file.path(folder, name)))[2:1], as.integer(export_size_px(s$style)))
  one <- withr::local_tempfile(fileext = ".png")
  export_figure(d, settings_for("Gls", style = s$style, color_range = s$color_range), one)
  expect_identical(png::readPNG(file.path(folder, "Gls.png")), png::readPNG(one))
})

test_that("several features: each figure has its own legend title", {
  d <- fixture_dataset()
  s <- settings_for(
    "Vim",
    style = list(width_mm = 60, height_mm = 50, export_format = "svg"),
    legend_titles = list(Vim = "Vimentin (a.u.)"),
    batch = list(features = c("Vim", "Gls"))
  )
  zip_file <- withr::local_tempfile(fileext = ".zip")
  export_figures(d, s, zip_file)
  folder <- withr::local_tempdir()
  zip::unzip(zip_file, exdir = folder)
  svg_text <- function(name) paste(readLines(file.path(folder, name), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(svg_text("Vim.svg"), ">Vimentin (a.u.)<", fixed = TRUE)
  expect_match(svg_text("Gls.svg"), ">Gls<", fixed = TRUE)
  expect_false(grepl("Vimentin", svg_text("Gls.svg"), fixed = TRUE))
})

test_that("several features: unknown names are left out, with a warning", {
  d <- fixture_dataset()
  s <- settings_for("Vim", style = list(width_mm = 60, height_mm = 50, dpi = 100, export_format = "svg"))
  zip_file <- withr::local_tempfile(fileext = ".zip")
  written <- export_figures(d, s, zip_file, features = c("Vim", "Nope"))
  expect_identical(written$files, "Vim.svg")
  expect_true("warning" %in% written$messages$level)
  expect_match(written$messages$text[written$messages$level == "warning"], "\"Nope\"", fixed = TRUE)
  expect_error(export_figures(d, s, zip_file, features = "Nope"), "at least one feature", class = "roiprot_problem")
  expect_error(export_figures(d, s, zip_file), "at least one feature", class = "roiprot_problem")
})

test_that("file names made from feature names are safe on any computer, and each is used once", {
  expect_identical(export_file_names("Vim", "png"), "Vim.png")
  expect_identical(export_file_names("Vim", "tiff"), "Vim.tif")
  expect_identical(export_file_names("Area \u00b5m^2 (QuPath)", "pdf"), "Area_um_2_QuPath.pdf")
  expect_identical(export_file_names(c("a/b:c", "..hidden", "", "con", "LPT1.x"), "svg"),
    c("a_b_c.svg", "hidden.svg", "feature.svg", "con_.svg", "LPT1.x_.svg"))
  expect_identical(export_file_names(c("Gls", "GLS", "gls", "Gls_2"), "png"),
    c("Gls.png", "GLS_2.png", "gls_3.png", "Gls_2_2.png"))
  expect_identical(nchar(export_file_names(strrep("a", 200), "png")), 84L)
  expect_true(all(grepl("^[A-Za-z0-9._-]+$", export_file_names(c("\u00e9t\u00e9 1", "x\ty"), "png"))))
})

test_that("typed_file_name() uses the typed name, made safe, or the default", {
  expect_identical(typed_file_name("slide5_Vim", "Vim", "png"), "slide5_Vim.png")
  expect_identical(typed_file_name("  Tumor region (\u00b5m) ", "Vim", "svg"), "Tumor_region_um.svg")
  # the ending follows the format, whatever ending was typed
  expect_identical(typed_file_name("fig.PNG", "Vim", "svg"), "fig.svg")
  expect_identical(typed_file_name("fig.tiff", "Vim", "tif"), "fig.tif")
  expect_identical(typed_file_name("batch.zip", "figures", "zip"), "batch.zip")
  expect_identical(typed_file_name("v1.2", "Vim", "pdf"), "v1.2.pdf")
  # empty, or nothing usable: the default
  for (typed in list(NULL, NA_character_, "", "   ", "///", ".png")) {
    expect_identical(typed_file_name(typed, "Vim", "png"), "Vim.png")
  }
  expect_identical(typed_file_name("con", "Vim", "png"), "con_.png")
  expect_identical(nchar(typed_file_name(strrep("a", 200), "Vim", "zip")), 84L)
})

test_that("pdf_font_names() reads the fonts without the subset prefix", {
  file <- withr::local_tempfile(fileext = ".pdf")
  writeLines(c("%PDF-1.5", "<< /Type /Font /BaseFont /ABCDEF+LiberationSans >>", "<< /BaseFont /Helvetica >>"), file)
  expect_identical(pdf_font_names(file), c("LiberationSans", "Helvetica"))
})
