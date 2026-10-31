# =============================================================================
# THROWAWAY - real-data test.
# The Oct 28 prototype (dev/prototype_app.R), changed to load REAL files from
# local-data/ instead of making up data. Not part of the app.
#
# Reads from local-data/ (never committed):
#   - the image: the largest .png (or set ROI_IMAGE to a file name)
#   - ROI shapes: the .geojson file (QuPath export)
#   - project.qpproj: full-resolution size and pixel size
#   - the feature table: the .csv file (ROIs as rows, ROI ID in column 1)
#
# Run from the package folder:
#   shiny::runApp("dev/prototype_realdata.R")
# Optional, to pick an image:
#   Sys.setenv(ROI_IMAGE = "my image - downsized 4x.png")
#
# Packages: shiny, ggplot2, ggiraph, ragg, png, jsonlite
# =============================================================================

library(shiny)
library(ggplot2)
library(ggiraph)

options(shiny.maxRequestSize = 500 * 1024^2) # allow uploads up to 500 MB

# Choices for the on-screen image width (pixels).
SCREEN_PX_CHOICES <- c(
    "1,000 px (fastest)" = 1000,
    "2,000 px (default)" = 2000,
    "4,000 px (sharper zoom)" = 4000,
    "6,000 px (slow)" = 6000
)
SCREEN_PX_DEFAULT <- 2000

FIG_W_MM <- 180
FIG_H_MM <- 160 # figure size (screen and file)

# ---- small helpers -----------------------------------------------------------

now <- function() proc.time()[["elapsed"]] # seconds, for timing

fmt <- function(x) if (is.na(x)) "n/a" else sprintf("%.0f", x)

# Memory in MB.
#  - "R objects": what R's own memory manager holds (works on every computer).
#  - "whole R process": what the operating system sees (this is what counts on
#    Connect Cloud's 4 GB limit). Linux and other Unix-like systems only; on
#    Windows use Task Manager.
#    The peak is only known on Linux; elsewhere use dev/measure_image_read.R.
mem_text <- function() {
    g <- gc()
    rss <- NA
    rss_peak <- NA
    if (file.exists("/proc/self/status")) {
        # Linux (Connect Cloud)
        s <- readLines("/proc/self/status")
        kb <- function(key) {
            as.numeric(gsub(
                "\\D",
                "",
                grep(paste0("^", key, ":"), s, value = TRUE)
            ))
        }
        rss <- kb("VmRSS") / 1024
        rss_peak <- kb("VmHWM") / 1024
    } else if (.Platform$OS.type == "unix") {
        # other Unix-like systems: ask ps
        rss <- suppressWarnings(as.numeric(system(
            paste("ps -o rss= -p", Sys.getpid()),
            intern = TRUE
        ))) /
            1024
    }
    sprintf(
        "Memory: R objects %.0f MB (peak in this step %.0f) | whole R process %s MB (peak so far %s)",
        sum(g[, 2]),
        sum(g[, ncol(g)]), # last column = "max used (Mb)"; some R setups add a "limit" column before it
        fmt(rss),
        fmt(rss_peak)
    )
}

# ---- real data from local-data/ ----------------------------------------------

# Works whether R runs in the package folder or in dev/.
DATA_DIR <- if (dir.exists("local-data")) "local-data" else "../local-data"

find_file <- function(pattern) {
    f <- list.files(DATA_DIR, pattern, full.names = TRUE, ignore.case = TRUE)
    f <- f[file.size(f) > 0] # skip empty files
    if (length(f) == 0) stop("No ", pattern, " file in ", DATA_DIR)
    f
}

image_file <- if (nzchar(Sys.getenv("ROI_IMAGE"))) {
    file.path(DATA_DIR, Sys.getenv("ROI_IMAGE"))
} else {
    f <- find_file("\\.png$")
    f[which.max(file.size(f))]
}
geojson_file <- find_file("\\.geojson$")[1]
qpproj_file <- find_file("\\.qpproj$")[1]
table_file <- find_file("\\.csv$")[1]

startup_log <- character()

# Image: png decodes straight into a nativeRaster (1 number = 4 bytes per pixel).
gc(reset = TRUE)
t0 <- now()
img_full <- png::readPNG(image_file, native = TRUE)
IMG_H <- dim(img_full)[1]
IMG_W <- dim(img_full)[2]
startup_log <- c(startup_log, sprintf(
    "Image: %s x %s px (%.1f million) read in %.2f s. %s",
    format(IMG_W, big.mark = ","),
    format(IMG_H, big.mark = ","),
    IMG_W * IMG_H / 1e6,
    now() - t0,
    mem_text()
))

# Scale, from the QuPath project file (first image).
proj <- jsonlite::fromJSON(qpproj_file, simplifyVector = FALSE)
meta <- proj$images[[1]]$serverBuilder$metadata
FULL_W <- meta$width
FULL_H <- meta$height
PIXEL_UM <- meta$pixelCalibration$pixelWidth$value
FX <- FULL_W / IMG_W # downscale factor, width
FY <- FULL_H / IMG_H # downscale factor, height
startup_log <- c(startup_log, sprintf(
    paste(
        "Scale: full image %s x %s px at %.3f um/px. Downscale factor:",
        "width %.4f, height %.4f%s. Image pixel = %.3f um."
    ),
    format(FULL_W, big.mark = ","),
    format(FULL_H, big.mark = ","),
    PIXEL_UM,
    FX,
    FY,
    if (abs(FX / FY - 1) > 0.01) " - DIFFERENT: cropped or wrong image?" else " (match)",
    PIXEL_UM * FX
))

# ROI shapes. QuPath coordinates are full-resolution pixels with y counted from
# the top; divide by the factor and flip y so they sit on the image.
# Each ring of each part becomes rows with group (part) and subgroup (ring,
# so holes are cut out).
gj <- jsonlite::fromJSON(geojson_file, simplifyVector = FALSE)
skipped <- 0
rois <- do.call(rbind, lapply(gj$features, function(f) {
    id <- f$properties$name
    if (is.null(id)) id <- f$properties$classification$name
    g <- f$geometry
    parts <- switch(
        g$type,
        Polygon = list(g$coordinates),
        MultiPolygon = g$coordinates,
        NULL
    )
    if (is.null(id) || is.null(parts)) {
        skipped <<- skipped + 1
        return(NULL)
    }
    do.call(rbind, lapply(seq_along(parts), function(p) {
        do.call(rbind, lapply(seq_along(parts[[p]]), function(r) {
            m <- matrix(unlist(parts[[p]][[r]]), ncol = 2, byrow = TRUE)
            data.frame(
                id = id,
                grp = paste(id, p),
                ring = r,
                x = m[, 1] / FX,
                y = IMG_H - m[, 2] / FY
            )
        }))
    }))
}))
roi_ids <- unique(rois$id)
n_holes <- sum(tapply(rois$ring, rois$grp, max) > 1)

# Feature table: ROIs as rows, ROI ID in the first column.
t0 <- now()
features <- read.csv(table_file, check.names = FALSE)
names(features)[1] <- "id"
feature_names <- names(features)[-1][vapply(features[-1], is.numeric, logical(1))]
startup_log <- c(
    startup_log,
    sprintf(
        "Table: %d rows x %s features, read in %.2f s. %.1f%% of values missing.",
        nrow(features),
        format(length(feature_names), big.mark = ","),
        now() - t0,
        100 * mean(is.na(features[feature_names]))
    ),
    sprintf(
        paste(
            "ROIs: %d (%d with a hole); %d with a table row; ROIs without a row: %s;",
            "table rows without an ROI: %s; shapes skipped (no ID or not a polygon): %d."
        ),
        length(roi_ids),
        n_holes,
        sum(roi_ids %in% features$id),
        paste(setdiff(roi_ids, features$id), collapse = ", "),
        if (length(setdiff(features$id, roi_ids))) {
            paste(setdiff(features$id, roi_ids), collapse = ", ")
        } else {
            "none"
        },
        skipped
    )
)

# Smaller copy: keep every k-th pixel (fast, no smoothing).
shrink <- function(img, width) {
    h <- dim(img)[1]
    w <- dim(img)[2]
    if (width >= w) {
        return(img)
    } # asked for full size or more: use the original
    height <- round(width * h / w)
    keep_r <- round(seq(1, h, length.out = height))
    keep_c <- round(seq(1, w, length.out = width))
    lin <- rep((keep_r - 1) * w, each = width) + rep(keep_c, times = height)
    structure(
        img[lin],
        dim = c(height, width),
        class = "nativeRaster",
        channels = 4L
    )
}

img_export <- shrink(img_full, round(FIG_W_MM / 25.4 * 300)) # ~2,126 px = enough for 180 mm at 300 dpi

# ---- THE figure: one function, used for the screen AND for the files ---------
# `img` is the picture to put under the ROIs. It is placed by coordinates
# (0 to the image size), so its position does not depend on what is inside it.
# That is why a 1-pixel stand-in lands in exactly the same place as the real
# image. `interpolate` only changes how the pixels are smoothed, not the layout.

make_plot <- function(img, feature, interpolate = FALSE) {
    d <- rois
    d$value <- features[[feature]][match(d$id, features$id)]
    d$tip <- sprintf("%s<br/>%s = %.2f", d$id, feature, d$value)
    ggplot(d, aes(x, y, group = grp, subgroup = ring)) +
        annotation_custom(
            grid::rasterGrob(
                img,
                interpolate = interpolate,
                width = grid::unit(1, "npc"), # fill the whole
                height = grid::unit(1, "npc")
            ), # area, always
            xmin = 0,
            xmax = IMG_W,
            ymin = 0,
            ymax = IMG_H
        ) +
        geom_polygon_interactive(
            aes(fill = value, tooltip = tip, data_id = id),
            colour = "white",
            linewidth = 0.3,
            alpha = 0.85
        ) +
        scale_fill_viridis_c(
            name = feature,
            guide = guide_colourbar(nbin = 300),
            na.value = "grey60"
        ) +
        coord_fixed(xlim = c(0, IMG_W), ylim = c(0, IMG_H), expand = FALSE) +
        theme_void() +
        theme(legend.position = "right")
}

# ---- image by link ------------------------------------------------------------

# The 1-pixel stand-in (one dark pixel).
STAND_IN <- structure(
    as.integer(255 * 16777216 - 2^32),
    dim = c(1L, 1L),
    class = "nativeRaster",
    channels = 4L
)

# How the stand-in looks inside ggiraph's drawing. Worked out once here, by
# drawing only the stand-in, so we can find it later and swap in the link.
# (interpolate = TRUE keeps it 1 pixel; with FALSE ggiraph enlarges tiny images.)
stand_in_data <- local({
    f <- tempfile(fileext = ".svg")
    ggiraph::dsvg(file = f, width = 1, height = 1)
    grid::grid.draw(grid::rasterGrob(STAND_IN, interpolate = TRUE))
    dev.off()
    svg <- paste(readLines(f, warn = FALSE), collapse = "\n")
    unlink(f)
    regmatches(svg, regexpr("data:image/png;base64,[A-Za-z0-9+/=]+", svg))
})

# Put the link where the stand-in is. Also adds "pixelated", which is what
# ggiraph writes for the real image (interpolate = FALSE), so it looks the same.
# (Some ggiraph versions write "..." and some '...', so both are tried.)
use_link <- function(svg, url) {
    url <- gsub("&", "&amp;", url, fixed = TRUE) # "&" must be written as &amp; in SVG
    for (q in c('"', "'")) {
        old <- paste0("xlink:href=", q, stand_in_data, q)
        if (grepl(old, svg, fixed = TRUE)) {
            new <- paste0(
                "image-rendering=",
                q,
                "pixelated",
                q,
                " xlink:href=",
                q,
                url,
                q
            )
            return(sub(old, new, svg, fixed = TRUE))
        }
    }
    warning("Stand-in not found in the drawing; image will be missing.")
    svg
}

make_girafe <- function(gg, ...) {
    girafe(
        ggobj = gg,
        width_svg = FIG_W_MM / 25.4,
        height_svg = FIG_H_MM / 25.4, # same size as the file
        options = list(
            opts_zoom(min = 1, max = 20),
            opts_tooltip(
                css = "background:white;padding:4px;border-radius:3px;font-size:12px;"
            ),
            opts_hover(css = "stroke:yellow;stroke-width:2px;"),
            opts_sizing(rescale = TRUE)
        ),
        ...
    )
}

# Check: is the "link" drawing the same as the "image inside" drawing, apart
# from the image itself? Both are made with a fixed ID so they can be compared.
same_drawing_check <- function(img, feature) {
    inside <- make_girafe(make_plot(img, feature), canvas_id = "check")$x$html
    link <- make_girafe(
        make_plot(STAND_IN, feature, interpolate = TRUE),
        canvas_id = "check"
    )$x$html
    link <- use_link(link, "IMAGE")
    # the tissue image is the only very long picture in the drawing
    inside <- sub(
        "xlink:href=(['\"])data:image/png;base64,[A-Za-z0-9+/=]{20000,}\\1",
        "xlink:href=\\1IMAGE\\1",
        inside,
        perl = TRUE
    )
    identical(inside, link)
}
t0 <- now()
check_ok <- same_drawing_check(shrink(img_full, 1000), feature_names[1])
startup_log <- c(
    sprintf(
        paste(
            "Check (ggiraph %s): the 'by link' drawing is identical to the",
            "'image inside' drawing, apart from the image itself: %s (%.1f s)"
        ),
        packageVersion("ggiraph"),
        if (check_ok) "YES" else "NO - something differs",
        now() - t0
    ),
    startup_log
)
message(paste(rev(startup_log), collapse = "\n"))

# ---- browser-side timing (small JavaScript) ----------------------------------
# Measures, in the browser: "setting changed" -> "map is on screen, including
# the image". Results are sent back to R and shown in the log.

js <- "
let tMap = performance.now();
$(document).on('shiny:inputchanged', function(e) {
  if (['feature', 'screen_px', 'image_mode'].includes(e.name)) tMap = performance.now();
});
// Wait until every picture in the map is downloaded and ready to draw.
function imagesReady(el) {
  const imgs = Array.from(el.querySelectorAll('svg image'));
  return Promise.all(imgs.map(function(im) {
    const src = im.getAttribute('xlink:href') || im.getAttribute('href');
    const probe = new Image(); probe.src = src;          // uses the same browser cache
    return probe.decode().catch(function() {});
  }));
}
$(document).on('shiny:value', function(e) {
  if (e.name === 'map' && tMap !== null) {
    const start = tMap; tMap = null;
    setTimeout(function() {
      imagesReady(document.getElementById('map')).then(function() {
        requestAnimationFrame(function() {
          Shiny.setInputValue('client_ms', performance.now() - start, {priority: 'event'});
        });
      });
    }, 0);
  }
});
"

# ---- user interface ----------------------------------------------------------

ui <- fluidPage(
    tags$script(HTML(js)),
    titlePanel("Real-data test: one ggplot on screen (ggiraph) and in a file"),
    sidebarLayout(
        sidebarPanel(
            width = 4,
            selectizeInput("feature", "Feature", choices = NULL),
            selectInput(
                "screen_px",
                "Screen image size (width)",
                choices = SCREEN_PX_CHOICES,
                selected = SCREEN_PX_DEFAULT
            ),
            helpText(
                sprintf(
                    "The image file is %s px wide; a bigger screen size than that",
                    format(IMG_W, big.mark = ",")
                ),
                "adds nothing. Only changes the screen, not the downloaded file."
            ),
            radioButtons(
                "image_mode",
                "How the image reaches the browser",
                c(
                    "By link, sent once" = "link",
                    "Inside the figure, every time" = "inline"
                )
            ),
            radioButtons(
                "export_img",
                "Image used in the downloaded file",
                setNames(
                    c("full", "dpi"),
                    c(
                        sprintf(
                            "Whole image file (%s px)",
                            format(IMG_W, big.mark = ",")
                        ),
                        "Smaller copy, enough for 300 dpi (~2,100 px)"
                    )
                )
            ),
            downloadButton("png", "PNG (300 dpi)"),
            downloadButton("pdf", "PDF"),
            hr(),
            strong("Log (newest at the top)"),
            verbatimTextOutput("log")
        ),
        mainPanel(
            width = 8,
            p(
                "Hover an ROI for its ID and value (grey = no table row or missing value).",
                "Scroll to zoom, drag to pan. Check that the ROIs sit on the tissue",
                "and how sharp the image stays when zoomed in."
            ),
            girafeOutput("map", height = "720px")
        )
    ),
    tags$style(
        "#log { white-space: pre-wrap; font-size: 11px; max-height: 420px; overflow-y: auto; }"
    )
)

# ---- server ------------------------------------------------------------------

server <- function(input, output, session) {
    log <- reactiveVal(rev(startup_log))
    add_log <- function(msg) {
        log(c(paste(format(Sys.time(), "%H:%M:%S"), msg), isolate(log())))
    }
    output$log <- renderText(paste(log(), collapse = "\n\n"))

    # thousands of names: let the server send them on demand (faster than all at once)
    updateSelectizeInput(
        session,
        "feature",
        choices = feature_names,
        selected = feature_names[1],
        server = TRUE
    )

    # The screen copy of the image. Made again only when the size setting changes
    # (not when the feature changes).
    img_screen <- reactive({
        px <- as.numeric(input$screen_px)
        t0 <- now()
        img <- shrink(img_full, px)
        add_log(sprintf(
            "Screen image: made a %s px wide copy in %.2f s.",
            format(dim(img)[2], big.mark = ","),
            now() - t0
        ))
        img
    })

    # The screen copy saved once as a PNG file, with a link only this session
    # can use. Made again only when the size setting changes.
    # A new link each time, so the browser never shows an old copy.
    img_link <- reactive({
        img <- img_screen()
        t0 <- now()
        bytes <- png::writePNG(img)
        url <- session$registerDataObj(
            name = "screen_image",
            data = bytes,
            filterFunc = function(data, req) {
                httpResponse(
                    200L,
                    "image/png",
                    data,
                    headers = list("Cache-Control" = "private, max-age=86400")
                )
            }
        )
        add_log(sprintf(
            "Screen image file: saved as PNG (%.1f MB) in %.2f s. Sent to the browser once.",
            length(bytes) / 1e6,
            now() - t0
        ))
        url
    })

    # 1-2. The map on screen
    output$map <- renderGirafe({
        req(input$feature, input$screen_px, input$image_mode)
        if (input$image_mode == "link") {
            url <- img_link() # ready before the timer starts
            gc(reset = TRUE)
            t0 <- now()
            g <- make_girafe(make_plot(
                STAND_IN,
                input$feature,
                interpolate = TRUE
            ))
            g$x$html <- use_link(g$x$html, url)
            how <- "image by link"
        } else {
            img <- img_screen()
            gc(reset = TRUE)
            t0 <- now()
            g <- make_girafe(make_plot(img, input$feature))
            how <- sprintf(
                "%s px image inside",
                format(dim(img)[2], big.mark = ",")
            )
        }
        svg_mb <- nchar(g$x$html, type = "bytes") / 1e6
        add_log(sprintf(
            "Screen (%s): R drew '%s' in %.2f s (sends %.2f MB to the browser). %s",
            how,
            input$feature,
            now() - t0,
            svg_mb,
            mem_text()
        ))
        g
    })

    observeEvent(
        input$client_ms,
        add_log(sprintf(
            "Browser: from change to map on screen took %.2f s (R drawing + sending + browser drawing).",
            input$client_ms / 1000
        ))
    )

    # 3. Downloads - the SAME make_plot(), with the real image
    save_figure <- function(file, device, label) {
        img <- if (input$export_img == "full") img_full else img_export
        gc(reset = TRUE)
        t0 <- now()
        ggsave(
            file,
            make_plot(img, input$feature),
            device = device,
            width = FIG_W_MM,
            height = FIG_H_MM,
            units = "mm",
            dpi = 300,
            bg = "white"
        )
        add_log(sprintf(
            "Export %s (%s image): %.1f s, file %.1f MB. %s",
            label,
            input$export_img,
            now() - t0,
            file.size(file) / 1e6,
            mem_text()
        ))
    }
    output$png <- downloadHandler(
        filename = function() paste0(input$feature, ".png"),
        content = function(file) save_figure(file, ragg::agg_png, "PNG")
    )
    output$pdf <- downloadHandler(
        filename = function() paste0(input$feature, ".pdf"),
        content = function(file) save_figure(file, cairo_pdf, "PDF")
    )
}

shinyApp(ui, server)
