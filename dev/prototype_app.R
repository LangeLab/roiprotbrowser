# =============================================================================
# REFERENCE ONLY - NOT PART OF THE APP.
# Throwaway prototype from Oct 28, 2026. Kept to
# look up how the image-by-link idea was tested. Do not build on this file;
# the real app lives in R/. Not checked by R CMD check (dev/ is ignored).
# =============================================================================

# =============================================================================
# Throwaway prototype — ONE ggplot shown on screen (ggiraph) and saved to file
# (ggsave). Made-up data only.
#
# Packages: install.packages(c("shiny", "ggplot2", "ggiraph", "ragg", "png"))
# Run:      shiny::runApp()        (from the folder that holds this file)
#
# NEW in this version: "How the image reaches the browser".
#   - "By link, sent once" (new): the screen image is saved once as a PNG file
#     and the browser gets a link to it. On a feature change, R draws the SAME
#     ggplot, but with a 1-pixel stand-in where the image goes, then swaps the
#     stand-in for the link. The browser already has the file, so only the
#     small drawing (ROIs, legend) is sent again.
#   - "Inside the figure, every time" (old): as before, the whole image is
#     packed into the figure and sent on every change.
# The downloaded file is made exactly as before, from the real image.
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
        sum(g[, 6]),
        fmt(rss),
        fmt(rss_peak)
    )
}

# ---- made-up data ------------------------------------------------------------

# A fake 3-colour "fluorescence" image, stored as a nativeRaster.
# Why nativeRaster: 1 number (4 bytes) per pixel, so 9,700 x 9,700 px = ~376 MB.
# A normal R colour matrix (text like "#1A2B3C") would need several GB.
make_image <- function(n = 9700, f = 4) {
    m <- n / f # build blobs at 1/4 size first (fast)
    blur <- function(x, k) {
        w <- rep(1 / k, k)
        x <- matrix(stats::filter(x, w, circular = TRUE), m) # blur down columns
        t(matrix(stats::filter(t(x), w, circular = TRUE), m)) # blur along rows
    }
    channel <- function(k, power) {
        x <- blur(blur(matrix(runif(m * m), m), k), k)
        x <- (x - min(x)) / (max(x) - min(x))
        x^power # mostly dark, some bright spots
    }
    red <- channel(k = 41, power = 4)
    green <- channel(k = 25, power = 3)
    blue <- channel(k = 7, power = 6) # small "nuclei"-like dots

    idx <- rep(seq_len(m), each = f) # which small-image pixel each big pixel uses
    out <- integer(n * n)
    for (start in seq(1, n, by = 500)) {
        # fill 500 rows at a time to save memory
        rows <- start:min(n, start + 499)
        k <- length(rows) * n
        px <- function(ch) {
            round(pmin(
                255,
                as.vector(t(ch[idx[rows], idx])) * 230 + runif(k, 0, 25)
            ))
        }
        # pack red, green, blue, alpha (=255) into one integer per pixel
        out[(start - 1) * n + seq_len(k)] <-
            as.integer(
                px(red) +
                    px(green) * 256 +
                    px(blue) * 65536 +
                    255 * 16777216 -
                    2^32
            )
    }
    structure(out, dim = c(n, n), class = "nativeRaster", channels = 4L)
}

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

set.seed(1)
N <- 9700 # image size in pixels
startup_log <- character()
t0 <- now()
img_full <- make_image(N)
t_img <- now() - t0
img_export <- shrink(img_full, round(FIG_W_MM / 25.4 * 300)) # ~2,126 px = enough for 180 mm at 300 dpi

# 25 circles = ROIs. Coordinates are in full-image pixels (y = 0 at the bottom).
centres <- data.frame(
    id = sprintf("ROI_%02d", 1:25),
    x = runif(25, 800, N - 800),
    y = runif(25, 800, N - 800),
    r = runif(25, 250, 450)
)
angle <- seq(0, 2 * pi, length.out = 61)[-61]
rois <- do.call(
    rbind,
    lapply(seq_len(nrow(centres)), function(i) {
        data.frame(
            id = centres$id[i],
            x = centres$x[i] + centres$r[i] * cos(angle),
            y = centres$y[i] + centres$r[i] * sin(angle)
        )
    })
)

# Feature table: 25 rows (ROIs) x 3,400 columns (made-up protein values).
feature_names <- sprintf("Protein_%04d", 1:3400)
features <- as.data.frame(matrix(
    rnorm(25 * 3400, mean = 20, sd = 2),
    nrow = 25,
    dimnames = list(NULL, feature_names)
))
features$id <- centres$id

startup_log <- c(sprintf(
    "Startup: made the %s x %s px image in %.1f s. %s",
    format(N, big.mark = ","),
    format(N, big.mark = ","),
    t_img,
    mem_text()
))

# ---- THE figure: one function, used for the screen AND for the files ---------
# `img` is the picture to put under the ROIs. It is placed by coordinates
# (0 to N), so its position does not depend on what is inside it. That is
# why a 1-pixel stand-in lands in exactly the same place as the real image.
# `interpolate` only changes how the pixels are smoothed, not the layout.

make_plot <- function(img, feature, interpolate = FALSE) {
    d <- rois
    d$value <- features[[feature]][match(d$id, features$id)]
    d$tip <- sprintf("%s<br/>%s = %.2f", d$id, feature, d$value)
    ggplot(d, aes(x, y, group = id)) +
        annotation_custom(
            grid::rasterGrob(
                img,
                interpolate = interpolate,
                width = grid::unit(1, "npc"), # fill the whole
                height = grid::unit(1, "npc")
            ), # area, always
            xmin = 0,
            xmax = N,
            ymin = 0,
            ymax = N
        ) +
        geom_polygon_interactive(
            aes(fill = value, tooltip = tip, data_id = id),
            colour = "white",
            linewidth = 0.3,
            alpha = 0.85
        ) +
        scale_fill_viridis_c(
            name = feature,
            guide = guide_colourbar(nbin = 300)
        ) +
        coord_fixed(xlim = c(0, N), ylim = c(0, N), expand = FALSE) +
        theme_void() +
        theme(legend.position = "right")
}

# ---- NEW: image by link -------------------------------------------------------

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
            "Check: the 'by link' drawing is identical to the 'image inside'",
            "drawing, apart from the image itself: %s (%.1f s)"
        ),
        if (check_ok) "YES" else "NO - something differs",
        now() - t0
    ),
    startup_log
)

# ---- browser-side timing (small JavaScript) ----------------------------------
# Measures, in the browser: "setting changed" -> "map is on screen, including
# the image". Results are sent back to R and shown in the log.

js <- "
let tMap = performance.now(), tUp = null;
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
$(document).on('change', '#upload', function() { tUp = performance.now(); });
$(document).on('shiny:connected', function() {
  Shiny.addCustomMessageHandler('upload_done', function(x) {
    if (tUp !== null) Shiny.setInputValue('upload_ms', performance.now() - tUp, {priority: 'event'});
    tUp = null;
  });
});
"

# ---- user interface ----------------------------------------------------------

ui <- fluidPage(
    tags$script(HTML(js)),
    titlePanel(
        "Prototype: one ggplot on screen (ggiraph) and in a file (ggsave)"
    ),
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
                "Bigger = sharper when you zoom in, but slower to show.",
                "Only changes the screen, not the downloaded file."
            ),
            radioButtons(
                "image_mode",
                "How the image reaches the browser",
                c(
                    "By link, sent once (new)" = "link",
                    "Inside the figure, every time (old)" = "inline"
                )
            ),
            radioButtons(
                "export_img",
                "Image used in the downloaded file",
                c(
                    "Full image (9,700 px)" = "full",
                    "Smaller copy, enough for 300 dpi (~2,100 px)" = "dpi"
                )
            ),
            downloadButton("png", "PNG (300 dpi)"),
            downloadButton("pdf", "PDF"),
            hr(),
            fileInput("upload", "Test upload (max 500 MB)"),
            hr(),
            strong("Log (newest at the top)"),
            verbatimTextOutput("log")
        ),
        mainPanel(
            width = 8,
            p(
                "Hover a circle for its ID and value. Scroll to zoom, drag to pan (use the toolbar if needed).",
                "If the image looks blocky when zoomed in, pick a bigger screen image size."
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

    # 3,400 names: let the server send them on demand (faster than all at once)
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

    # NEW: the screen copy saved once as a PNG file, with a link only this
    # session can use. Made again only when the size setting changes.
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

    # 3. Downloads — the SAME make_plot(), with the real image (as before)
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
        content = function(file) save_figure(file, "pdf", "PDF")
    )

    # 4. Upload test: only report the size
    observeEvent(input$upload, {
        add_log(sprintf(
            "Upload received by R: %s, %.1f MB. %s",
            input$upload$name,
            input$upload$size / 1e6,
            mem_text()
        ))
        session$sendCustomMessage("upload_done", TRUE)
    })
    observeEvent(
        input$upload_ms,
        add_log(sprintf(
            "Browser: upload took %.1f s from choosing the file to R having it.",
            input$upload_ms / 1000
        ))
    )
}

shinyApp(ui, server)
