# =============================================================================
# THROWAWAY - real-data test.
# Measures time and PEAK memory of reading one image into R's compact format
# (nativeRaster: 4 bytes per pixel), with one reader at a time.
#
# Run from the package folder, one reader per run, so each peak is separate.
# /usr/bin/time -l prints "maximum resident set size" (the peak, in bytes):
#
#   /usr/bin/time -l Rscript dev/measure_image_read.R --reader png    local-data/<image>.png
#   /usr/bin/time -l Rscript dev/measure_image_read.R --reader magick local-data/<image>.png
#   /usr/bin/time -l Rscript dev/measure_image_read.R --reader none   local-data/<image>.png
#
# Help: Rscript dev/measure_image_read.R --help
# Packages: argparse (needs Python 3), png, magick
# =============================================================================

parser <- argparse::ArgumentParser(
  prog = "Rscript dev/measure_image_read.R",
  description = paste(
    "Read one image into R's compact format (nativeRaster, 4 bytes per pixel)",
    "and print the time it took. Run it under '/usr/bin/time -l' to see the",
    "peak memory ('maximum resident set size'). Use one reader per run."
  ),
  epilog = paste(
    "Example: /usr/bin/time -l Rscript dev/measure_image_read.R",
    "--reader magick local-data/image.png"
  )
)
parser$add_argument(
  "image",
  help = "path to the image file (PNG for --reader png; PNG, JPEG or TIFF for magick)"
)
parser$add_argument(
  "--reader",
  choices = c("png", "magick", "none"),
  default = "png",
  help = paste(
    "how to read the image: 'png' (png::readPNG), 'magick' (the reader the",
    "app plans to use), or 'none' (load R and packages only, read nothing;",
    "subtract its peak to get what the reading itself needs).",
    "Default: %(default)s"
  )
)
args <- parser$parse_args()
reader <- args$reader
path <- args$image
if (!file.exists(path)) stop("Image file not found: ", path)

suppressPackageStartupMessages({
  library(png)
  library(magick)
})

t0 <- proc.time()[["elapsed"]]

img <- switch(
  reader,
  none = NULL,

  # png: decodes straight into a nativeRaster.
  png = png::readPNG(path, native = TRUE),

  # magick (reads PNG, JPEG, TIFF): decode, then turn the RGBA bytes into a
  # nativeRaster. The bytes are already in nativeRaster order (R, G, B, A per
  # pixel, row by row), so readBin packs each 4 bytes into one integer.
  magick = {
    m <- magick::image_read(path)
    bytes <- magick::image_data(m, channels = "rgba") # raw: 4 x width x height
    w <- dim(bytes)[2]
    h <- dim(bytes)[3]
    rm(m)
    nr <- readBin(as.vector(bytes), "integer", n = w * h, size = 4, endian = "little")
    rm(bytes)
    structure(nr, dim = c(h, w), class = "nativeRaster", channels = 4L)
  }
)

secs <- proc.time()[["elapsed"]] - t0
if (!is.null(img)) {
  cat(sprintf(
    "%s: %d x %d px (%.1f million) read in %.2f s; the result takes %.0f MB in R\n",
    reader, dim(img)[2], dim(img)[1], prod(dim(img)) / 1e6, secs,
    as.numeric(object.size(img)) / 1e6
  ))
} else {
  cat("none: baseline (R + packages only)\n")
}
