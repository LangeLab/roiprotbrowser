#' Palettes for number features
#'
#' Each palette is a set of colors from low to high values; the figure
#' blends them into a smooth range. The viridis palettes are readable with
#' color blindness and in grayscale. The ColorBrewer palettes include
#' sequential ones (one color getting darker) and diverging ones (two
#' colors meeting in the middle, e.g. for fold changes).
#'
#' @return Named list of color vectors.
#' @noRd
number_palettes <- function() {
  viridis <- c(
    viridis = "D", magma = "A", inferno = "B", plasma = "C", cividis = "E",
    rocket = "F", mako = "G", turbo = "H"
  )
  sequential <- c("Blues", "Greens", "Reds", "Purples", "Greys", "YlOrRd", "YlGnBu")
  diverging <- c("RdBu", "RdYlBu", "PuOr", "BrBG", "Spectral")
  c(
    lapply(viridis, function(option) viridisLite::viridis(256, option = option)),
    sapply(sequential, function(name) RColorBrewer::brewer.pal(9, name), simplify = FALSE),
    sapply(diverging, function(name) RColorBrewer::brewer.pal(11, name), simplify = FALSE)
  )
}

#' Palettes for category features
#'
#' Each palette is a list of distinct colors, one per category. "Hues"
#' has as many colors as there are categories (evenly spaced around the
#' color wheel, as ggplot2 does by default); the others have a fixed
#' number and repeat when there are more categories.
#'
#' @return Named list: a color vector, or for "Hues" a function of the
#'   number of colors.
#' @noRd
category_palettes <- function() {
  brewer <- c(Set1 = 9, Set2 = 8, Dark2 = 8, Paired = 12, Set3 = 12)
  c(
    # Okabe and Ito's colors for color blindness, without black and grey
    # (black is hard to see on dark images, grey looks like a missing value)
    list("Okabe-Ito" = c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7")),
    mapply(RColorBrewer::brewer.pal, brewer, names(brewer), SIMPLIFY = FALSE),
    list(Hues = function(n) grDevices::hcl(h = seq(15, 375, length.out = n + 1)[seq_len(n)], c = 100, l = 65))
  )
}

#' The colors of a category palette for some categories
#'
#' @param palette Palette name, from `category_palettes()`.
#' @param n Number of categories.
#' @return `n` colors; they repeat if the palette has fewer.
#' @noRd
category_colors <- function(palette, n) {
  colors <- category_palettes()[[palette]]
  if (is.function(colors)) return(colors(n))
  rep_len(colors, n)
}

#' The marker's shapes
#'
#' R's filled plot symbols (`pch`), drawn in one color; R has no filled
#' star. `width` is the symbol's width as a share of its font size, so
#' every shape is drawn as wide as `style$marker_size_pt` says.
#'
#' @return A named list: `pch` and `width` per shape.
#' @noRd
marker_shapes <- function() {
  list(
    dot = list(pch = 16, width = 0.75),
    square = list(pch = 15, width = 0.75),
    triangle = list(pch = 17, width = 1.01),
    diamond = list(pch = 18, width = 0.75)
  )
}

#' The number palettes for a drop-down, in groups
#'
#' @return A named list of palette names, one entry per group, covering
#'   `number_palettes()` in the same order.
#' @noRd
number_palette_choices <- function() {
  palettes <- names(number_palettes())
  list(
    "Color-blind friendly" = palettes[1:8],
    "One color, light to dark" = palettes[9:15],
    "Two colors meeting in the middle" = palettes[16:20]
  )
}
