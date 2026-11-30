#' Draw the figure
#'
#' Draws the image with the ROIs colored by one feature, as one ggplot,
#' and optionally a marker inside each ROI colored by a second feature
#' (`view$marker_feature`, see [figure_settings()]). The screen and every
#' exported file use this same function, so they match. The ROIs and their
#' markers carry a tooltip (ROI ID and values) and the ROI's ID, so the
#' app can show them on hover.
#'
#' The figure is designed at its print size (`style$width_mm` and
#' `style$height_mm`): fonts and lines are in points. Save it at that size,
#' e.g. `ggplot2::ggsave("figure.png", fig, width = 180, height = 150,
#' units = "mm", dpi = 300)`.
#'
#' While the image scale is not known (`dataset$needs` includes "scale"),
#' only the image is drawn: the ROIs could be in the wrong place.
#'
#' @param dataset A dataset from [build_dataset()].
#' @param settings Settings from [figure_settings()].
#' @param image The image part, made once and stored (see
#'   `figure_image()`); `NULL` makes it now, with enough pixels for the
#'   figure width at 300 dpi.
#'
#' @return A ggplot.
#' @export
#' @importFrom ggplot2 .data
#' @importFrom ggrepel geom_text_repel
#' @examples
#' \dontrun{
#' dataset <- build_dataset("image.png", "rois.geojson", "project.qpproj", "features.csv")
#' make_figure(dataset, figure_settings(view = list(feature = "Gls")))
#' }
make_figure <- function(dataset, settings = figure_settings(), image = NULL) {
  settings <- check_figure_settings(settings)
  style <- settings$style
  feature <- settings$view$feature
  for (f in c(feature, settings$view$marker_feature)) {
    if (!is.na(f) && !f %in% names(dataset$features)) stop_problem(text_feature_unknown(f))
  }
  area <- crop_area(dataset, settings$view$crop)
  if (is.null(image)) image <- figure_image(dataset, settings, width_px = round(style$width_mm / 25.4 * 300))
  if (!identical(image$area, area) || image$invert != style$invert || image$grayscale != style$grayscale) {
    stop(text_image_does_not_fit(), call. = FALSE)
  }

  plot <- ggplot2::ggplot() + image_layer(image, style$image_opacity)
  if (!"scale" %in% dataset$needs) {
    plot <- plot +
      roi_layers(dataset, settings) +
      marker_layers(dataset, settings) +
      label_layer(dataset, settings, area) +
      scale_bar_layers(dataset, style, area)
  }
  plot +
    ggplot2::coord_sf(
      xlim = c(area$x_min, area$x_max), ylim = c(area$y_min, area$y_max), expand = FALSE, datum = NA
    ) +
    figure_theme(style)
}

#' A figure height that fits the image's shape
#'
#' The image keeps its shape, so a figure that is too high or too wide
#' has empty space around it (e.g. after a tall crop). This works out the
#' height at which the image fills the figure's width, for the current
#' width, legend and fonts (see `figure_layout_mm()`). If the legend is
#' taller than the image, the height fits the legend.
#'
#' @inheritParams make_figure
#' @return The height in mm, rounded to whole mm, within the allowed
#'   figure heights.
#' @noRd
fit_height_mm <- function(dataset, settings) {
  settings <- check_figure_settings(settings)
  layout <- figure_layout_mm(dataset, settings)
  area <- crop_area(dataset, settings$view$crop)
  image_width <- settings$style$width_mm - layout$fixed_width
  image_height <- image_width * (area$y_max - area$y_min) / (area$x_max - area$x_min)
  min(max(round(max(image_height, layout$legend_height) + layout$fixed_height), 10), 1000)
}

#' A figure width that fits the image's shape
#'
#' The other way round from `fit_height_mm()`: the width at which the
#' image fills the figure's height, for the current height, legend and
#' fonts. With the ratio locked and a typed height, the width follows.
#'
#' @inheritParams make_figure
#' @return The width in mm, rounded to whole mm, within the allowed
#'   figure widths.
#' @noRd
fit_width_mm <- function(dataset, settings) {
  settings <- check_figure_settings(settings)
  layout <- figure_layout_mm(dataset, settings)
  area <- crop_area(dataset, settings$view$crop)
  image_height <- settings$style$height_mm - layout$fixed_height
  image_width <- image_height * (area$x_max - area$x_min) / (area$y_max - area$y_min)
  min(max(round(image_width + layout$fixed_width), 10), 1000)
}

#' The size of the image in the figure
#'
#' The image keeps its shape and fills the room the margins and the
#' legend leave, in width or in height (see `figure_layout_mm()`).
#'
#' @inheritParams make_figure
#' @return `list(width, height)` in mm.
#' @noRd
image_box_mm <- function(dataset, settings) {
  settings <- check_figure_settings(settings)
  layout <- figure_layout_mm(dataset, settings)
  area <- crop_area(dataset, settings$view$crop)
  shape <- (area$y_max - area$y_min) / (area$x_max - area$x_min)
  room_width <- settings$style$width_mm - layout$fixed_width
  room_height <- settings$style$height_mm - layout$fixed_height
  width <- max(min(room_width, room_height / shape), 0)
  list(width = width, height = width * shape)
}

#' The fixed parts of the figure's layout
#'
#' Measures the figure's parts (margins, legend) with the same drawing
#' tool as the screen, so they are counted exactly; ragg, svglite and
#' cairo use the same fonts and give the same sizes.
#'
#' @inheritParams make_figure
#' @return A list, in mm: `fixed_width` and `fixed_height` (everything
#'   but the image), `legend_height`.
#' @noRd
figure_layout_mm <- function(dataset, settings) {
  style <- settings$style
  # the layout does not depend on the image's pixels, so a stand-in is enough
  area <- crop_area(dataset, settings$view$crop)
  image <- list(
    image = stand_in_pixel(), area = area, invert = style$invert, grayscale = style$grayscale, interpolate = TRUE
  )
  plot <- make_figure(dataset, settings, image)

  file <- tempfile(fileext = ".svg")
  ggiraph::dsvg(file, width = style$width_mm / 25.4, height = style$height_mm / 25.4)
  device <- grDevices::dev.cur()
  on.exit({
    grDevices::dev.off(device)
    unlink(file)
  }, add = TRUE)
  layout <- ggplot2::ggplotGrob(plot)
  # the image's own row and column are "null" units, which count as 0 here
  legend <- layout$grobs[layout$layout$name == "guide-box-right"]
  list(
    fixed_width = sum(grid::convertWidth(layout$widths, "mm", valueOnly = TRUE)),
    fixed_height = sum(grid::convertHeight(layout$heights, "mm", valueOnly = TRUE)),
    legend_height = if (length(legend) == 0) 0 else grid::convertHeight(grid::grobHeight(legend[[1]]), "mm", valueOnly = TRUE)
  )
}

#' Messages about the figure
#'
#' Things the figure cannot show well, for the app to show next to it.
#'
#' @inheritParams make_figure
#' @return A messages table (see `new_messages()`).
#' @noRd
figure_messages <- function(dataset, settings) {
  settings <- check_figure_settings(settings)
  messages <- new_messages()
  if ("scale" %in% dataset$needs) return(add_message(messages, "note", text_rois_not_drawn()))
  um_per_px <- dataset$scale$pixel_width_um
  if (settings$style$scale_bar && (is.null(um_per_px) || is.na(um_per_px))) {
    messages <- add_message(messages, "note", text_no_scale_bar())
  }
  feature <- settings$view$feature
  if (!is.na(feature) && feature %in% names(dataset$features)) {
    if (all(is.na(dataset$features[[feature]]))) {
      messages <- add_message(messages, "note", text_feature_no_values(feature, settings$style$hide_missing))
    }
    messages <- colors_repeat_message(messages, dataset, feature, settings$style$category_palette)
  }
  marker <- settings$view$marker_feature
  if (!is.na(marker) && marker %in% names(dataset$features)) {
    if (all(is.na(dataset$features[[marker]][!is.na(dataset$rois$id)]))) {
      messages <- add_message(messages, "note", text_marker_no_values(marker))
    }
    messages <- colors_repeat_message(messages, dataset, marker, settings$style$marker_category_palette)
  }
  messages
}

#' A warning when a category feature has more categories than its palette
#' has colors
#' @noRd
colors_repeat_message <- function(messages, dataset, feature, palette) {
  colors <- category_palettes()[[palette]]
  n <- length(category_levels(dataset$features[[feature]]))
  if (dataset$column_types[[feature]] == "category" && !is.function(colors) && n > length(colors)) {
    messages <- add_message(messages, "warning", text_colors_repeat(feature, n, palette, length(colors)))
  }
  messages
}

# ---- layers ---------------------------------------------------------------------

#' The image, placed by coordinates
#'
#' The image fills the area it shows, whatever its number of pixels, so a
#' 1-pixel stand-in lands exactly where the image would (the screen swaps
#' it for a link to the image, step 4).
#' @noRd
image_layer <- function(image, opacity) {
  ggplot2::annotation_custom(
    grid::rasterGrob(
      set_image_opacity(image$image, opacity),
      interpolate = image$interpolate,
      width = grid::unit(1, "npc"), height = grid::unit(1, "npc")
    ),
    xmin = image$area$x_min, xmax = image$area$x_max,
    ymin = image$area$y_min, ymax = image$area$y_max
  )
}

#' The ROIs, colored by the feature, and their color scale
#' @noRd
roi_layers <- function(dataset, settings) {
  style <- settings$style
  feature <- settings$view$feature
  rois <- dataset$rois
  values <- if (is.na(feature)) rep(NA, nrow(rois)) else dataset$features[[feature]]
  rois$value <- values
  marker <- settings$view$marker_feature
  rois$tooltip <- roi_tooltips(
    rois$id, feature, values, marker, marker_values(dataset, marker), settings$view$unit, settings$view$marker_unit
  )
  no_id <- seq_len(nrow(rois)) %in% dataset$matching$no_id
  rois <- rois[!(no_id & !style$show_no_id) & !hidden_rois(dataset, settings), ]

  outline <- list(
    colour = if (style$outline_width_pt > 0) style$outline_color else NA,
    linewidth = pt_to_linewidth(style$outline_width_pt),
    alpha = style$roi_opacity
  )
  if (is.na(feature)) {
    mapping <- ggplot2::aes(tooltip = .data$tooltip, data_id = .data$id)
    return(do.call(ggiraph::geom_sf_interactive, c(
      list(data = rois, mapping = mapping, fill = style$missing_color, inherit.aes = FALSE), outline
    )))
  }
  mapping <- ggplot2::aes(fill = .data$value, tooltip = .data$tooltip, data_id = .data$id)
  list(
    do.call(ggiraph::geom_sf_interactive, c(list(data = rois, mapping = mapping, inherit.aes = FALSE), outline)),
    fill_scale(dataset, settings, values)
  )
}

#' The ROIs hidden because they have no value
#'
#' With `style$hide_missing` on and a feature chosen, the ROIs with an ID
#' and no value for it. Annotations without an ID are not counted: they
#' follow `style$show_no_id`.
#'
#' @inheritParams make_figure
#' @return `TRUE` or `FALSE` for each row of `dataset$rois`.
#' @noRd
hidden_rois <- function(dataset, settings) {
  feature <- settings$view$feature
  n <- nrow(dataset$rois)
  if (!settings$style$hide_missing || is.na(feature)) return(rep(FALSE, n))
  no_id <- seq_len(n) %in% dataset$matching$no_id
  is.na(dataset$features[[feature]]) & !no_id
}

#' The color scale: a smooth range for numbers, one color per category
#' @noRd
fill_scale <- function(dataset, settings, values) {
  style <- settings$style
  feature <- settings$view$feature
  if (dataset$column_types[[feature]] == "category") {
    levels <- category_levels(values)
    colors <- category_colors(style$category_palette, length(levels))
    names(colors) <- levels
    return(ggplot2::scale_fill_manual(
      name = legend_title(settings, feature), values = colors, breaks = levels, na.value = style$missing_color,
      guide = guide_with_unit(legend_guide("keys", 1, style, title_theme(settings, feature)), settings$view$unit)
    ))
  }
  colors <- number_palettes()[[style$number_palette]]
  if (style$reverse_palette) colors <- rev(colors)
  range <- settings$color_range[[feature]]
  ggplot2::scale_fill_gradientn(
    name = legend_title(settings, feature), colours = colors,
    limits = if (is.null(range)) NULL else c(range$min, range$max),
    oob = squish, na.value = style$missing_color,
    guide = guide_with_unit(legend_guide("bar", 1, style, title_theme(settings, feature)), settings$view$unit)
  )
}

#' A legend's guide, at the legend's size (#44)
#'
#' The color bar is `style$legend_bar_length_mm` long and
#' `style$legend_bar_thickness_mm` thick; a category legend's keys are
#' squares the size of the thickness. Both legends get the same size. A
#' size left `NA` is ggplot2's: a key 1.2 lines high and wide, and a color
#' bar 5 keys long. The sizes are in the guide's own theme, which ggplot2
#' adds after it makes the bar 5 keys long, so they are drawn as given.
#' The bar is vertical, so its length is the key's height (#45 will make
#' it horizontal too).
#'
#' @param kind "bar" (a color bar, for numbers) or "keys" (a key per
#'   category).
#' @param order 1 for the fill's legend, 2 for the marker's (below it).
#' @param style The style settings.
#' @param theme More theme settings for this legend only.
#' @noRd
legend_guide <- function(kind, order, style, theme = ggplot2::theme()) {
  mm <- function(x) if (!is.na(x)) grid::unit(x, "mm")
  thickness <- mm(style$legend_bar_thickness_mm)
  sizes <- if (kind == "bar") {
    list(legend.key.height = mm(style$legend_bar_length_mm), legend.key.width = thickness)
  } else {
    list(legend.key.height = thickness, legend.key.width = thickness)
  }
  theme <- theme + do.call(ggplot2::theme, Filter(Negate(is.null), sizes))
  if (kind == "bar") {
    ggplot2::guide_colourbar(nbin = 300, order = order, theme = theme)
  } else {
    ggplot2::guide_legend(order = order, theme = theme)
  }
}

#' The legend title in italics, for the features listed in
#' `settings$italic_titles` (e.g. genes); an empty theme for the others
#'
#' For the legend's own theme (see `legend_guide()`): only the title's
#' face is set, its font and size come from the figure's theme.
#' @noRd
title_theme <- function(settings, feature) {
  if (!italic_title(settings, feature)) return(ggplot2::theme())
  ggplot2::theme(legend.title = ggplot2::element_text(face = "italic"))
}

#' A legend with the unit under its title (#42)
#'
#' The unit is a subtitle: right below the title, in the title's font and
#' color, at `unit_size_ratio()` of its size, upright also under a title
#' in italics, on screen and in every
#' export. ggplot2 draws a legend title in one size only, so the guide's
#' own `build_title()` is replaced by one that stacks the two (ggplot2's
#' way to extend a guide). The title keeps its margins at the top and
#' sides, the unit takes the bottom one; between them a gap of a quarter of
#' the title's size, so a title's low letters (e.g. "_", "g") do not touch
#' the unit's tall ones. Their sizes are measured here, in
#' cm, so the legend makes room for both: sizes left as `grobWidth()` would
#' count as 0 when the legend is laid out. Without a unit, the guide is
#' returned as it is.
#'
#' @param guide A guide, e.g. from `ggplot2::guide_colourbar()`.
#' @param unit The unit (see `unit_text()`).
#' @noRd
guide_with_unit <- function(guide, unit) {
  unit <- unit_text(unit)
  if (!nzchar(unit)) return(guide)
  ggplot2::ggproto(NULL, guide, build_title = function(label, elements, params) {
    element <- elements$title
    m <- if (is.null(element$margin)) rep(0, 4) else grid::convertUnit(element$margin, "pt", valueOnly = TRUE)
    title <- ggplot2::element_grob(
      element, label = label, margin = ggplot2::margin(m[1], m[2], element$size / 4, m[4]),
      margin_x = TRUE, margin_y = TRUE
    )
    subtitle <- ggplot2::element_grob(
      element, label = unit, size = element$size * unit_size_ratio(), face = "plain",
      margin = ggplot2::margin(0, m[2], m[3], m[4]), margin_x = TRUE, margin_y = TRUE
    )
    width <- function(g) grid::convertWidth(grid::grobWidth(g), "cm", valueOnly = TRUE)
    height <- function(g) grid::convertHeight(grid::grobHeight(g), "cm", valueOnly = TRUE)
    w <- max(width(title), width(subtitle))
    h <- c(height(title), height(subtitle))
    stack <- gtable::gtable_col(
      "guide.title", list(title, subtitle),
      width = grid::unit(w, "cm"), heights = grid::unit(h, "cm")
    )
    # A table of fixed size is drawn centered in the legend's wider cell;
    # place it by the title's own justification (left by default) instead.
    hjust <- if (is.null(element$hjust)) 0 else element$hjust
    stack$vp <- grid::viewport(
      x = hjust, width = grid::unit(w, "cm"), height = grid::unit(sum(h), "cm"),
      just = c(hjust, 0.5)
    )
    stack
  })
}

#' The unit's size, as a share of the legend title's (#42)
#' @noRd
unit_size_ratio <- function() 0.8

#' The marker: a point inside each ROI, colored by a second feature
#'
#' Only ROIs with an ID and a value for the marker feature get one, and
#' not the hidden ones (see `hidden_rois()`). The point is inside the ROI
#' even when it has an odd shape or a hole (`sf::st_point_on_surface()`).
#' The outline is the same shape, a little larger, in the outline color,
#' drawn below it (the fill scale is the ROIs', so the marker is colored
#' by the colour scale). Both carry the ROI's tooltip and ID, so hovering
#' or clicking the marker is like doing it on its ROI.
#' @noRd
marker_layers <- function(dataset, settings) {
  marker <- settings$view$marker_feature
  if (is.na(marker)) return(NULL)
  style <- settings$style
  rois <- dataset$rois
  values <- marker_values(dataset, marker)
  shown <- !is.na(rois$id) & !is.na(values) & !hidden_rois(dataset, settings)
  if (!any(shown)) return(NULL)

  feature <- settings$view$feature
  places <- marker_places(rois[shown, ])
  places$id <- rois$id[shown]
  places$value <- values[shown]
  fill_values <- if (is.na(feature)) rep(NA, sum(shown)) else dataset$features[[feature]][shown]
  places$tooltip <- roi_tooltips(
    places$id, feature, fill_values, marker, places$value, settings$view$unit, settings$view$marker_unit
  )

  shape <- marker_shapes()[[style$marker_shape]]
  size <- function(pt) pt / shape$width / ggplot2::.pt
  outline_color <- style$marker_outline_color
  outline_size <- size(style$marker_size_pt + 2 * marker_outline_pt())
  outline <- if (!is.na(outline_color)) {
    ggiraph::geom_point_interactive(
      data = places, mapping = ggplot2::aes(x = .data$x, y = .data$y, tooltip = .data$tooltip, data_id = .data$id),
      inherit.aes = FALSE, shape = shape$pch, stroke = 0, size = outline_size, colour = outline_color
    )
  }
  list(
    outline,
    ggiraph::geom_point_interactive(
      data = places,
      mapping = ggplot2::aes(
        x = .data$x, y = .data$y, colour = .data$value, tooltip = .data$tooltip, data_id = .data$id
      ),
      inherit.aes = FALSE, shape = shape$pch, stroke = 0, size = size(style$marker_size_pt), show.legend = FALSE
    ),
    # the legend's keys only: no rows, so nothing is drawn on the figure
    # (ggiraph's interactive points ignore `key_glyph`)
    ggplot2::geom_point(
      data = places[0, ], mapping = ggplot2::aes(x = .data$x, y = .data$y, colour = .data$value),
      inherit.aes = FALSE, shape = shape$pch, stroke = 0, size = size(style$marker_size_pt),
      key_glyph = marker_key(outline_color, outline_size)
    ),
    marker_scale(dataset, settings, places$value)
  )
}

#' The marker in a category legend, with its outline
#'
#' The outline is a layer of its own on the figure, which a legend does
#' not show; the legend key draws it below the colored marker.
#' @noRd
marker_key <- function(outline_color, outline_size) {
  function(data, params, size) {
    colored <- ggplot2::draw_key_point(data, params, size)
    if (is.na(outline_color)) return(colored)
    under <- data
    under$colour <- outline_color
    under$size <- outline_size
    grid::grobTree(ggplot2::draw_key_point(under, params, size), colored)
  }
}

#' The marker's outline width on each side, in points
#' @noRd
marker_outline_pt <- function() 0.75

#' The marker feature's values, one per ROI; `NULL` without one
#' @noRd
marker_values <- function(dataset, marker) {
  if (is.na(marker)) NULL else dataset$features[[marker]]
}

#' A point inside each ROI
#'
#' @param rois ROI shapes (an sf table).
#' @return A data frame with `x` and `y`, one row per ROI.
#' @noRd
marker_places <- function(rois) {
  shapes <- sf::st_geometry(rois)
  # GEOS stops on some invalid shapes (e.g. a line that crosses itself)
  points <- tryCatch(sf::st_point_on_surface(shapes), error = function(e) {
    sf::st_point_on_surface(sf::st_make_valid(shapes))
  })
  xy <- sf::st_coordinates(points)
  data.frame(x = unname(xy[, 1]), y = unname(xy[, 2]))
}

#' The marker's color scale, with its own palettes
#'
#' As for the fill (`fill_scale()`), with the feature's own color range
#' and legend title. The "auto" number palette is diverging and centered
#' on 0 when the values are on both sides of 0, unless a color range is
#' set for the feature.
#'
#' @param values The values of the ROIs with a marker.
#' @noRd
marker_scale <- function(dataset, settings, values) {
  style <- settings$style
  marker <- settings$view$marker_feature
  title <- legend_title(settings, marker)
  unit <- settings$view$marker_unit
  if (dataset$column_types[[marker]] == "category") {
    levels <- category_levels(values)
    colors <- category_colors(style$marker_category_palette, length(levels))
    names(colors) <- levels
    # no key background: it would be the image's background color
    guide <- legend_guide(
      "keys", 2, style, title_theme(settings, marker) + ggplot2::theme(legend.key = ggplot2::element_blank())
    )
    return(ggplot2::scale_colour_manual(
      name = title, values = colors, breaks = levels, guide = guide_with_unit(guide, unit)
    ))
  }
  range <- settings$color_range[[marker]]
  limits <- if (!is.null(range) && !all(is.na(unlist(range)))) c(range$min, range$max)
  palette <- style$marker_number_palette
  centered <- palette == "auto" && any(values < 0) && any(values > 0)
  if (palette == "auto") {
    colors <- if (centered) rev(number_palettes()[["RdBu"]]) else number_palettes()[["viridis"]]
    if (centered && is.null(limits)) limits <- c(-1, 1) * max(abs(values))
  } else {
    colors <- number_palettes()[[palette]]
  }
  if (style$marker_reverse_palette) colors <- rev(colors)
  ggplot2::scale_colour_gradientn(
    name = title, colours = colors, limits = limits, oob = squish,
    guide = guide_with_unit(legend_guide("bar", 2, style, title_theme(settings, marker)), unit)
  )
}

#' ROI labels, placed so they do not overlap
#'
#' Each label starts just above its ROI: centred over it, a small gap
#' above its top edge. Labels that would overlap are moved apart, with a
#' line to their ROI when they end up further away; this uses chance, and
#' the seed makes it the same every time (labels that do not overlap are
#' not moved, whatever the seed). Only ROIs with an ID get a label, and
#' only those whose top edge is inside the crop; hidden ROIs (see
#' `hidden_rois()`) get none. ggiraph's interactive
#' labels are drawn by ggrepel, which ggiraph only suggests, so this
#' package imports ggrepel itself.
#' @noRd
label_layer <- function(dataset, settings, area) {
  labels <- settings$labels
  if (labels$show == "none") return(NULL)
  rois <- dataset$rois
  has_id <- !is.na(rois$id)
  text <- label_texts(dataset, settings)

  # the middle of each ROI's top edge
  boxes <- t(vapply(sf::st_geometry(rois)[has_id], function(g) as.numeric(sf::st_bbox(g)), numeric(4)))
  places <- data.frame(id = rois$id[has_id], text = unname(text), x = (boxes[, 1] + boxes[, 3]) / 2, y = boxes[, 4])
  inside <- places$x >= area$x_min & places$x <= area$x_max & places$y >= area$y_min & places$y <= area$y_max
  shown <- !hidden_rois(dataset, settings)[has_id]
  places <- places[inside & shown & places$text != "", ]
  if (nrow(places) == 0) return(NULL)

  ggiraph::geom_text_repel_interactive(
    data = places,
    mapping = ggplot2::aes(x = .data$x, y = .data$y, label = .data$text, data_id = .data$id),
    inherit.aes = FALSE,
    seed = labels$seed,
    nudge_y = label_gap(settings, area),
    min.segment.length = grid::unit(label_gap_mm(labels) + 1, "mm"),
    family = labels$font,
    size = labels$font_size_pt / ggplot2::.pt,
    colour = labels$color,
    segment.colour = labels$color,
    bg.colour = labels$halo_color,
    bg.r = 0.15,
    point.size = NA, # no dot is drawn, so labels may sit on their point
    max.overlaps = Inf # every label is shown, none is dropped
  )
}

#' How far a label starts above its ROI
#'
#' Half the text's height plus a small gap, so the text's bottom edge sits
#' just above the ROI. In mm at print size by `label_gap_mm()`, in image
#' pixels by `label_gap()`; the image's mm per pixel is worked out from
#' the figure size without the legend, which is close enough for a start
#' (labels are then moved apart where needed).
#' @noRd
label_gap <- function(settings, area) {
  style <- settings$style
  margins_mm <- 4
  mm_per_px <- min(
    (style$width_mm - margins_mm) / (area$x_max - area$x_min),
    (style$height_mm - margins_mm) / (area$y_max - area$y_min)
  )
  label_gap_mm(settings$labels) / mm_per_px
}

#' @rdname label_gap
#' @noRd
label_gap_mm <- function(labels) {
  pt_mm <- 25.4 / 72
  labels$font_size_pt * pt_mm / 2 + 0.5
}

#' The text of each label
#'
#' The ROI ID, the value or both, as `labels$show` says ("id" when labels
#' are off, so the app can show a text to edit), or the edited text.
#'
#' @inheritParams make_figure
#' @return A character vector named by ROI ID, one per ROI with an ID, in
#'   the order of `dataset$rois`.
#' @noRd
label_texts <- function(dataset, settings) {
  labels <- settings$labels
  feature <- settings$view$feature
  has_id <- !is.na(dataset$rois$id)
  ids <- dataset$rois$id[has_id]
  values <- if (is.na(feature)) rep(NA, length(ids)) else dataset$features[[feature]][has_id]
  value_text <- format_value(values, digits = 3)
  value_text[is.na(values)] <- ""
  text <- switch(labels$show,
    "none" = ,
    "id" = ids,
    "value" = value_text,
    "id and value" = ifelse(is.na(values), ids, paste0(ids, ": ", value_text))
  )
  edited <- ids %in% names(labels$texts)
  text[edited] <- unlist(labels$texts[ids[edited]], use.names = FALSE)
  names(text) <- ids
  text
}

#' The scale bar, when the pixel size is known
#' @noRd
scale_bar_layers <- function(dataset, style, area) {
  um_per_px <- dataset$scale$pixel_width_um
  if (!style$scale_bar || is.null(um_per_px) || is.na(um_per_px)) return(NULL)
  width <- area$x_max - area$x_min
  height <- area$y_max - area$y_min
  um <- style$scale_bar_um
  if (is.na(um)) um <- nice_length(width * um_per_px / 5)
  length_px <- um / um_per_px
  margin <- 0.05 * min(width, height)
  gap <- 0.3 * margin
  top <- startsWith(style$scale_bar_position, "top")
  x <- if (endsWith(style$scale_bar_position, "right")) area$x_max - margin - length_px else area$x_min + margin
  y <- if (top) area$y_max - margin else area$y_min + margin
  list(
    ggplot2::annotate(
      "segment",
      x = x, xend = x + length_px, y = y, yend = y,
      colour = style$scale_bar_color, linewidth = pt_to_linewidth(2), lineend = "butt"
    ),
    # the text above the bar, or below it at the top of the figure
    ggplot2::annotate(
      "text",
      x = x + length_px / 2, y = if (top) y - gap else y + gap, vjust = if (top) 1 else 0,
      label = scale_bar_text(um), colour = style$scale_bar_color,
      family = style$font, size = style$font_size_pt / ggplot2::.pt
    )
  )
}

#' Fonts, sizes, legend and the background behind the image
#' @noRd
figure_theme <- function(style) {
  text <- function(size) ggplot2::element_text(family = style$font, size = size %|NA|% style$font_size_pt)
  ggplot2::theme_void(base_family = style$font, base_size = style$font_size_pt) +
    ggplot2::theme(
      # the legend's own sizes, or the font size (#44)
      legend.text = text(style$legend_text_size_pt),
      legend.title = text(style$legend_title_size_pt),
      legend.position = if (style$legend) "right" else "none",
      panel.background = ggplot2::element_rect(fill = style$background_color, colour = NA),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.margin = ggplot2::margin(2, 2, 2, 2, unit = "mm")
    )
}

# ---- small helpers -----------------------------------------------------------------

#' Tooltip for each ROI: its ID and values (HTML)
#'
#' The feature's value, and the marker feature's when there is one (once
#' when it is the same feature, with the fill's unit). Each value is
#' followed by its legend's unit, if any (#42), e.g. "Vim: 21.3 log2
#' intensity"; "no value" is not.
#' @noRd
roi_tooltips <- function(ids, feature, values, marker = NA, marker_values = NULL, unit = NA, marker_unit = NA) {
  text <- ifelse(is.na(ids), "No ROI ID", escape_html(ids))
  line <- function(name, v, unit) paste0("<br/>", escape_html(name), ": ", escape_html(value_with_unit(v, unit)))
  if (!is.na(feature)) text <- paste0(text, line(feature, values, unit))
  if (!is.na(marker) && !identical(marker, feature)) text <- paste0(text, line(marker, marker_values, marker_unit))
  text
}

#' Values as text: numbers with a few digits, "no value" for missing
#' @noRd
format_value <- function(x, digits = 4) {
  text <- if (is.numeric(x)) {
    vapply(x, function(v) format(v, digits = digits, big.mark = ",", trim = TRUE), "")
  } else {
    as.character(x)
  }
  text[is.na(x)] <- "no value"
  text
}

#' A value as text with its unit after it (#42), e.g. "21.3 log2
#' intensity"; "no value" stays as it is
#' @noRd
value_with_unit <- function(x, unit, digits = 4) {
  text <- format_value(x, digits = digits)
  unit <- unit_text(unit)
  if (nzchar(unit)) text[!is.na(x)] <- paste(text[!is.na(x)], unit)
  text
}

#' The categories of a feature, in order
#'
#' Numbers stored as categories (e.g. a score of 1, 2, 10) are put in
#' number order, other categories in alphabetical order.
#' @noRd
category_levels <- function(values) {
  levels <- unique(as.character(values[!is.na(values)]))
  numbers <- suppressWarnings(as.numeric(levels))
  if (length(levels) > 0 && !anyNA(numbers)) levels[order(numbers)] else sort_text(levels)
}

#' Values outside the color range get the end colors
#' @noRd
squish <- function(x, range) {
  pmin(pmax(x, range[1]), range[2])
}

#' A round scale bar length (1, 2 or 5 times a power of ten), at most `x`
#' @noRd
nice_length <- function(x) {
  steps <- c(1, 2, 5, 10) * 10^floor(log10(x))
  max(steps[steps <= x])
}

#' Line width in points, as ggplot's `linewidth`
#'
#' ggplot multiplies `linewidth` by `.pt` to get R's line width, which
#' counts in 1/96 inch; a point is 1/72 inch.
#' @noRd
pt_to_linewidth <- function(pt) {
  pt * 96 / 72 / ggplot2::.pt
}
