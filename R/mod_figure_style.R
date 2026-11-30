#' The figure's size: width, height and the ratio lock
#'
#' At the top of the Export section: one size for the screen and the
#' export, so the screen shows what is exported. They share the module ID
#' of `mod_figure_ui()`; the server part is in `mod_figure_server()`.
#'
#' @param id Module ID (the figure's).
#' @noRd
mod_figure_size_ui <- function(id) {
  ns <- NS(id)
  style <- figure_settings()$style
  tagList(
    bslib::layout_columns(
      col_widths = c(6, 6), gap = "0.5rem",
      numericInput(ns("width_mm"), "Width (mm)", value = style$width_mm, min = 10, max = 1000),
      numericInput(ns("height_mm"), "Height (mm)", value = style$height_mm, min = 10, max = 1000)
    ),
    checkboxInput(ns("height_auto"), text_ratio_lock_label(), TRUE),
    helpText(text_size_help())
  )
}

#' The figure's style controls
#'
#' Sections that fold open, in the sidebar: colors, the marker (a second
#' feature, #39), ROIs, image, legend, scale bar (two sections since #44),
#' text, labels, and
#' crop (the size is in the Export
#' section, see `mod_figure_size_ui()`). They share the module ID of
#' `mod_figure_ui()`; the server part is in `mod_figure_server()`. Every
#' control starts at the default of [figure_settings()].
#'
#' @param id Module ID (the figure's).
#' @noRd
mod_figure_style_ui <- function(id) {
  ns <- NS(id)
  defaults <- figure_settings()
  style <- defaults$style
  labels <- defaults$labels
  fonts <- font_choices()
  two <- function(...) bslib::layout_columns(col_widths = c(6, 6), gap = "0.5rem", ...)

  bslib::accordion(
    id = ns("sections"), open = FALSE, multiple = TRUE,
    bslib::accordion_panel(
      "Colors",
      conditionalPanel(
        "output.feature_type == 'number'", ns = ns,
        selectInput(ns("number_palette"), "Palette", choices = number_palette_choices(), selected = style$number_palette),
        checkboxInput(ns("reverse_palette"), "Reverse the palette", style$reverse_palette),
        two(
          numericInput(ns("color_min"), "Min", value = NA),
          numericInput(ns("color_max"), "Max", value = NA)
        ),
        uiOutput(ns("color_range_help"))
      ),
      conditionalPanel(
        "output.feature_type == 'category'", ns = ns,
        selectInput(ns("category_palette"), "Palette", choices = names(category_palettes()), selected = style$category_palette)
      ),
      conditionalPanel(
        "!input.hide_missing", ns = ns,
        color_input(ns("missing_color"), "ROIs without a value", style$missing_color)
      ),
      checkboxInput(ns("hide_missing"), "Hide ROIs without a value", style$hide_missing)
    ),
    bslib::accordion_panel(
      "Second feature",
      selectizeInput(
        ns("marker_feature"), "Feature", choices = NULL,
        options = list(placeholder = "None (type to search)", plugins = list("clear_button"))
      ),
      helpText(text_marker_help()),
      conditionalPanel(
        "output.marker_type == 'number'", ns = ns,
        selectInput(
          ns("marker_number_palette"), "Palette",
          choices = marker_number_palette_choices(), selected = style$marker_number_palette
        ),
        checkboxInput(ns("marker_reverse_palette"), "Reverse the palette", style$marker_reverse_palette),
        two(
          numericInput(ns("marker_color_min"), "Min", value = NA),
          numericInput(ns("marker_color_max"), "Max", value = NA)
        ),
        uiOutput(ns("marker_color_range_help"))
      ),
      conditionalPanel(
        "output.marker_type == 'category'", ns = ns,
        selectInput(
          ns("marker_category_palette"), "Palette",
          choices = names(category_palettes()), selected = style$marker_category_palette
        )
      ),
      conditionalPanel(
        "output.marker_type != ''", ns = ns,
        two(
          selectInput(ns("marker_shape"), "Shape", choices = marker_shape_choices(), selected = style$marker_shape),
          numericInput(ns("marker_size_pt"), "Size (pt)", value = style$marker_size_pt, min = 1, max = 30)
        ),
        two(
          color_input(ns("marker_outline_color"), "Outline color", color_code(style$marker_outline_color %|NA|% "grey10")),
          checkboxInput(ns("marker_outline"), "Outline", !is.na(style$marker_outline_color))
        ),
        textInput(ns("marker_legend_title"), "Legend title"),
        helpText(text_legend_title_help()),
        checkboxInput(ns("marker_legend_italic"), text_legend_italic_label()),
        textInput(ns("marker_unit"), "Unit", placeholder = text_unit_placeholder()),
        helpText(text_marker_unit_help())
      )
    ),
    bslib::accordion_panel(
      "ROIs",
      sliderInput(ns("roi_opacity"), "Opacity", min = 0, max = 1, value = style$roi_opacity, step = 0.05),
      two(
        color_input(ns("outline_color"), "Outline color", style$outline_color),
        numericInput(ns("outline_width_pt"), "Outline (pt)", value = style$outline_width_pt, min = 0, max = 10, step = 0.25)
      ),
      checkboxInput(ns("show_no_id"), "Show annotations without an ROI ID (e.g. a tissue outline)", style$show_no_id)
    ),
    bslib::accordion_panel(
      "Image",
      image_opacity_input(ns("image_opacity"), ns("figure"), style$image_opacity),
      helpText(text_image_opacity_help()),
      color_input(ns("background_color"), "Behind the image (seen when it is see-through)", style$background_color),
      checkboxInput(ns("invert"), "Invert colors (like a photo negative)", style$invert),
      checkboxInput(ns("grayscale"), "Grayscale", style$grayscale)
    ),
    # each shows its settings only while its box is ticked (#44)
    bslib::accordion_panel(
      "Legend",
      checkboxInput(ns("legend"), "Legend", style$legend),
      conditionalPanel(
        "input.legend", ns = ns,
        textInput(ns("legend_title"), "Legend title"),
        helpText(text_legend_title_help()),
        checkboxInput(ns("legend_italic"), text_legend_italic_label()),
        textInput(ns("unit"), "Unit", placeholder = text_unit_placeholder()),
        helpText(text_unit_help()),
        two(
          numericInput(ns("legend_title_size_pt"), "Title size (pt)", value = style$legend_title_size_pt, min = 2, max = 72),
          numericInput(ns("legend_text_size_pt"), "Text size (pt)", value = style$legend_text_size_pt, min = 2, max = 72)
        ),
        two(
          numericInput(ns("legend_bar_length_mm"), "Bar length (mm)", value = style$legend_bar_length_mm, min = 0),
          numericInput(ns("legend_bar_thickness_mm"), "Bar thickness (mm)", value = style$legend_bar_thickness_mm, min = 0)
        ),
        helpText(text_legend_size_help())
      )
    ),
    bslib::accordion_panel(
      "Scale bar",
      checkboxInput(ns("scale_bar"), "Scale bar", style$scale_bar),
      conditionalPanel(
        "input.scale_bar", ns = ns,
        two(
          numericInput(ns("scale_bar_um"), "Length (\u00b5m)", value = style$scale_bar_um, min = 0),
          color_input(ns("scale_bar_color"), "Color", style$scale_bar_color)
        ),
        selectInput(
          ns("scale_bar_position"), "Position",
          choices = c("bottom right", "bottom left", "top right", "top left"), selected = style$scale_bar_position
        ),
        helpText(text_scale_bar_help())
      )
    ),
    bslib::accordion_panel(
      "Text",
      two(
        selectInput(ns("font"), "Font", choices = fonts, selected = style$font),
        numericInput(ns("font_size_pt"), "Font size (pt)", value = style$font_size_pt, min = 2, max = 72)
      )
    ),
    bslib::accordion_panel(
      "Labels",
      selectInput(
        ns("labels_show"), "Labels show",
        choices = c("No labels" = "none", "ROI ID" = "id", "Value" = "value", "ROI ID and value" = "id and value"),
        selected = labels$show
      ),
      conditionalPanel(
        "input.labels_show != 'none'", ns = ns,
        selectInput(ns("label_roi"), "Edit the label of", choices = NULL),
        textInput(ns("label_text"), "Text"),
        actionButton(ns("label_reset"), "Use the automatic text", class = "btn-sm"),
        helpText(text_label_text_help()),
        two(
          selectInput(ns("label_font"), "Font", choices = fonts, selected = labels$font),
          numericInput(ns("label_font_size_pt"), "Size (pt)", value = labels$font_size_pt, min = 2, max = 72)
        ),
        two(
          color_input(ns("label_color"), "Color", labels$color),
          color_input(ns("label_halo_color"), "Outline color", labels$halo_color %|NA|% "black")
        ),
        checkboxInput(ns("label_halo"), "Outline around the letters", !is.na(labels$halo_color)),
        two(
          numericInput(ns("label_seed"), "Placement number", value = labels$seed, min = 0, step = 1),
          actionButton(ns("label_new_placement"), "New placement", class = "btn-sm roiprot-align-bottom")
        ),
        helpText(text_seed_help())
      )
    ),
    bslib::accordion_panel(
      "Crop",
      two(
        numericInput(ns("crop_left"), "Left", value = NA, min = 0),
        numericInput(ns("crop_right"), "Right", value = NA, min = 0)
      ),
      two(
        numericInput(ns("crop_bottom"), "Bottom", value = NA, min = 0),
        numericInput(ns("crop_top"), "Top", value = NA, min = 0)
      ),
      div(
        class = "roiprot-buttons",
        actionButton(ns("crop_apply"), "Crop", class = "btn-sm"),
        crop_view_button(ns("crop_view"), ns("figure")),
        actionButton(ns("crop_reset"), "Whole image", class = "btn-sm")
      ),
      helpText(text_crop_help())
    )
  )
}

#' The style settings of the legend's sizes (#44)
#' @noRd
legend_size_names <- function() {
  c("legend_title_size_pt", "legend_text_size_pt", "legend_bar_length_mm", "legend_bar_thickness_mm")
}

#' Open style sections saved before a section was split
#'
#' "Legend and scale bar" became "Legend" and "Scale bar" (#44): saved work
#' with it open opens both.
#'
#' @param sections The titles of the open sections, as saved.
#' @return The titles of the sections to open.
#' @noRd
renamed_sections <- function(sections) {
  split <- list("Legend and scale bar" = c("Legend", "Scale bar"))
  unique(unlist(lapply(sections, function(s) split[[s]] %||% s), use.names = FALSE) %||% character())
}

#' The shipped fonts for a drop-down, with the font they match
#' @noRd
font_choices <- function() {
  fonts <- names(shipped_fonts())
  names(fonts) <- paste0(fonts, c(" (like Arial)", " (like Times New Roman)"))
  fonts
}

#' The marker's number palettes for a drop-down: "auto" first, then the
#' palettes in their groups
#' @noRd
marker_number_palette_choices <- function() {
  c(list("Automatic" = c("Auto: blue-red around 0, or viridis" = "auto")),
    number_palette_choices())
}

#' The marker's shapes for a drop-down
#' @noRd
marker_shape_choices <- function() {
  shapes <- names(marker_shapes())
  stats::setNames(shapes, paste0(toupper(substring(shapes, 1, 1)), substring(shapes, 2)))
}

#' A color picker that also takes typed color names and codes
#' @noRd
color_input <- function(id, label, value) {
  colourpicker::colourInput(id, label, value = value, closeOnClick = TRUE)
}

#' The image opacity slider
#'
#' It names the figure it belongs to, so the browser can set the opacity
#' on the linked image at once (`inst/app/www/figure_controls.js`); moving
#' it sends nothing to the server but the number.
#'
#' @param id The slider's ID.
#' @param figure_id The figure output's ID.
#' @param value The opacity to start with.
#' @noRd
image_opacity_input <- function(id, figure_id, value) {
  slider <- sliderInput(id, "Opacity", min = 0, max = 1, value = value, step = 0.05)
  htmltools::tagQuery(slider)$find("input")$addAttrs(`data-image-for` = figure_id)$allTags()
}

#' The "Crop to this view" button
#'
#' The browser works out which part of the image is in view and sends it
#' as the input `id` (`inst/app/www/figure_controls.js`); only the browser
#' knows the zoom.
#'
#' @param id The input that gets the view.
#' @param figure_id The figure output's ID.
#' @noRd
crop_view_button <- function(id, figure_id) {
  tags$button(
    id = paste0(id, "_button"), type = "button", class = "btn btn-default btn-sm",
    `data-crop-view` = id, `data-figure` = figure_id,
    "Crop to this view"
  )
}

#' The controls that show each style setting
#'
#' For putting saved work back: for each setting in `style` and `labels`,
#' the control's ID and kind ("slider", "color", "checkbox", "number" or
#' "select"). The label and marker outlines (a box and a color) by
#' `saved_controls()`; the width and height (with the ratio lock), the
#' edited label texts and the legend titles (and their italics) are put
#' back by `mod_figure_server()` itself; the dpi and the file format by
#' `mod_export_server()`.
#' @noRd
style_controls <- function() {
  list(
    style = list(
      image_opacity = "slider", background_color = "color", invert = "checkbox", grayscale = "checkbox",
      roi_opacity = "slider", outline_color = "color", outline_width_pt = "number", show_no_id = "checkbox",
      number_palette = "select", reverse_palette = "checkbox", category_palette = "select",
      missing_color = "color", hide_missing = "checkbox",
      marker_shape = "select", marker_size_pt = "number", marker_number_palette = "select",
      marker_reverse_palette = "checkbox", marker_category_palette = "select",
      legend = "checkbox", legend_title_size_pt = "number", legend_text_size_pt = "number",
      legend_bar_length_mm = "number", legend_bar_thickness_mm = "number",
      scale_bar = "checkbox", scale_bar_um = "number",
      scale_bar_position = "select", scale_bar_color = "color", font = "select", font_size_pt = "number"
    ),
    labels = list(
      show = c("labels_show", "select"), seed = c("label_seed", "number"), font = c("label_font", "select"),
      font_size_pt = c("label_font_size_pt", "number"), color = c("label_color", "color")
    )
  )
}

#' The controls to set for saved work
#'
#' @param content Saved work (see `saved_work`); a style file has only
#'   some label settings.
#' @return A list of `list(id, kind, value)`.
#' @noRd
saved_controls <- function(content) {
  controls <- style_controls()
  out <- list()
  for (name in intersect(names(controls$style), names(content$style))) {
    out <- c(out, list(list(id = name, kind = controls$style[[name]], value = content$style[[name]])))
  }
  for (name in intersect(names(controls$labels), names(content$labels))) {
    control <- controls$labels[[name]]
    out <- c(out, list(list(id = control[1], kind = control[2], value = content$labels[[name]])))
  }
  # the marker's outline: a box, and its color when there is one (as the
  # label outline)
  if ("marker_outline_color" %in% names(content$style)) {
    outline <- content$style$marker_outline_color
    out <- c(out, list(list(id = "marker_outline", kind = "checkbox", value = !is.na(outline))))
    if (!is.na(outline)) out <- c(out, list(list(id = "marker_outline_color", kind = "color", value = outline)))
  }
  if ("halo_color" %in% names(content$labels)) {
    halo <- content$labels$halo_color
    out <- c(out, list(list(id = "label_halo", kind = "checkbox", value = !is.na(halo))))
    if (!is.na(halo)) out <- c(out, list(list(id = "label_halo_color", kind = "color", value = halo)))
  }
  out
}

#' Set a control to a value from saved work
#'
#' @param control From `saved_controls()`.
#' @noRd
update_control <- function(session, control) {
  id <- control$id
  value <- control$value
  switch(control$kind,
    slider = updateSliderInput(session, id, value = value),
    color = colourpicker::updateColourInput(session, id, value = value),
    checkbox = updateCheckboxInput(session, id, value = value),
    number = updateNumericInput(session, id, value = value),
    select = updateSelectInput(session, id, selected = value)
  )
}
