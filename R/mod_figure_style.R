#' The figure's style controls
#'
#' Sections that fold open, in the sidebar: colors, ROIs, image, legend
#' and scale bar, text and size, labels, and crop. They share the module
#' ID of `mod_figure_ui()`; the server part is in `mod_figure_server()`.
#' Every control starts at the default of [figure_settings()].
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
      color_input(ns("missing_color"), "ROIs without a value", style$missing_color)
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
    bslib::accordion_panel(
      "Legend and scale bar",
      checkboxInput(ns("legend"), "Legend", style$legend),
      checkboxInput(ns("scale_bar"), "Scale bar", style$scale_bar),
      two(
        numericInput(ns("scale_bar_um"), "Length (\u00b5m)", value = style$scale_bar_um, min = 0),
        color_input(ns("scale_bar_color"), "Color", style$scale_bar_color)
      ),
      selectInput(
        ns("scale_bar_position"), "Position",
        choices = c("bottom right", "bottom left", "top right", "top left"), selected = style$scale_bar_position
      ),
      helpText(text_scale_bar_help())
    ),
    bslib::accordion_panel(
      "Text and size",
      two(
        selectInput(ns("font"), "Font", choices = fonts, selected = style$font),
        numericInput(ns("font_size_pt"), "Font size (pt)", value = style$font_size_pt, min = 2, max = 72)
      ),
      two(
        numericInput(ns("width_mm"), "Width (mm)", value = style$width_mm, min = 10, max = 1000),
        numericInput(ns("height_mm"), "Height (mm)", value = style$height_mm, min = 10, max = 1000)
      ),
      actionButton(ns("fit_height"), "Fit the height to the image", class = "btn-sm"),
      helpText(text_size_help())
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

#' The shipped fonts for a drop-down, with the font they match
#' @noRd
font_choices <- function() {
  fonts <- names(shipped_fonts())
  names(fonts) <- paste0(fonts, c(" (like Arial)", " (like Times New Roman)"))
  fonts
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
