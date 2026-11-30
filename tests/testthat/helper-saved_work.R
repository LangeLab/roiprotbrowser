# Helpers for the saved-work tests. Everything uses the made-up files.

# The name and checksum of made-up files, as the app keeps them.
fixture_files <- function(names = c(
                            image = "image.png", rois = "rois.geojson", project = "project.qpproj",
                            table = "features.csv"
                          )) {
  lapply(names, function(name) file_fingerprint(test_path("fixtures", name)))
}

# Settings with something changed in every group.
changed_settings <- function() {
  figure_settings(
    view = list(feature = "Vim", crop = list(x_min = 20, x_max = 150, y_min = 10, y_max = 180)),
    style = list(
      number_palette = "magma", image_opacity = 0.4, background_color = "#0000FF", width_mm = 120,
      height_mm = 90, dpi = 600, export_format = "tiff", hide_missing = TRUE
    ),
    color_range = list(Vim = list(min = 0, max = 10), Actb = list(min = NA, max = 5)),
    legend_titles = list(Vim = "Vimentin (a.u.)", Actb = "Actin"),
    italic_titles = "Vim",
    labels = list(
      show = "id", texts = list(roi_1 = "Tumor A", roi_2 = ""), seed = 7, font = "Liberation Serif",
      halo_color = "black"
    ),
    batch = list(features = c("Vim", "Grade"))
  )
}

changed_app <- function() {
  list(screen_px = "1000", height_follows_image = FALSE, size_kept = "height", open_sections = c("Colors", "Labels"))
}

# Saved work from the made-up files, with the changed settings.
fixture_saved_work <- function(type = "settings", settings = changed_settings()) {
  p <- fixture_parts()
  saved_work(
    type, settings,
    app = changed_app(),
    inputs = list(
      files = fixture_files(), choices = list(id_source = "name", id_column = "ROI"),
      column_types = list(Actb = "category"), project_images = p$project$images
    ),
    dataset = build_dataset(p$image, p$rois, p$project, p$table)
  )
}

# Saved work as the app gets it back from a file: written as JSON, read
# back and checked.
reopened <- function(content) {
  check_saved_work(jsonlite::fromJSON(saved_work_json(content), simplifyVector = FALSE))
}

# The settings groups of saved work.
settings_part <- function(content) {
  content[settings_groups()]
}

# The made-up files for an "everything" zip.
fixture_data_files <- function() {
  list(
    image = test_path("fixtures", "image.png"), rois = test_path("fixtures", "rois.geojson"),
    table = test_path("fixtures", "features.csv")
  )
}
