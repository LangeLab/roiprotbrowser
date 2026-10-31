# The four made-up files, read with the step 1 readers. Tests change these
# parts to make the variants they need (e.g. IDs only in the class).
fixture_parts <- function() {
  list(
    image = read_image(test_path("fixtures", "image.png")),
    rois = read_rois(test_path("fixtures", "rois.geojson")),
    project = read_qupath_project(test_path("fixtures", "project.qpproj")),
    table = read_feature_table(test_path("fixtures", "features.csv"))
  )
}

# A blank image of any size, in the form read_image() returns.
fake_image <- function(width, height) {
  list(
    image = structure(
      integer(width * height),
      dim = c(height, width), class = "nativeRaster", channels = 4L
    ),
    width = width, height = height, format = "png", messages = new_messages()
  )
}
