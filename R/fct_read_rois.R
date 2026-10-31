#' Read the ROI shapes
#'
#' Reads the annotations from a GeoJSON file exported from QuPath
#' (File > Object data > Export as GeoJSON). Areas (polygons, including
#' ROIs with holes and ROIs in several parts) become the ROI shapes. Lines
#' and points are not drawn; they are listed apart. Detections (e.g. cells)
#' are left out.
#'
#' Coordinates stay as in the file: pixels of the full-resolution image,
#' with y counted from the top. QuPath measurements become features whose
#' names end in " (QuPath)", e.g. "Area \eqn{\mu}m^2 (QuPath)".
#'
#' The file is parsed with jsonlite and the shapes are built with sf.
#'
#' @param path GeoJSON file: a FeatureCollection, or a plain list of
#'   features.
#' @inheritParams read_image
#'
#' @return A list with
#'   * `rois`: an sf data frame with one row per ROI: `name` and `class`
#'     (the QuPath annotation name and class, `NA` if not set) and
#'     `geometry` (polygons, no coordinate system);
#'   * `measurements`: a data frame with one row per ROI (same order as
#'     `rois`) and one column per QuPath measurement;
#'   * `not_drawn`: a data frame of line and point annotations, with
#'     `name`, `class` and `type` ("line", "point" or "unreadable");
#'   * `messages`: a data frame with columns `level` and `text`.
#'
#'   If the file cannot be used, the function stops with a plain-language
#'   message.
#' @export
read_rois <- function(path, limits = upload_limits()) {
  messages <- new_messages()
  check_file_size(
    path, limits$geojson_mb, "This ROI file",
    "In QuPath, please export annotations only (not detections or cells)."
  )

  json <- tryCatch(
    jsonlite::read_json(path, simplifyVector = FALSE),
    error = function(e) {
      stop_problem(paste(
        "This file could not be read as GeoJSON. Please export the ROIs from",
        "QuPath with File > Object data > Export as GeoJSON."
      ))
    }
  )

  features <- geojson_features(json)
  if (length(features) == 0) {
    stop_problem(paste(
      "This file has no ROIs. Please export the annotations from QuPath with",
      "File > Object data > Export as GeoJSON."
    ))
  }

  object_type <- vapply(features, function(f) {
    # Older QuPath versions do not write objectType; their exports hold
    # annotations.
    as_text(f$properties$objectType) %|NA|% "annotation"
  }, character(1))
  n_other <- sum(object_type != "annotation")
  if (n_other > 0) {
    messages <- add_message(messages, "note", sprintf(
      "The ROI file also has %s (e.g. cells). Only annotations are used, so %s left out.",
      count_text(n_other, "detection"), if (n_other == 1) "it is" else "they are"
    ))
  }
  annotations <- features[object_type == "annotation"]
  if (length(annotations) == 0) {
    stop_problem(paste(
      "This file has only detections (e.g. cells), no annotations. Please export",
      "the annotations from QuPath with File > Object data > Export as GeoJSON."
    ))
  }

  name <- vapply(annotations, function(f) as_text(f$properties$name), character(1))
  class <- vapply(annotations, function(f) class_name(f$properties$classification), character(1))
  shapes <- lapply(annotations, function(f) area_shape(f$geometry))
  kind <- vapply(shapes, function(s) if (inherits(s, "sfg")) "area" else s, character(1))
  is_area <- kind == "area"

  not_drawn <- data.frame(name = name[!is_area], class = class[!is_area], type = kind[!is_area])
  if (!any(is_area)) {
    stop_problem(paste(
      "This file has only lines or points, no ROI areas. Please draw the ROIs",
      "as areas in QuPath (e.g. with the polygon or brush tool) and export again."
    ))
  }
  not_drawn_examples <- first_present(not_drawn$name, not_drawn$class, "no name")
  n_lines_points <- sum(not_drawn$type != "unreadable")
  if (n_lines_points > 0) {
    messages <- add_message(messages, "note", sprintf(
      "%s %s lines or points (%s). %s not drawn; only areas are.",
      count_text(n_lines_points, "annotation"), if (n_lines_points == 1) "is" else "are",
      format_examples(not_drawn_examples[not_drawn$type != "unreadable"]),
      if (n_lines_points == 1) "It is" else "They are"
    ))
  }
  n_unreadable <- sum(not_drawn$type == "unreadable")
  if (n_unreadable > 0) {
    messages <- add_message(messages, "warning", sprintf(
      "%s could not be read (%s), so %s left out.",
      count_text(n_unreadable, "ROI shape"),
      format_examples(not_drawn_examples[not_drawn$type == "unreadable"]),
      if (n_unreadable == 1) "it is" else "they are"
    ))
  }

  rois <- sf::st_sf(
    name = name[is_area],
    class = class[is_area],
    geometry = sf::st_sfc(shapes[is_area])
  )

  measurements <- measurement_table(annotations[is_area])
  if (ncol(measurements) > 0) {
    original <- sub(" \\(QuPath\\)$", "", names(measurements))
    messages <- add_message(messages, "note", sprintf(
      "Good to know: the ROI file has %s (%s). %s added as %s whose %s in \"(QuPath)\".",
      count_text(length(original), "QuPath measurement"), format_examples(original),
      if (length(original) == 1) "It is" else "They are",
      if (length(original) == 1) "a feature" else "features",
      if (length(original) == 1) "name ends" else "names end"
    ))
  }

  list(rois = rois, measurements = measurements, not_drawn = not_drawn, messages = messages)
}

#' Get the list of features from parsed GeoJSON
#'
#' Accepts a FeatureCollection, a plain list of features (QuPath writes this
#' when "Export as FeatureCollection" is not ticked) or a single feature.
#'
#' @param json Parsed JSON (lists).
#' @return A list of features, possibly empty.
#' @noRd
geojson_features <- function(json) {
  is_feature <- function(x) is.list(x) && identical(x$type, "Feature")
  if (is.list(json) && identical(json$type, "FeatureCollection")) {
    features <- json$features
  } else if (is_feature(json)) {
    features <- list(json)
  } else if (is.list(json) && is.null(names(json))) {
    features <- json
  } else {
    features <- list()
  }
  Filter(is_feature, features)
}

#' Turn a GeoJSON geometry into an sf polygon or multipolygon
#'
#' @param geometry Parsed GeoJSON geometry.
#' @return An sf geometry (sfg) for areas; otherwise "line", "point" or
#'   "unreadable".
#' @noRd
area_shape <- function(geometry) {
  type <- as_text(geometry$type) %|NA|% ""
  coords <- geometry$coordinates
  tryCatch(
    switch(type,
      Polygon = sf::st_polygon(lapply(coords, ring_matrix)),
      MultiPolygon = sf::st_multipolygon(lapply(coords, function(p) lapply(p, ring_matrix))),
      LineString = ,
      MultiLineString = "line",
      Point = ,
      MultiPoint = "point",
      "unreadable"
    ),
    error = function(e) "unreadable"
  )
}

#' One ring of coordinates as a two-column matrix (x, y)
#' @noRd
ring_matrix <- function(ring) {
  m <- matrix(as.numeric(unlist(ring)), ncol = length(ring[[1]]), byrow = TRUE)
  m[, 1:2, drop = FALSE]
}

#' The QuPath class name, or NA
#'
#' QuPath writes `classification: {name, color}`; some versions write
#' `names` (a list) for classes made of several parts.
#' @noRd
class_name <- function(classification) {
  if (!is.list(classification)) return(as_text(classification))
  if (!is.null(classification$name)) return(as_text(classification$name))
  if (!is.null(classification$names)) {
    return(paste(unlist(classification$names), collapse = ": "))
  }
  NA_character_
}

#' QuPath measurements as a data frame, one row per annotation
#'
#' QuPath 0.4 and later write `measurements: {"Area": 1.5, ...}`; older
#' versions write a list of `{name, value}`. A measurement missing for an
#' annotation becomes `NA`.
#' @noRd
measurement_table <- function(annotations) {
  per_roi <- lapply(annotations, function(f) {
    m <- f$properties$measurements
    if (length(m) == 0) return(numeric())
    if (is.null(names(m))) {
      names(m) <- vapply(m, function(x) as_text(x$name), character(1))
      m <- lapply(m, `[[`, "value")
    }
    vapply(m, function(v) if (is.numeric(v) && length(v) == 1) as.numeric(v) else NA_real_, numeric(1))
  })
  all_names <- unique(unlist(lapply(per_roi, names)))
  columns <- lapply(all_names, function(nm) {
    vapply(per_roi, function(v) if (nm %in% names(v)) v[[nm]] else NA_real_, numeric(1))
  })
  if (length(columns) == 0) return(data.frame(row.names = seq_along(annotations)))
  names(columns) <- paste0(all_names, " (QuPath)")
  as.data.frame(columns, check.names = FALSE)
}
