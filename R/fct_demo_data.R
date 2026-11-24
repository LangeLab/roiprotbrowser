#' The demo data set ("Try it with demo data", #32)
#'
#' The demo data lives in a folder set when the app starts,
#' `run_app(demo_data = "path")`, never in the package or the repository.
#' The folder holds a small list file, `demo.txt`, that names each file,
#' one per line, as `kind: file name` (relative to the folder):
#'
#' ```
#' # The demo data of the ROI Protein Browser
#' image: demo_image_downsample4.png
#' rois: demo_rois.geojson
#' project: project.qpproj
#' table: demo_spectronaut_protein_report.tsv
#' metadata: demo_feature_metadata.csv
#' saved: roiprot-work-example.zip
#' note: The image and ROIs are real; the protein values are made up.
#' ```
#'
#' `image`, `rois`, `project` and `table` are needed. `metadata` (a
#' feature metadata table, loaded with the other files; #21), `saved`
#' (saved work with everything, for "See a finished figure") and `note` (a
#' line shown under the button and next to the figure while the demo image
#' is in use) can be left out. Empty lines and lines starting with `#` are skipped.
#' The folder can hold other files (a README, a second table).
#'
#' The folder is read once, when the app starts, so a mistake in it stops
#' the app with a message instead of showing a broken button.
#'
#' @param folder The folder with `demo.txt`.
#' @return A list: `files` (`image`, `rois`, `project`, `table`, and
#'   `metadata` if given, each `list(path, name)`), `saved` (`list(path, name)` or `NULL`), `note`
#'   (text or `NULL`), `image_md5`, the image's checksum (to know when
#'   it is in use), and `table_md5`, the table's (a Spectronaut report of
#'   the demo starts with "Show log2 values" ticked).
#' @noRd
read_demo_folder <- function(folder) {
  if (!(is.character(folder) && length(folder) == 1 && !is.na(folder) && dir.exists(folder))) {
    stop(text_demo_no_folder(folder), call. = FALSE)
  }
  list_file <- file.path(folder, "demo.txt")
  if (!file.exists(list_file)) stop(text_demo_no_list(folder), call. = FALSE)

  lines <- trimws(readLines(list_file, encoding = "UTF-8", warn = FALSE))
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
  parts <- regmatches(lines, regexec("^([A-Za-z]+)\\s*:\\s*(.*\\S)$", lines))
  bad <- lengths(parts) == 0
  if (any(bad)) stop(text_demo_bad_line(lines[bad][1]), call. = FALSE)
  keys <- tolower(vapply(parts, `[[`, "", 2))
  values <- stats::setNames(vapply(parts, `[[`, "", 3), keys)
  unknown <- setdiff(keys, c(demo_file_kinds(), "metadata", "saved", "note"))
  if (length(unknown) > 0) stop(text_demo_unknown_key(unknown[1]), call. = FALSE)
  twice <- keys[duplicated(keys)]
  if (length(twice) > 0) stop(text_demo_key_twice(twice[1]), call. = FALSE)
  missing <- setdiff(demo_file_kinds(), keys)
  if (length(missing) > 0) stop(text_demo_missing_keys(missing), call. = FALSE)

  demo_file <- function(kind) {
    path <- file.path(folder, values[[kind]])
    if (!file.exists(path) || dir.exists(path)) stop(text_demo_no_file(kind, values[[kind]]), call. = FALSE)
    list(path = normalizePath(path, winslash = "/"), name = basename(path))
  }
  files <- sapply(demo_file_kinds(), demo_file, simplify = FALSE)
  if ("metadata" %in% keys) files$metadata <- demo_file("metadata")
  list(
    files = files,
    saved = if ("saved" %in% keys) demo_file("saved"),
    note = if ("note" %in% keys) values[["note"]],
    image_md5 = unname(tools::md5sum(files$image$path)),
    table_md5 = unname(tools::md5sum(files$table$path))
  )
}

#' The four files the demo needs, in the sidebar's order
#' @noRd
demo_file_kinds <- function() {
  c("image", "rois", "project", "table")
}

#' The demo data for this run of the app
#'
#' What `run_app(demo_data = "path")` read from the folder (see
#' `read_demo_folder()`), or `NULL` when no demo data is set.
#' @noRd
app_demo_data <- function() {
  golem::get_golem_options("demo_data")
}
