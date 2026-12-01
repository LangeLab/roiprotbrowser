#' Saved work
#'
#' Work is saved as a file the user downloads and opens again later, so
#' nothing is kept on the server. There are three kinds (`save_type`):
#' * "settings": every setting, plus the name and checksum of each
#'   uploaded file and the choices made when reading them. A small JSON
#'   file; the files are uploaded again to continue.
#' * "style": the look only (colors, fonts, sizes and the like), to use
#'   with other data. A small JSON file.
#' * "everything": the settings plus the image, the ROI file and the table,
#'   in one zip (`settings.json`, `image.png` or `.jpg` or `.tif`,
#'   `rois.geojson`, `table.csv` or `.tsv` or `.txt`); or the settings plus
#'   the SpatialData file as it was uploaded (`spatialdata.zarr.zip`); with
#'   feature metadata, it too (`metadata.csv` or `.tsv` or `.txt`;
#'   added Nov 23, 2026, #21). The
#'   QuPath project file is not in it, because it holds folder paths; the
#'   sizes the app read from it are in the settings.
#'
#' The JSON has these parts:
#' * `about` (in every file): `format` ("ROI Protein Browser saved work"),
#'   `format_version`, `app_version`, `saved` (date and time, UTC) and
#'   `save_type`.
#' * `input_files`: `files`, the `name` and `md5` checksum of each file
#'   (`image`, `rois`, `project`, `table`, `spatialdata` (added Nov 22,
#'   2026; older files have none), `metadata` (the feature metadata,
#'   added Nov 23, 2026; older files have none); `null` if not uploaded);
#'   `choices`, made by hand when reading them (`id_source`, `id_column`,
#'   `feature_names`, `log2` and `quantity` for a Spectronaut report
#'   (`quantity` added Nov 21, 2026; older files have none), `log2` and
#'   `pseudo_count` for a SpatialData file (`pseudo_count` added Nov 29,
#'   2026; older files have none, and empty means 1), `image_name`,
#'   `downscale`, `pixel_size_um`, `metadata_column` (the feature metadata's
#'   column with the feature names; added Nov 23, 2026); `null` where the
#'   app chose on its own; `image_name` is also the image of a SpatialData
#'   file);
#'   and `column_types`, the features switched between number
#'   and category.
#' * `scale`: the scale in use (`source`, `image_name`, `full_width`,
#'   `full_height`, `factor_x`, `factor_y`, `pixel_width_um`,
#'   `pixel_height_um`) and `project_images`, what the app read from the
#'   QuPath project file (`name`, `width`, `height`, `pixel_width_um`,
#'   `pixel_height_um` per image; no folder paths).
#' * `view`, `style`, `color_range`, `legend_titles`, `italic_titles`
#'   (added Nov 29, 2026; older files have none), `labels`, `batch`: the
#'   settings, as in [figure_settings()].
#' * `filter`: the Filter features table's filter conditions (#21; added Nov 23,
#'   2026; older files have none), each `column`, `op` ("below", "above",
#'   "further" or "is") and `value` (a number, or for "is" the values kept);
#'   see `filter_features()`.
#' * `app`: `screen_px` (the screen image size), `height_follows_image`
#'   (the box "Lock the ratio to the image"), `size_kept` ("width" or
#'   "height": the one typed last, which stays while the ratio is locked;
#'   the other follows) and `open_sections` (the style sections that are
#'   open).
#'
#' A style file has `about`, `style`, `labels` (only `font`,
#' `font_size_pt`, `color` and `halo_color`) and `app` (only
#' `height_follows_image` and `size_kept`).
#'
#' Every file has a format version. When the format changes, a step in
#' `saved_work_upgrades()` turns the older version into the newer one, so
#' old files keep opening after the app is updated.
#'
#' @name saved_work
#' @noRd
NULL

saved_work_format <- function() "ROI Protein Browser saved work"

#' The format version written now
#' @noRd
saved_work_version <- function() 1L

saved_work_types <- function() c("settings", "style", "everything")

#' The label settings a style file holds
#' @noRd
style_label_names <- function() c("font", "font_size_pt", "color", "halo_color")

upload_file_kinds <- function() c("image", "rois", "project", "table", "spatialdata", "metadata")

#' The app's version, e.g. "0.0.0.9000"
#' @noRd
app_version <- function() {
  unname(getNamespaceVersion("roiprotbrowser"))
}

#' The name and checksum of a file
#'
#' @param path The file.
#' @param name Its name as the user knows it (an upload's own name; never
#'   a folder path).
#' @return `list(name, md5)`.
#' @noRd
file_fingerprint <- function(path, name = basename(path)) {
  list(name = name, md5 = unname(tools::md5sum(path)))
}

# ---- what a saved file holds ---------------------------------------------------

#' What a saved file holds
#'
#' @param type "settings", "style" or "everything".
#' @param settings Complete settings, as from [figure_settings()].
#' @param app The app's own settings: `screen_px`, `height_follows_image`,
#'   `size_kept`, `open_sections`; missing ones get their defaults.
#' @param inputs The files: `files` (per kind, `file_fingerprint()` or
#'   `NULL`), `choices` (made by hand; `NULL` or `NA` where the app chose),
#'   `column_types` (e.g. `list(Score = "category")`), `project_images`
#'   (the `images` of [read_qupath_project()], or `NULL`) and `filter` (the
#'   Filter features table's conditions, see `filter_condition()`).
#' @param dataset The dataset, or `NULL`; for the scale in use.
#' @param saved The time of saving.
#'
#' @return A named list, ready to be written as JSON (see `saved_work`).
#' @noRd
saved_work <- function(type, settings, app = list(), inputs = list(), dataset = NULL, saved = Sys.time()) {
  type <- match.arg(type, saved_work_types())
  settings <- check_figure_settings(settings)
  app <- check_group(app, app_setting_specs(), "app")$value
  about <- list(
    format = saved_work_format(), format_version = saved_work_version(), app_version = app_version(),
    saved = format(saved, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), save_type = type
  )
  if (type == "style") {
    return(list(
      about = about, style = settings$style, labels = settings$labels[style_label_names()],
      app = app[style_app_names()]
    ))
  }
  files <- list()
  for (kind in upload_file_kinds()) files[kind] <- list(inputs$files[[kind]][c("name", "md5")])
  # a choice the app could not use (e.g. a typed downsample factor of 0) is
  # not saved, so the file always opens again
  given <- Filter(function(v) length(v) == 1 && !is.na(v), inputs$choices)
  choices <- check_group(given[intersect(names(given), names(choice_specs()))], choice_specs(), "choices")$value
  column_types <- check_column_types_part(as.list(inputs$column_types))$value
  c(
    list(
      about = about,
      input_files = list(files = files, choices = choices, column_types = column_types),
      scale = scale_part(dataset, inputs$project_images)
    ),
    settings,
    list(filter = filter_part(inputs$filter), app = app)
  )
}

#' The Filter features table's filter conditions as saved: the values kept by an
#' "is" condition stay a list in the JSON, also when there is one
#' @noRd
filter_part <- function(conditions) {
  lapply(conditions, function(cond) {
    list(
      column = cond$column, op = cond$op,
      value = if (identical(cond$op, "is")) I(as.character(cond$value)) else as.numeric(cond$value)
    )
  })
}

#' The scale part of a saved file
#' @noRd
scale_part <- function(dataset, project_images) {
  s <- if (is.null(dataset)) list() else dataset$scale
  value <- check_group(s[intersect(names(s), names(scale_specs()))], scale_specs(), "scale")$value
  c(value, list(project_images = project_images_rows(project_images)))
}

project_images_rows <- function(images) {
  if (is.null(images) || nrow(images) == 0) return(list())
  lapply(seq_len(nrow(images)), function(i) as.list(images[i, project_image_columns()]))
}

project_image_columns <- function() c("name", "width", "height", "pixel_width_um", "pixel_height_um")

#' The saved file as JSON text
#' @noRd
saved_work_json <- function(content) {
  jsonlite::toJSON(content, auto_unbox = TRUE, null = "null", na = "null", digits = NA, pretty = TRUE)
}

# ---- writing -------------------------------------------------------------------

#' Write saved work to a file
#'
#' Settings and style become a JSON file. "Everything" becomes a zip with
#' `settings.json` and the files (see `saved_work`); a zip over
#' `limits$saved_mb` is not kept, and the problem suggests saving
#' settings only.
#'
#' @param content From `saved_work()`.
#' @param file The file to write.
#' @param data_files For "everything": `image`, `rois` and `table` (if
#'   uploaded), or `spatialdata`, and `metadata` (if uploaded), each the
#'   path of the uploaded file.
#' @param image_format The image's format ("png", "jpeg" or "tiff"), for
#'   its name in the zip.
#' @inheritParams read_image
#' @return `file`, invisibly.
#' @noRd
write_saved_work <- function(content, file, data_files = list(), image_format = "png", limits = upload_limits()) {
  json <- saved_work_json(content)
  if (content$about$save_type != "everything") {
    writeLines(json, file, useBytes = TRUE)
    return(invisible(file))
  }
  if (is.null(data_files$spatialdata) && (is.null(data_files$image) || is.null(data_files$rois))) {
    stop_problem(text_save_needs_files())
  }

  folder <- tempfile("roiprot-save-")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  writeLines(json, file.path(folder, "settings.json"), useBytes = TRUE)
  names <- "settings.json"
  for (kind in c("image", "rois", "table", "spatialdata", "metadata")) {
    if (is.null(data_files[[kind]])) next
    name <- zip_entry_name(kind, content$input_files$files[[kind]]$name, image_format)
    to <- file.path(folder, name)
    # a link is quick for a large image; a copy where links do not work
    if (!suppressWarnings(file.link(data_files[[kind]], to))) file.copy(data_files[[kind]], to)
    names <- c(names, name)
  }
  if (file.exists(file)) unlink(file)
  zip::zip(file, names, root = folder, mode = "cherry-pick", compression_level = 6)
  size_mb <- file.size(file) / 1024^2
  if (size_mb > limits$saved_mb) {
    unlink(file)
    stop_problem(text_saved_too_large(size_mb, limits$saved_mb))
  }
  invisible(file)
}

#' A file's name inside the zip, e.g. "image.png" or "table.tsv"
#'
#' Fixed names, so a zip can be checked before it is opened; the user's
#' own file names are in `settings.json`.
#' @noRd
zip_entry_name <- function(kind, name, image_format = "png") {
  ending <- tolower(sub(".*\\.", "", name %|NA|% ""))
  ending <- switch(kind,
    image = c(png = "png", jpeg = "jpg", tiff = "tif")[[image_format]],
    rois = "geojson",
    table = if (ending %in% c("csv", "tsv", "txt")) ending else "csv",
    spatialdata = "zarr.zip",
    metadata = if (ending %in% c("csv", "tsv", "txt")) ending else "csv"
  )
  paste0(kind, ".", ending)
}

#' The names a zip of saved work may hold
#' @noRd
zip_entry_patterns <- function() {
  c(
    settings = "^settings\\.json$", image = "^image\\.(png|jpg|tif)$",
    rois = "^rois\\.geojson$", table = "^table\\.(csv|tsv|txt)$",
    spatialdata = "^spatialdata\\.zarr\\.zip$", metadata = "^metadata\\.(csv|tsv|txt)$"
  )
}

# ---- reading -------------------------------------------------------------------

#' Read saved work
#'
#' Opens a file written by `write_saved_work()`: a JSON file (settings or
#' style) or a zip ("everything"). Nothing in it is run: the JSON is read
#' as plain values and checked (see `check_saved_work()`), and a zip may
#' hold only the files the app writes, each within its size limit. The
#' files in a zip are put in their own temporary folders, one per file.
#'
#' @param path The file.
#' @inheritParams read_image
#'
#' @return A list: `content` (checked and upgraded, see `saved_work`),
#'   `files` (for "everything": `image`, `rois`, `table`, or `spatialdata`, and `metadata`, each
#'   `list(path, name)`; the name is the one the file had when saved) and
#'   `messages`. If the file cannot be used, the function stops with a
#'   plain-language message.
#' @noRd
read_saved_work <- function(path, limits = upload_limits()) {
  check_upload_size(path, "saved", limits)
  start <- readBin(path, "raw", 4)
  if (!identical(start, as.raw(c(0x50, 0x4b, 0x03, 0x04)))) {
    content <- read_saved_json(path, limits)
    if (content$about$save_type == "everything") stop_problem(text_saved_zip_bad())
    return(list(content = content, files = list(), messages = new_messages()))
  }

  entries <- tryCatch(zip::zip_list(path), error = function(e) stop_problem(text_saved_zip_bad()))
  kinds <- vapply(entries$filename, function(name) {
    hit <- names(zip_entry_patterns())[vapply(zip_entry_patterns(), grepl, logical(1), x = name)]
    if (length(hit) == 1) hit else NA_character_
  }, "", USE.NAMES = FALSE)
  if (anyNA(kinds) || anyDuplicated(kinds) || !"settings" %in% kinds) stop_problem(text_saved_zip_bad())
  limit_mb <- c(
    settings = limits$settings_mb, image = limits$image_mb, rois = limits$geojson_mb, table = limits$table_mb,
    spatialdata = limits$spatialdata_mb, metadata = limits$metadata_mb
  )
  if (any(entries$uncompressed_size / 1024^2 > limit_mb[kinds])) stop_problem(text_saved_zip_bad())

  folders <- character()
  done <- FALSE
  on.exit(if (!done) unlink(folders, recursive = TRUE), add = TRUE)
  unzipped <- list()
  for (i in seq_along(kinds)) {
    folder <- tempfile("roiprot-saved-")
    dir.create(folder)
    folders <- c(folders, folder)
    tryCatch(
      zip::unzip(path, files = entries$filename[i], exdir = folder),
      error = function(e) stop_problem(text_saved_zip_bad())
    )
    unzipped[[kinds[i]]] <- file.path(folder, entries$filename[i])
  }

  content <- read_saved_json(unzipped$settings, limits)
  unlink(dirname(unzipped$settings), recursive = TRUE)
  if (content$about$save_type != "everything") stop_problem(text_saved_zip_bad())
  files <- list()
  for (kind in c("image", "rois", "table", "spatialdata", "metadata")) {
    saved <- content$input_files$files[[kind]]
    if (is.null(saved)) next
    if (is.null(unzipped[[kind]])) stop_problem(text_saved_zip_missing(saved_file_words()[[kind]]))
    files[[kind]] <- list(path = unzipped[[kind]], name = saved$name)
  }
  if (is.null(files$spatialdata) && (is.null(files$image) || is.null(files$rois))) stop_problem(text_saved_zip_bad())
  done <- TRUE
  list(content = content, files = files, messages = new_messages())
}

#' Read and check the JSON of saved work
#' @noRd
read_saved_json <- function(path, limits) {
  check_file_size(path, limits$settings_mb, "This file", text_saved_settings_large())
  content <- tryCatch(
    jsonlite::read_json(path, simplifyVector = FALSE),
    error = function(e) stop_problem(text_saved_not_ours())
  )
  check_saved_work(content)
}

#' Check saved work read back from a file
#'
#' The format and version are checked first; an older version is upgraded
#' (see `upgrade_saved_work()`). Then every part is checked like settings
#' made in R (see [figure_settings()]): unknown names and bad values are
#' reported together, in one problem.
#'
#' @param content The file's JSON, read with `simplifyVector = FALSE`.
#' @param steps The upgrade steps (see `saved_work_upgrades()`).
#' @return The content, complete and tidied: settings as from
#'   [figure_settings()], `project_images` as a data frame.
#' @noRd
check_saved_work <- function(content, steps = saved_work_upgrades()) {
  about <- if (is.list(content)) content$about
  if (!is.list(about) || !identical(about$format, saved_work_format())) stop_problem(text_saved_not_ours())
  version <- about$format_version
  if (!is_one(version) || !is.numeric(version) || is.na(version) || version < 1 || version != round(version)) {
    stop_problem(text_saved_not_ours())
  }
  if (version > length(steps) + 1) stop_problem(text_saved_newer(as_text(about$app_version) %|NA|% "unknown"))
  content <- upgrade_saved_work(content, steps)
  about <- content$about
  type <- about$save_type
  if (!is_one(type) || !isTRUE(type %in% saved_work_types())) stop_problem(text_saved_not_ours())

  problems <- character()
  keep <- function(checked) {
    problems <<- c(problems, checked$problems)
    checked$value
  }
  about <- list(
    format = about$format, format_version = as.integer(about$format_version),
    app_version = as_text(about$app_version), saved = as_text(about$saved), save_type = type
  )
  if (type == "style") {
    parts <- c("about", "style", "labels", "app")
    labels <- content$labels
    if (is.list(labels)) {
      extra <- setdiff(names(labels), style_label_names())
      problems <- c(problems, vapply(sprintf("labels$%s", extra), text_setting_unknown, "", USE.NAMES = FALSE))
    }
    settings <- tryCatch(
      check_figure_settings(list(style = content$style, labels = labels[intersect(names(labels), style_label_names())])),
      roiprot_problem = function(e) {
        problems <<- c(problems, conditionMessage(e))
        figure_settings()
      }
    )
    app <- content$app
    if (is.list(app)) {
      extra <- setdiff(names(app), style_app_names())
      problems <- c(problems, vapply(sprintf("app$%s", extra), text_setting_unknown, "", USE.NAMES = FALSE))
      app <- app[intersect(names(app), style_app_names())]
    }
    out <- list(
      about = about, style = settings$style, labels = settings$labels[style_label_names()],
      app = keep(check_group(app, app_setting_specs()[style_app_names()], "app"))
    )
  } else {
    parts <- c("about", "input_files", "scale", settings_groups(), "filter", "app")
    groups <- settings_groups()
    settings <- tryCatch(
      check_figure_settings(content[intersect(groups, names(content))]),
      roiprot_problem = function(e) {
        problems <<- c(problems, conditionMessage(e))
        figure_settings()
      }
    )
    input_files <- content$input_files
    if (!is.list(input_files)) input_files <- list()
    extra <- setdiff(names(input_files), c("files", "choices", "column_types"))
    problems <- c(problems, vapply(sprintf("input_files$%s", extra), text_setting_unknown, "", USE.NAMES = FALSE))
    scale <- content$scale
    if (!is.list(scale)) scale <- list()
    out <- c(
      list(
        about = about,
        input_files = list(
          files = keep(check_files_part(input_files$files)),
          choices = keep(check_group(input_files$choices, choice_specs(), "input_files$choices")),
          column_types = keep(check_column_types_part(input_files$column_types))
        ),
        scale = c(
          keep(check_group(scale[setdiff(names(scale), "project_images")], scale_specs(), "scale")),
          list(project_images = keep(check_project_images_part(scale$project_images)))
        )
      ),
      settings,
      list(
        filter = keep(check_filter_part(content$filter)),
        app = keep(check_group(content$app, app_setting_specs(), "app"))
      )
    )
  }
  extra <- setdiff(names(content), parts)
  problems <- c(problems, vapply(extra, text_setting_unknown, "", USE.NAMES = FALSE))
  if (length(problems) > 0) stop_problem(text_saved_bad(problems))
  out
}

#' Steps that bring an older saved file up to date
#'
#' Step `i` turns format version `i` into version `i + 1`, so the current
#' version is one more than the number of steps. Version 1 is the first,
#' so there are none yet. When the format changes (e.g. a setting gets a
#' new name), add a step here and raise `saved_work_version()`.
#' @noRd
saved_work_upgrades <- function() list()

#' Upgrade saved work to the current format version, one step at a time
#'
#' @param content Saved work as read from the file.
#' @param steps See `saved_work_upgrades()`.
#' @noRd
upgrade_saved_work <- function(content, steps = saved_work_upgrades()) {
  version <- as.integer(content$about$format_version)
  while (version <= length(steps)) {
    content <- steps[[version]](content)
    version <- version + 1L
    content$about$format_version <- version
  }
  content
}

# ---- checks of the parts -------------------------------------------------------

#' The app settings a style file keeps: the ratio lock
#' @noRd
style_app_names <- function() c("height_follows_image", "size_kept")

#' The app's own settings: the screen and the controls
#'
#' `height_follows_image` keeps its name from before the box became the
#' ratio lock, so older saved work needs no upgrade step.
#' @noRd
app_setting_specs <- function() {
  list(
    screen_px = spec_choice("screen image size", "2000", unname(screen_px_choices())),
    height_follows_image = spec_flag("setting for the locked ratio", TRUE),
    size_kept = spec_choice("size kept with the locked ratio", "width", c("width", "height")),
    open_sections = list(
      label = "open sections", default = character(), rule = "a list of section names",
      tidy = function(x) if (length(x) == 0) character() else unlist(x, use.names = FALSE),
      ok = function(x) is.character(x) && !anyNA(x)
    )
  )
}

#' Choices made by hand when reading the files
#' @noRd
choice_specs <- function() {
  list(
    id_source = spec_choice("source of the ROI ID", NA_character_, c("name", "class"), na_ok = TRUE),
    id_column = spec_text("feature data column with the ROI ID", NA_character_),
    feature_names = spec_choice(
      "column the protein names come from", NA_character_, names(spectronaut_name_columns), na_ok = TRUE
    ),
    log2 = spec_flag("log2 values", FALSE),
    quantity = spec_text("quantity of the Spectronaut report", NA_character_),
    image_name = spec_text("image in the QuPath project or SpatialData file", NA_character_),
    downscale = spec_positive("downsample factor"),
    pixel_size_um = spec_positive("pixel size"),
    pseudo_count = spec_number(
      "pseudo count", NA_real_, 0, Inf, na_ok = TRUE, rule = "a number of 0 or more, or NA"
    ),
    metadata_column = spec_text("column of the feature metadata with the feature names", NA_character_)
  )
}

#' The scale in use (for reading; the app does not use it to restore)
#' @noRd
scale_specs <- function() {
  list(
    source = spec_text("scale source", NA_character_),
    image_name = spec_text("image name", NA_character_),
    full_width = spec_positive("full-resolution width"),
    full_height = spec_positive("full-resolution height"),
    factor_x = spec_positive("downsample factor across"),
    factor_y = spec_positive("downsample factor up"),
    pixel_width_um = spec_positive("pixel width"),
    pixel_height_um = spec_positive("pixel height")
  )
}

spec_positive <- function(label) {
  spec_number(label, NA_real_, 0, Inf, na_ok = TRUE, above_min = TRUE, rule = "a number greater than 0, or NA")
}

check_files_part <- function(files) {
  problems <- character()
  value <- list()
  if (!is.null(files) && (!is.list(files) || (length(files) > 0 && is.null(names(files))))) {
    return(list(value = value, problems = text_setting_group_bad("input_files$files")))
  }
  extra <- setdiff(names(files), upload_file_kinds())
  problems <- vapply(sprintf("input_files$files$%s", extra), text_setting_unknown, "", USE.NAMES = FALSE)
  for (kind in upload_file_kinds()) {
    f <- files[[kind]]
    ok <- is.null(f) || (
      is.list(f) && setequal(names(f), c("name", "md5")) && is_one(f$name) && is.character(f$name) &&
        is_one(f$md5) && is.character(f$md5) && grepl("^[0-9a-f]{32}$", f$md5)
    )
    if (!ok) {
      problems <- c(problems, text_setting_bad(
        "file", paste0("input_files$files$", kind), "null, or a name and an md5 checksum"
      ))
      f <- NULL
    }
    value[kind] <- list(if (!is.null(f)) f[c("name", "md5")])
  }
  list(value = value, problems = problems)
}

#' The Filter features table's filter conditions read back (see `filter_part()`)
#' @noRd
check_filter_part <- function(rows) {
  if (length(rows) == 0) return(list(value = list(), problems = character()))
  bad <- list(value = list(), problems = text_setting_bad(
    "filter conditions", "filter",
    "a list of conditions, each with a column, a kind (below, above, further or is) and a value"
  ))
  if (!is.list(rows) || !is.null(names(rows))) return(bad)
  out <- list()
  for (row in rows) {
    if (!is.list(row) || !setequal(names(row), c("column", "op", "value"))) return(bad)
    op <- row$op
    if (!is_one(row$column) || !is.character(row$column) || !is_one(op) || !isTRUE(op %in% c(filter_ops(), "is"))) {
      return(bad)
    }
    value <- row$value
    if (op == "is") {
      value <- unlist(value, use.names = FALSE)
      if (!is.character(value) || length(value) == 0 || anyNA(value)) return(bad)
    } else {
      if (!is_one(value) || !is.numeric(value) || !is.finite(value)) return(bad)
      value <- as.numeric(value)
    }
    out <- c(out, list(filter_condition(row$column, op, value)))
  }
  list(value = out, problems = character())
}

check_column_types_part <- function(types) {
  if (length(types) == 0) return(list(value = list(), problems = character()))
  ok <- is.list(types) && !is.null(names(types)) && all(names(types) != "") && !anyDuplicated(names(types)) &&
    all(vapply(types, function(t) is_one(t) && isTRUE(t %in% c("number", "category")), logical(1)))
  if (!ok) {
    return(list(value = list(), problems = text_setting_bad(
      "number or category switches", "input_files$column_types", "a list of \"number\" or \"category\" named by feature"
    )))
  }
  list(value = types, problems = character())
}

check_project_images_part <- function(rows) {
  empty <- data.frame(
    name = character(), width = numeric(), height = numeric(), pixel_width_um = numeric(), pixel_height_um = numeric()
  )
  if (length(rows) == 0) return(list(value = empty, problems = character()))
  bad <- list(value = empty, problems = text_setting_bad(
    "QuPath project images", "scale$project_images", "a list of images, each with a name, width, height and pixel size"
  ))
  if (!is.list(rows) || !is.null(names(rows))) return(bad)
  specs <- list(
    name = spec_text("name", NA_character_), width = spec_positive("width"), height = spec_positive("height"),
    pixel_width_um = spec_positive("pixel width"), pixel_height_um = spec_positive("pixel height")
  )
  out <- list()
  for (row in rows) {
    checked <- check_group(row, specs, "scale$project_images")
    if (length(checked$problems) > 0) return(bad)
    out <- c(out, list(as.data.frame(checked$value)))
  }
  list(value = do.call(rbind, c(list(empty), out)), problems = character())
}

# ---- putting saved work back on the files ----------------------------------------

#' Fit saved work to the files uploaded now
#'
#' Compares the files with the saved fingerprints, then keeps only what
#' still fits the data: a hand choice for a table column or project image
#' that is not there, a feature, marker feature (#39), color range, legend
#' title or legend title in italics, number or category switch, or batch
#' feature that is not in the
#' data, an edited
#' label for an ROI ID that is not there, and a crop that is not inside
#' the image are left out and listed. With the same files, everything fits.
#'
#' @param content Saved work of type "settings" or "everything", from
#'   `check_saved_work()`.
#' @param parts The readers' results now: `image`, `rois`, `project`,
#'   `table`, or `spatialdata`, and `metadata` (as for `app_dataset()`).
#' @param files The fingerprints of the files now, per kind (`NULL` if
#'   not uploaded).
#' @inheritParams read_image
#'
#' @return A list: `content` (what fits) and `messages` (a note when
#'   everything is back; warnings for changed files and what was left out).
#' @noRd
fit_saved_work <- function(content, parts, files, limits = upload_limits()) {
  saved <- content$input_files
  changes <- character()
  for (kind in upload_file_kinds()) {
    was <- saved$files[[kind]]
    now <- files[[kind]]
    if (is.null(was) && is.null(now)) next
    if (!is.null(was) && !is.null(now) && identical(was$md5, now$md5)) next
    changes <- c(changes, text_file_changed(kind, was, now))
  }

  left_out <- character()
  choices <- saved$choices
  if (!is.na(choices$id_column) && !choices$id_column %in% names(parts$table$table)) {
    left_out <- c(left_out, text_left_out_id_column(choices$id_column))
    choices$id_column <- NA_character_
  }
  images <- c(parts$project$images$name, parts$spatialdata$spatialdata$image_names)
  if (!is.na(choices$image_name) && !choices$image_name %in% images) {
    left_out <- c(left_out, text_left_out_image_name(choices$image_name))
    choices$image_name <- NA_character_
  }
  if (!is.na(choices$metadata_column %||% NA) && !choices$metadata_column %in% names(parts$metadata$table)) {
    left_out <- c(left_out, text_left_out_metadata_column(choices$metadata_column))
    choices$metadata_column <- NA_character_
  }
  types <- saved$column_types
  built <- app_dataset(parts, c(app_choices(choices), list(column_types = types)), limits)
  d <- built$dataset
  features <- if (is.null(d)) character() else names(d$features)
  ids <- if (is.null(d)) character() else d$rois$id[!is.na(d$rois$id)]

  missing <- setdiff(names(types), features)
  if (length(missing) > 0) left_out <- c(left_out, text_left_out_types(missing))
  types <- types[intersect(names(types), features)]
  feature <- content$view$feature
  if (!is.na(feature) && !feature %in% features) {
    left_out <- c(left_out, text_left_out_feature(feature))
    content$view$feature <- NA_character_
  }
  marker <- content$view$marker_feature
  if (!is.na(marker) && !marker %in% features) {
    left_out <- c(left_out, text_left_out_marker(marker))
    content$view$marker_feature <- NA_character_
  }
  crop <- content$view$crop
  if (!is.null(crop)) {
    area <- if (is.null(d)) NULL else tryCatch(crop_area(d, crop), roiprot_problem = function(e) NULL)
    if (!identical(area, crop)) {
      left_out <- c(left_out, text_left_out_crop())
      content$view["crop"] <- list(NULL)
    }
  }
  missing <- setdiff(names(content$color_range), features)
  if (length(missing) > 0) left_out <- c(left_out, text_left_out_ranges(missing))
  content$color_range <- content$color_range[intersect(names(content$color_range), features)]
  missing <- setdiff(names(content$legend_titles), features)
  if (length(missing) > 0) left_out <- c(left_out, text_left_out_titles(missing))
  content$legend_titles <- content$legend_titles[intersect(names(content$legend_titles), features)]
  missing <- setdiff(content$italic_titles, features)
  if (length(missing) > 0) left_out <- c(left_out, text_left_out_italic(missing))
  content$italic_titles <- intersect(content$italic_titles, features)
  missing <- setdiff(names(content$labels$texts), ids)
  if (length(missing) > 0) left_out <- c(left_out, text_left_out_labels(missing))
  content$labels$texts <- content$labels$texts[intersect(names(content$labels$texts), ids)]
  missing <- setdiff(content$batch$features, features)
  if (length(missing) > 0) left_out <- c(left_out, text_left_out_batch(missing))
  content$batch$features <- intersect(content$batch$features, features)
  # filter conditions the feature metadata now cannot use (#21)
  usable <- usable_conditions(d$metadata, content$filter)
  if (length(usable) < length(content$filter)) {
    left_out <- c(left_out, text_left_out_filter(setdiff(content$filter, usable)))
  }
  content$filter <- usable

  content$input_files$choices <- choices
  content$input_files$column_types <- types
  messages <- new_messages()
  if (length(changes) > 0) messages <- add_message(messages, "warning", text_saved_files_changed(changes))
  if (length(left_out) > 0) messages <- add_message(messages, "warning", text_saved_left_out(left_out))
  if (nrow(messages) == 0) messages <- add_message(messages, "note", text_saved_back(content$about$saved))
  list(content = content, messages = messages)
}

#' Saved choices as `app_dataset()` takes them (`NA` means the app chooses)
#' @noRd
app_choices <- function(choices) {
  Filter(function(v) !is.na(v), choices)
}

#' The QuPath project part of saved work ("everything")
#'
#' What the app read from the project file, in the form
#' [read_qupath_project()] returns, so the scale is the same without the
#' file itself.
#'
#' @param content Checked saved work.
#' @return The part, or `NULL` when the work was saved without a project
#'   file.
#' @noRd
saved_project_part <- function(content) {
  if (is.null(content$input_files$files$project)) return(NULL)
  list(images = content$scale$project_images, messages = new_messages())
}

# ---- unsaved work --------------------------------------------------------------

#' The work, to tell whether it has changed since it was saved
#'
#' What a settings file would save, as JSON text, without what is not work:
#' the date, the files (they stay on the user's computer), the scale (it
#' comes from the files), the screen image size and the open sections (how
#' the screen looks, not the figure), and a height that follows the image
#' (it comes from the other settings). Colors are compared by their code,
#' so "white" and "#FFFFFF" (from a color picker) are the same. A pseudo
#' count of 1 is the default, the same as none: its field starts at 1.
#'
#' @param settings Complete settings, as from [figure_settings()].
#' @param app The app's own settings, as in `saved_work()`.
#' @param choices,column_types,filter As `inputs$choices`,
#'   `inputs$column_types` and `inputs$filter` in `saved_work()`.
#' @return One string; the same work gives the same string.
#' @noRd
work_state <- function(settings, app = list(), choices = list(), column_types = list(), filter = list()) {
  content <- saved_work(
    "settings", settings, app = app, inputs = list(choices = choices, column_types = column_types, filter = filter)
  )
  content <- content[c("input_files", settings_groups(), "filter", "app")]
  content$input_files$files <- NULL
  content$app <- content$app[style_app_names()]
  if (isTRUE(content$input_files$choices$pseudo_count == 1)) content$input_files$choices$pseudo_count <- NA_real_
  # with the ratio locked, the size that follows comes from the other one
  if (content$app$height_follows_image) {
    content$style[[if (content$app$size_kept == "height") "width_mm" else "height_mm"]] <- NULL
  }
  specs <- setting_specs()
  for (group in c("style", "labels")) {
    for (name in names(specs[[group]])) {
      if (isTRUE(specs[[group]][[name]]$color)) content[[group]][[name]] <- color_code(content[[group]][[name]])
    }
  }
  as.character(saved_work_json(content))
}

#' The work in saved work (settings or everything), as `work_state()`
#' gives it
#' @noRd
saved_work_state <- function(content) {
  work_state(
    content[settings_groups()], content$app,
    content$input_files$choices, content$input_files$column_types, content$filter %||% list()
  )
}
