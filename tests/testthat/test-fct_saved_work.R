test_that("settings saved and opened again are the same, with every part", {
  file <- withr::local_tempfile(fileext = ".json")
  write_saved_work(fixture_saved_work("settings"), file)
  opened <- read_saved_work(file)
  content <- opened$content

  expect_identical(settings_part(content), changed_settings())
  expect_identical(content$app, changed_app())
  expect_identical(content$about$save_type, "settings")
  expect_identical(content$about$format_version, 1L)
  expect_identical(content$about$app_version, app_version())
  expect_match(content$about$saved, "^\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}:\\d{2}Z$")
  expect_identical(content$input_files$files, c(fixture_files(), list(spatialdata = NULL, metadata = NULL)))
  expect_identical(content$input_files$choices, list(
    id_source = "name", id_column = "ROI", feature_names = NA_character_, log2 = FALSE,
    quantity = NA_character_, image_name = NA_character_, downscale = NA_real_, pixel_size_um = NA_real_,
    pseudo_count = NA_real_, metadata_column = NA_character_
  ))
  expect_identical(content$input_files$column_types, list(Actb = "category"))
  expect_identical(content$scale$factor_x, 20)
  expect_identical(content$scale$pixel_width_um, 4.5)
  expect_identical(content$scale$project_images$width, 4000)
  expect_length(opened$files, 0)
  expect_identical(opened$messages, new_messages())
})

test_that("a choice the app could not use is not saved, so the file opens again", {
  content <- saved_work("settings", figure_settings(), inputs = list(
    choices = list(downscale = 0, id_column = "ROI", id_source = NULL), column_types = list(Gls = "colour")
  ))
  expect_identical(content$input_files$choices$downscale, NA_real_)
  expect_identical(content$input_files$choices$id_column, "ROI")
  expect_identical(content$input_files$column_types, list())
  expect_identical(reopened(content)$input_files$choices, content$input_files$choices)
})

test_that("the Spectronaut choices are saved and open again", {
  content <- saved_work("settings", figure_settings(), inputs = list(
    choices = list(feature_names = "groups", log2 = TRUE, quantity = "EG.TotalQuantity (Settings)")
  ))
  expect_identical(content$input_files$choices$feature_names, "groups")
  expect_true(content$input_files$choices$log2)
  expect_identical(content$input_files$choices$quantity, "EG.TotalQuantity (Settings)")
  expect_identical(reopened(content)$input_files$choices, content$input_files$choices)
  bad <- saved_work("settings", figure_settings(), inputs = list(choices = list(feature_names = "descriptions")))
  expect_identical(bad$input_files$choices$feature_names, NA_character_)
})

test_that("the SpatialData log2 choice and its pseudo count are saved and open again", {
  content <- saved_work("settings", figure_settings(), inputs = list(choices = list(log2 = TRUE, pseudo_count = 0.5)))
  expect_true(content$input_files$choices$log2)
  expect_identical(content$input_files$choices$pseudo_count, 0.5)
  expect_identical(reopened(content)$input_files$choices, content$input_files$choices)
  # 0 is a pseudo count; a negative one is not saved
  zero <- saved_work("settings", figure_settings(), inputs = list(choices = list(pseudo_count = 0)))
  expect_identical(zero$input_files$choices$pseudo_count, 0)
  bad <- saved_work("settings", figure_settings(), inputs = list(choices = list(pseudo_count = -1)))
  expect_identical(bad$input_files$choices$pseudo_count, NA_real_)
})

test_that("a pseudo count of 1, as its field starts, is not unsaved work; another one is", {
  untouched <- work_state(figure_settings())
  expect_identical(work_state(figure_settings(), choices = list(pseudo_count = 1)), untouched)
  expect_false(identical(work_state(figure_settings(), choices = list(pseudo_count = 0.5)), untouched))
  # a file saved with 1 matches the app with the field at 1
  saved <- saved_work("settings", figure_settings(), inputs = list(choices = list(pseudo_count = 1)))
  expect_identical(saved_work_state(saved), untouched)
})

test_that("without files, settings are saved with empty file parts", {
  content <- reopened(saved_work("settings", figure_settings()))
  expect_identical(content$input_files$files, list(image = NULL, rois = NULL, project = NULL, table = NULL, spatialdata = NULL, metadata = NULL))
  expect_identical(nrow(content$scale$project_images), 0L)
  expect_identical(settings_part(content), figure_settings())
})

test_that("a style file holds only the look, and opens again the same", {
  file <- withr::local_tempfile(fileext = ".json")
  write_saved_work(fixture_saved_work("style"), file)
  json <- paste(readLines(file, encoding = "UTF-8"), collapse = "\n")
  expect_false(grepl("Vim|roi_1|Tumor|image\\.png|md5|crop|seed", json))

  content <- read_saved_work(file)$content
  expect_named(content, c("about", "style", "labels", "app"))
  expect_identical(content$about$save_type, "style")
  expect_identical(content$style, changed_settings()$style)
  expect_identical(content$labels, changed_settings()$labels[c("font", "font_size_pt", "color", "halo_color")])
  expect_identical(content$app, list(height_follows_image = FALSE, size_kept = "height"))
})

test_that("the size kept with the locked ratio is saved, and older files keep the width", {
  expect_identical(saved_work("settings", figure_settings())$app$size_kept, "width")
  for (type in c("settings", "style")) {
    json <- jsonlite::fromJSON(saved_work_json(fixture_saved_work(type)), simplifyVector = FALSE)
    expect_identical(check_saved_work(json)$app$size_kept, "height", label = type)
    # saved before the lock worked both ways: the width was kept
    json$app$size_kept <- NULL
    expect_identical(check_saved_work(json)$app$size_kept, "width", label = type)
    # a value that cannot be used is a problem
    json$app$size_kept <- "depth"
    err <- tryCatch(check_saved_work(json), roiprot_problem = function(e) conditionMessage(e))
    expect_match(err, "app$size_kept", fixed = TRUE, label = type)
  }
})

test_that("a file saved before legend titles and hiding ROIs without a value opens with their defaults", {
  content <- fixture_saved_work()
  content$legend_titles <- NULL
  content$italic_titles <- NULL
  content$style$hide_missing <- NULL
  opened <- reopened(content)
  expect_identical(opened$legend_titles, list())
  expect_identical(opened$italic_titles, character())
  expect_false(opened$style$hide_missing)
  expect_identical(opened$style$number_palette, "magma")
})

test_that("the marker is saved: its feature in a settings file, its look also in a style file (#39)", {
  s <- changed_settings()
  s$view$marker_feature <- "Gls"
  s$style$marker_shape <- "triangle"
  s$style$marker_outline_color <- NA_character_
  s$style$marker_number_palette <- "PuOr"
  s <- check_figure_settings(s)

  file <- withr::local_tempfile(fileext = ".json")
  write_saved_work(fixture_saved_work("settings", s), file)
  content <- read_saved_work(file)$content
  expect_identical(settings_part(content), s)
  expect_identical(content$view$marker_feature, "Gls")

  write_saved_work(fixture_saved_work("style", s), file)
  json <- paste(readLines(file, encoding = "UTF-8"), collapse = "\n")
  expect_false(grepl("marker_feature|Gls", json))
  content <- read_saved_work(file)$content
  expect_identical(content$style$marker_shape, "triangle")
  expect_true(is.na(content$style$marker_outline_color))
  expect_identical(content$style$marker_number_palette, "PuOr")

  # a new marker feature is unsaved work
  other <- s
  other$view$marker_feature <- "Actb"
  expect_false(identical(work_state(s), work_state(other)))
})

test_that("the units are saved with the work, not in a style file (#42)", {
  s <- changed_settings()
  s$view$marker_feature <- "Gls"
  s$view$unit <- "log2 intensity"
  s$view$marker_unit <- "log2 ratio"
  s <- check_figure_settings(s)

  file <- withr::local_tempfile(fileext = ".json")
  write_saved_work(fixture_saved_work("settings", s), file)
  content <- read_saved_work(file)$content
  expect_identical(settings_part(content), s)
  expect_identical(content$view[c("unit", "marker_unit")], list(unit = "log2 intensity", marker_unit = "log2 ratio"))

  # a style file is used with other data, where the unit could be wrong
  write_saved_work(fixture_saved_work("style", s), file)
  json <- paste(readLines(file, encoding = "UTF-8"), collapse = "\n")
  expect_false(grepl("unit|log2", json))

  # a new unit is unsaved work
  other <- s
  other$view$unit <- "z-score"
  expect_false(identical(work_state(s), work_state(other)))

  # a file saved before the units opens with none
  content <- fixture_saved_work("settings", s)
  content$view$unit <- NULL
  content$view$marker_unit <- NULL
  opened <- reopened(content)
  expect_true(is.na(opened$view$unit))
  expect_true(is.na(opened$view$marker_unit))
})

test_that("the legend titles in italics are saved with the work, not in a style file", {
  file <- withr::local_tempfile(fileext = ".json")
  for (italic in list("Vim", c("Vim", "Gls"), character())) {
    s <- changed_settings()
    s$italic_titles <- italic
    write_saved_work(fixture_saved_work("settings", s), file)
    expect_identical(read_saved_work(file)$content$italic_titles, italic)
  }
  write_saved_work(fixture_saved_work("style", changed_settings()), file)
  expect_false(grepl("italic", paste(readLines(file, encoding = "UTF-8"), collapse = "\n")))
  # a feature in italics or not is unsaved work
  other <- changed_settings()
  other$italic_titles <- character()
  expect_false(identical(work_state(changed_settings()), work_state(other)))
})

test_that("the legend's sizes are saved with the work and in a style file; older files open with today's legend (#44)", {
  s <- changed_settings()
  s$style$legend_title_size_pt <- 11
  s$style$legend_text_size_pt <- 6
  s$style$legend_bar_length_mm <- 35
  s$style$legend_bar_thickness_mm <- 2
  s <- check_figure_settings(s)
  sizes <- c("legend_title_size_pt", "legend_text_size_pt", "legend_bar_length_mm", "legend_bar_thickness_mm")

  file <- withr::local_tempfile(fileext = ".json")
  write_saved_work(fixture_saved_work("settings", s), file)
  expect_identical(settings_part(read_saved_work(file)$content), s)
  # looks, not data: a style file keeps them too
  write_saved_work(fixture_saved_work("style", s), file)
  content <- read_saved_work(file)$content
  expect_identical(unlist(content$style[sizes], use.names = FALSE), c(11, 6, 35, 2))

  # a new size is unsaved work
  other <- s
  other$style$legend_bar_length_mm <- 50
  expect_false(identical(work_state(s), work_state(other)))

  # a settings file and a style file saved before them open with today's legend
  for (type in c("settings", "style")) {
    content <- fixture_saved_work(type, s)
    content$style[sizes] <- NULL
    opened <- reopened(content)
    for (name in sizes) expect_identical(opened$style[[name]], NA_real_, label = paste(type, name))
  }
})

test_that("a file saved before the marker opens without one, with its look's defaults (#39)", {
  content <- fixture_saved_work()
  content$view$marker_feature <- NULL
  content$style[grep("^marker_", names(content$style))] <- NULL
  opened <- reopened(content)
  expect_true(is.na(opened$view$marker_feature))
  expect_identical(opened$style$marker_shape, "dot")
  expect_identical(opened$style$marker_outline_color, "grey10")
  expect_identical(opened$style$number_palette, "magma")
})

test_that("a marker feature that is not in the table now is left out and listed (#39)", {
  s <- changed_settings()
  s$view$marker_feature <- "Gls"
  content <- reopened(fixture_saved_work("settings", check_figure_settings(s)))
  table <- utils::read.csv(test_path("fixtures", "features.csv"), check.names = FALSE)
  table$Gls <- NULL
  path <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(table, path, row.names = FALSE, na = "")
  parts <- fixture_parts()
  parts$table <- read_feature_table(path)
  files <- fixture_files()
  files$table <- file_fingerprint(path, "features.csv")

  fit <- fit_saved_work(content, parts, files)
  expect_match(fit$messages$text[2], "the second feature (\"Gls\")", fixed = TRUE)
  expect_true(is.na(fit$content$view$marker_feature))
  expect_identical(fit$content$view$feature, "Vim")
  # with the same files, it stays
  same <- fit_saved_work(content, fixture_parts(), fixture_files())
  expect_identical(same$content$view$marker_feature, "Gls")
})

test_that("everything is one zip with the files, and opens again with them", {
  file <- withr::local_tempfile(fileext = ".zip")
  write_saved_work(fixture_saved_work("everything"), file, data_files = fixture_data_files(), image_format = "png")
  expect_setequal(zip::zip_list(file)$filename, c("settings.json", "image.png", "rois.geojson", "table.csv"))

  opened <- read_saved_work(file)
  withr::defer(unlink(dirname(vapply(opened$files, `[[`, "", "path")), recursive = TRUE))
  expect_named(opened$files, c("image", "rois", "table"))
  for (kind in names(opened$files)) {
    f <- opened$files[[kind]]
    expect_identical(file_fingerprint(f$path, f$name), fixture_files()[[kind]])
  }
  expect_identical(settings_part(opened$content), changed_settings())
  expect_identical(opened$content$about$save_type, "everything")

  # the files from the zip, with the project's sizes from the settings,
  # give the same dataset: everything is back
  parts <- list(
    image = read_image(opened$files$image$path), rois = read_rois(opened$files$rois$path),
    project = saved_project_part(opened$content), table = read_feature_table(opened$files$table$path)
  )
  files <- c(
    lapply(opened$files, function(f) file_fingerprint(f$path, f$name)),
    list(project = opened$content$input_files$files$project)
  )
  fit <- fit_saved_work(opened$content, parts, files)
  expect_identical(fit$messages$level, "note")
  expect_match(fit$messages$text, "^Your saved work is back \\(saved \\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2} UTC\\)\\.$")
  expect_identical(fit$content, opened$content)
  p <- fixture_parts()
  expect_identical(
    app_dataset(parts, list(column_types = list(Actb = "category")))$dataset$scale,
    build_dataset(p$image, p$rois, p$project, p$table)$scale
  )
})

test_that("a JPEG and a TSV keep their kind of name in the zip", {
  expect_identical(zip_entry_name("image", "slide.JPG", "jpeg"), "image.jpg")
  expect_identical(zip_entry_name("image", "slide.tiff", "tiff"), "image.tif")
  expect_identical(zip_entry_name("table", "values.TSV"), "table.tsv")
  expect_identical(zip_entry_name("table", "values"), "table.csv")
  expect_identical(zip_entry_name("rois", "rois.json"), "rois.geojson")
})

test_that("no saved file holds a folder path", {
  fixtures <- normalizePath(test_path("fixtures"))
  holds_path <- function(text) {
    grepl(fixtures, text, fixed = TRUE) || grepl(normalizePath(tempdir()), text, fixed = TRUE) ||
      grepl("made/up/path", text, fixed = TRUE) || grepl("file:", text, fixed = TRUE)
  }
  for (type in c("settings", "style")) {
    file <- withr::local_tempfile(fileext = ".json")
    write_saved_work(fixture_saved_work(type), file)
    expect_false(holds_path(paste(readLines(file, encoding = "UTF-8"), collapse = "\n")))
  }
  file <- withr::local_tempfile(fileext = ".zip")
  write_saved_work(fixture_saved_work("everything"), file, data_files = fixture_data_files())
  expect_false(any(grepl("/", zip::zip_list(file)$filename)))
  folder <- withr::local_tempdir()
  zip::unzip(file, files = "settings.json", exdir = folder)
  expect_false(holds_path(paste(readLines(file.path(folder, "settings.json"), encoding = "UTF-8"), collapse = "\n")))
  # the project file itself is never in the zip
  expect_false(any(grepl("qpproj", zip::zip_list(file)$filename)))
})

test_that("everything over the limit is not kept, and the problem suggests settings only", {
  limits <- upload_limits()
  limits$saved_mb <- 0.001
  file <- withr::local_tempfile(fileext = ".zip")
  expect_error(
    write_saved_work(fixture_saved_work("everything"), file, data_files = fixture_data_files(), limits = limits),
    "Please save settings only", class = "roiprot_problem"
  )
  expect_false(file.exists(file))
  expect_error(
    write_saved_work(fixture_saved_work("everything"), file, data_files = list()),
    "please upload the image and the ROI file (or the SpatialData file) first", fixed = TRUE, class = "roiprot_problem"
  )
})

test_that("saved work over its limit is stopped with a message saying what to do", {
  file <- withr::local_tempfile(fileext = ".zip")
  write_saved_work(fixture_saved_work("everything"), file, data_files = fixture_data_files())
  limits <- upload_limits()
  limits$saved_mb <- 0.001
  expect_error(read_saved_work(file, limits), "Please open the settings-only file instead", class = "roiprot_problem")
})

test_that("an older format version is upgraded, one step at a time", {
  json <- jsonlite::fromJSON(saved_work_json(fixture_saved_work()), simplifyVector = FALSE)
  # a made-up format version 1, in which the figure width was "width"
  old <- json
  old$style$width <- old$style$width_mm
  old$style$width_mm <- NULL
  steps <- list(function(x) {
    x$style$width_mm <- x$style$width
    x$style$width <- NULL
    x
  })
  upgraded <- check_saved_work(old, steps = steps)
  expect_identical(upgraded$about$format_version, 2L)
  expect_identical(upgraded$style$width_mm, 120)
  expect_identical(settings_part(upgraded), changed_settings())

  # without the step, the old name is not known
  expect_error(check_saved_work(old), "style$width", fixed = TRUE, class = "roiprot_problem")
  # a version from a newer app
  newer <- json
  newer$about$format_version <- 2
  expect_error(check_saved_work(newer), "saved with a newer version of the app", class = "roiprot_problem")
})

test_that("bad values in a saved file are reported together", {
  json <- jsonlite::fromJSON(saved_work_json(fixture_saved_work()), simplifyVector = FALSE)
  json$style$width_mm <- -5
  json$view$feature <- 3
  json$style$colour <- "red"
  json$input_files$files$table$md5 <- "not a checksum"
  json$app$screen_px <- "123"
  json$extra <- 1
  err <- tryCatch(check_saved_work(json), roiprot_problem = function(e) conditionMessage(e))
  expect_match(err, "^This saved work could not be opened")
  for (part in c("style$width_mm", "view$feature", "style$colour", "input_files$files$table", "app$screen_px", "\"extra\"")) {
    expect_match(err, part, fixed = TRUE)
  }
})

test_that("a broken or wrong file gives a calm problem, not a crash", {
  json_file <- function(text) {
    file <- withr::local_tempfile(fileext = ".json", .local_envir = parent.frame(2))
    writeLines(text, file)
    file
  }
  content <- fixture_saved_work()
  settings_json <- function(type) {
    x <- content
    x$about$save_type <- type
    as.character(saved_work_json(x))
  }
  zip_of <- function(files, root) {
    file <- withr::local_tempfile(fileext = ".zip", .local_envir = parent.frame(2))
    zip::zip(file, files, root = root, mode = "mirror")
    file
  }
  folder <- withr::local_tempdir()
  writeLines(settings_json("everything"), file.path(folder, "settings.json"))
  writeLines("a note", file.path(folder, "notes.txt"))
  dir.create(file.path(folder, "inner"))
  file.copy(test_path("fixtures", "image.png"), file.path(folder, "inner", "image.png"))
  file.copy(test_path("fixtures", "image.png"), file.path(folder, "image.png"))
  file.copy(test_path("fixtures", "rois.geojson"), file.path(folder, "rois.geojson"))
  settings_folder <- withr::local_tempdir()
  writeLines(settings_json("settings"), file.path(settings_folder, "settings.json"))
  empty <- withr::local_tempfile(fileext = ".json")
  file.create(empty)

  cases <- list(
    "a table" = list(test_path("fixtures", "features.csv"), "not saved work from the ROI Protein Browser"),
    "an empty file" = list(empty, "is empty"),
    "other JSON" = list(json_file("{\"a\": 1}"), "not saved work from the ROI Protein Browser"),
    "a JSON list" = list(json_file("[1, 2]"), "not saved work from the ROI Protein Browser"),
    "cut-off JSON" = list(json_file(substr(settings_json("settings"), 1, 200)), "not saved work"),
    "an unknown save type" = list(json_file(settings_json("pictures")), "not saved work"),
    "everything without its zip" = list(json_file(settings_json("everything")), "zip file is not saved work"),
    "a zip with another file" = list(
      zip_of(c("settings.json", "image.png", "rois.geojson", "notes.txt"), folder), "zip file is not saved work"
    ),
    "a zip with a folder" = list(
      zip_of(c("settings.json", "inner/image.png", "rois.geojson"), folder), "zip file is not saved work"
    ),
    "a zip without settings" = list(zip_of(c("image.png", "rois.geojson"), folder), "zip file is not saved work"),
    "a zip with a settings-only file" = list(zip_of("settings.json", settings_folder), "zip file is not saved work"),
    "a zip without the table" = list(
      zip_of(c("settings.json", "image.png", "rois.geojson"), folder), "should hold the feature data"
    )
  )
  for (name in names(cases)) {
    result <- read_safely(read_saved_work(cases[[name]][[1]]))
    expect_identical(result$messages$level, "problem", label = name)
    expect_match(result$messages$text, cases[[name]][[2]], label = name)
    expect_false(grepl("Details", result$messages$text), label = name)
  }
})

test_that("with the same files everything is back, also when a file was renamed", {
  content <- reopened(fixture_saved_work())
  files <- fixture_files()
  files$table$name <- "features_renamed.csv"
  fit <- fit_saved_work(content, fixture_parts(), files)
  expect_identical(fit$messages$level, "note")
  expect_identical(fit$content, content)
})

test_that("a changed table gives a warning, and what does not fit is listed and left out", {
  content <- reopened(fixture_saved_work())
  content$labels$texts$roi_99 <- "Gone"
  # a new version of the table, without Vim
  table <- utils::read.csv(test_path("fixtures", "features.csv"), check.names = FALSE)
  table$Vim <- NULL
  path <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(table, path, row.names = FALSE, na = "")
  parts <- fixture_parts()
  parts$table <- read_feature_table(path)
  files <- fixture_files()
  files$table <- file_fingerprint(path, "features.csv")

  fit <- fit_saved_work(content, parts, files)
  expect_identical(fit$messages$level, c("warning", "warning"))
  expect_identical(fit$messages$text[1], paste(
    "Some files are not the same as when the work was saved: the feature data \"features.csv\" has changed.",
    "Everything that still fits them was put back."
  ))
  expect_identical(fit$messages$text[2], paste(
    "Not put back, because it does not fit the files now: the feature shown (\"Vim\");",
    "the color range for \"Vim\"; the legend title for \"Vim\"; the legend title in italics for \"Vim\";",
    "the label text for ROI \"roi_99\";",
    "the features for several figures \"Vim\"."
  ))
  expect_true(is.na(fit$content$view$feature))
  expect_identical(fit$content$view$crop, content$view$crop)
  expect_named(fit$content$color_range, "Actb")
  expect_identical(fit$content$legend_titles, list(Actb = "Actin"))
  expect_identical(fit$content$italic_titles, character())
  expect_named(fit$content$labels$texts, c("roi_1", "roi_2"))
  expect_identical(fit$content$batch$features, "Grade")
  expect_identical(fit$content$input_files$column_types, list(Actb = "category"))
  expect_identical(fit$content$style, content$style)
})

test_that("missing, new and renamed files are named in the warning", {
  content <- reopened(fixture_saved_work())
  parts <- fixture_parts()
  parts$project <- NULL
  files <- fixture_files()
  files$project <- NULL
  files$image <- file_fingerprint(test_path("fixtures", "image.jpg"))
  fit <- fit_saved_work(content, parts, files)
  expect_match(fit$messages$text[1], "the image is now \"image.jpg\" (saved with \"image.png\")", fixed = TRUE)
  expect_match(fit$messages$text[1], "no QuPath project file now (saved with \"project.qpproj\")", fixed = TRUE)

  saved <- reopened(saved_work("settings", figure_settings(), inputs = list(files = fixture_files()[c("image", "rois")])))
  fit <- fit_saved_work(saved, fixture_parts(), fixture_files())
  expect_match(fit$messages$text, "the feature data \"features.csv\" was not used when saving", fixed = TRUE)
})

test_that("hand choices, switches and a crop that do not fit are left out", {
  content <- reopened(fixture_saved_work())
  content$input_files$choices$image_name <- "another slide"
  content$input_files$column_types$Lost <- "category"
  parts <- fixture_parts()
  names(parts$table$table)[names(parts$table$table) == "ROI"] <- "Sample"
  # a smaller image: the crop reaches past it
  parts$image <- fake_image(100, 100)
  fit <- fit_saved_work(content, parts, fixture_files())
  # the files are the same (only the parts changed here), so one warning
  expect_identical(fit$messages$level, "warning")
  left <- fit$messages$text
  expect_match(left, "the feature data column for the ROI ID (\"ROI\")", fixed = TRUE)
  expect_match(left, "the image in the QuPath project (\"another slide\")", fixed = TRUE)
  expect_match(left, "number or category for \"Lost\"", fixed = TRUE)
  expect_match(left, "the crop (it does not fit inside the image)", fixed = TRUE)
  expect_true(is.na(fit$content$input_files$choices$id_column))
  expect_null(fit$content$view$crop)
  expect_identical(fit$content$input_files$column_types, list(Actb = "category"))
})

test_that("a long list of left-out items is shortened", {
  expect_identical(quoted_examples(c("a", "b")), "\"a\", \"b\"")
  expect_identical(quoted_examples(letters[1:7]), "\"a\", \"b\", \"c\", \"d\", \"e\" and 2 more")
})

# ---- unsaved work --------------------------------------------------------------

test_that("work_state() is the same for the same work, also after it is saved and opened again", {
  content <- fixture_saved_work("settings")
  state <- work_state(changed_settings(), changed_app(), list(id_source = "name", id_column = "ROI"), list(Actb = "category"))
  expect_type(state, "character")
  expect_length(state, 1)
  expect_identical(saved_work_state(content), state)
  expect_identical(saved_work_state(reopened(content)), state)
  everything <- fixture_saved_work("everything")
  expect_identical(saved_work_state(reopened(everything)), state)
})

test_that("work_state() counts the settings, the choices and the switches", {
  base <- work_state(changed_settings(), changed_app())
  other <- changed_settings()
  other$style$number_palette <- "viridis"
  expect_false(identical(work_state(other, changed_app()), base))
  other <- changed_settings()
  other$labels$texts$roi_1 <- "Tumor B"
  expect_false(identical(work_state(other, changed_app()), base))
  other <- changed_settings()
  other$legend_titles$Vim <- "Vimentin"
  expect_false(identical(work_state(other, changed_app()), base))
  other <- changed_settings()
  other$style$hide_missing <- FALSE
  expect_false(identical(work_state(other, changed_app()), base))
  expect_false(identical(work_state(changed_settings(), changed_app(), choices = list(id_column = "ROI")), base))
  expect_false(identical(work_state(changed_settings(), changed_app(), column_types = list(Gls = "category")), base))
  # a choice the app made on its own (NA) is not work
  expect_identical(work_state(changed_settings(), changed_app(), choices = list(id_column = NA_character_)), base)
})

test_that("work_state() leaves out the date, the files, the screen and a height that follows the image", {
  content <- fixture_saved_work("settings")
  later <- content
  later$about$saved <- "2030-01-01T00:00:00Z"
  later$input_files$files <- list(image = NULL, rois = NULL, project = NULL, table = NULL, spatialdata = NULL, metadata = NULL)
  later$scale <- NULL
  later$app$screen_px <- "4000"
  later$app$open_sections <- character()
  expect_identical(saved_work_state(later), saved_work_state(content))

  follows <- function(height) {
    s <- figure_settings(style = list(height_mm = height))
    work_state(s, list(height_follows_image = TRUE))
  }
  expect_identical(follows(90), follows(120))
  typed <- function(height) {
    s <- figure_settings(style = list(height_mm = height))
    work_state(s, list(height_follows_image = FALSE))
  }
  expect_false(identical(typed(90), typed(120)))
  expect_false(identical(typed(90), follows(90)))
  # with the height kept, the width is the one that follows
  height_kept <- function(width, height) {
    s <- figure_settings(style = list(width_mm = width, height_mm = height))
    work_state(s, list(height_follows_image = TRUE, size_kept = "height"))
  }
  expect_identical(height_kept(100, 90), height_kept(150, 90))
  expect_false(identical(height_kept(100, 90), height_kept(100, 120)))
})

test_that("whole numbers from the browser give the same state as the defaults", {
  s <- figure_settings()
  typed <- s
  typed$style$dpi <- as.integer(s$style$dpi)
  typed$style$width_mm <- as.integer(s$style$width_mm)
  expect_identical(work_state(typed), work_state(s))
})

test_that("work_state() compares colors by their code", {
  named <- figure_settings(style = list(background_color = "black", missing_color = "grey60"), labels = list(color = "white"))
  coded <- figure_settings(style = list(background_color = "#000000", missing_color = "#999999"), labels = list(color = "#FFFFFF"))
  expect_identical(work_state(coded), work_state(named))
  expect_false(identical(work_state(figure_settings(style = list(background_color = "#00000080"))), work_state(named)))
  expect_identical(color_code(NA_character_), NA_character_)
})

# ---- feature metadata and its filter (#21) ----

# The made-up files with a Spectronaut report and feature metadata
metadata_parts <- function() {
  p <- fixture_parts()
  p$table <- read_feature_table(test_path("fixtures", "spectronaut_report.tsv"))
  p$metadata <- read_feature_metadata(test_path("fixtures", "feature_metadata.csv"))
  p
}
metadata_files <- function() {
  fixture_files(c(
    image = "image.png", rois = "rois.geojson", project = "project.qpproj", table = "spectronaut_report.tsv",
    metadata = "feature_metadata.csv"
  ))
}
saved_filter <- function() {
  list(
    filter_condition("p-value", "below", 0.05), filter_condition("log2 fold change", "further", 1),
    filter_condition("Pathway", "is", "Cytoskeleton"), filter_condition("Pathway", "is", c("Cytoskeleton", "Other"))
  )
}
metadata_saved_work <- function(type = "settings", filter = saved_filter()) {
  p <- metadata_parts()
  saved_work(
    type, figure_settings(view = list(feature = "Vim")),
    inputs = list(
      files = metadata_files(), choices = list(metadata_column = "Protein group"), project_images = p$project$images,
      filter = filter
    ),
    dataset = build_dataset(p$image, p$rois, p$project, p$table, metadata = p$metadata)
  )
}

test_that("the feature metadata, its ID column and the filter are saved and read back (#21)", {
  content <- reopened(metadata_saved_work())
  expect_identical(content$input_files$files$metadata, metadata_files()$metadata)
  expect_identical(content$input_files$choices$metadata_column, "Protein group")
  # one value kept stays a list in the JSON, and comes back the same
  expect_identical(content$filter, saved_filter())
  json <- as.character(saved_work_json(metadata_saved_work()))
  expect_match(json, "\"value\": [\"Cytoskeleton\"]", fixed = TRUE)
  # a style file has no filter
  expect_null(reopened(metadata_saved_work("style"))$filter)
})

test_that("saved work from before #21 opens, with no filter and no metadata", {
  content <- metadata_saved_work()
  content$filter <- NULL
  content$input_files$files$metadata <- NULL
  content$input_files$choices$metadata_column <- NULL
  back <- reopened(content)
  expect_identical(back$filter, list())
  expect_null(back$input_files$files$metadata)
  expect_identical(back$input_files$choices$metadata_column, NA_character_)
})

test_that("filter conditions that cannot be read are a calm problem", {
  for (bad in list(
    list(list(column = "p", op = "between", value = 1)), list(list(column = "p", op = "below", value = "a")),
    list(list(column = "p", op = "is", value = list())), list(list(column = "p", op = "below")), list(a = 1)
  )) {
    json <- jsonlite::fromJSON(saved_work_json(metadata_saved_work()), simplifyVector = FALSE)
    json$filter <- bad
    expect_error(check_saved_work(json), "filter", class = "roiprot_problem")
  }
})

test_that("Everything keeps the feature metadata in the zip, and brings it back", {
  file <- withr::local_tempfile(fileext = ".zip")
  data_files <- list(
    image = test_path("fixtures", "image.png"), rois = test_path("fixtures", "rois.geojson"),
    table = test_path("fixtures", "spectronaut_report.tsv"), metadata = test_path("fixtures", "feature_metadata.csv")
  )
  write_saved_work(metadata_saved_work("everything"), file, data_files)
  expect_setequal(zip::zip_list(file)$filename, c("settings.json", "image.png", "rois.geojson", "table.tsv", "metadata.csv"))
  opened <- read_saved_work(file)
  expect_named(opened$files, c("image", "rois", "table", "metadata"))
  expect_identical(opened$files$metadata$name, "feature_metadata.csv")
  expect_identical(unname(tools::md5sum(opened$files$metadata$path)), metadata_files()$metadata$md5)
  expect_identical(opened$content$filter, saved_filter())
})

test_that("filter conditions and an ID column that do not fit the feature metadata now are left out", {
  content <- reopened(metadata_saved_work(filter = c(saved_filter(), list(filter_condition("q-value", "below", 0.1)))))
  content$input_files$choices$metadata_column <- "Nope"
  fit <- fit_saved_work(content, metadata_parts(), metadata_files())
  expect_identical(fit$content$filter, saved_filter())
  expect_identical(fit$content$input_files$choices$metadata_column, NA_character_)
  left <- fit$messages$text[fit$messages$level == "warning"]
  expect_match(left, "the filter conditions \"q-value below 0.1\"", fixed = TRUE)
  expect_match(left, "the feature metadata column with the feature names (\"Nope\")", fixed = TRUE)

  # without the feature metadata now: no condition fits, and the file is missed
  p <- metadata_parts()
  p$metadata <- NULL
  files <- metadata_files()
  files$metadata <- NULL
  fit <- fit_saved_work(reopened(metadata_saved_work()), p, files)
  expect_identical(fit$content$filter, list())
  expect_match(fit$messages$text[1], "no feature metadata now", fixed = TRUE)
})

test_that("a changed filter is unsaved work", {
  s <- figure_settings()
  expect_identical(work_state(s), work_state(s, filter = list()))
  expect_false(identical(work_state(s), work_state(s, filter = saved_filter())))
  content <- reopened(metadata_saved_work())
  expect_identical(saved_work_state(content), work_state(
    content[settings_groups()], content$app, content$input_files$choices, content$input_files$column_types, saved_filter()
  ))
})
