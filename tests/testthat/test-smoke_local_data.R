# Local smoke check on the real files in local-data/.
#
# The real data is unpublished. This file only runs on the author's computer
# (it is skipped when local-data/ is missing, e.g. during devtools::check()).
# It finds files by type, never by name, makes no snapshots, and prints only
# pass/fail, counts and timings: never file names, ROI or feature names,
# values, or the readers' message texts (they can quote names).

local_data <- test_path("..", "..", "local-data")

real_files <- function(pattern) {
  files <- list.files(local_data, pattern = pattern, ignore.case = TRUE, full.names = TRUE)
  empty <- file.size(files) == 0
  if (any(empty)) message(sprintf("smoke: %d empty file(s) of this type skipped", sum(empty)))
  files[!empty]
}

# The real tables, those whose rows link to the ROIs of the first ROI file
# first (local-data/ can hold a table of another sample), the smallest first
# (the app checks upload the first one; a precursor report is large).
# Worked out once per run.
linked_tables <- local({
  found <- NULL
  function() {
    if (!is.null(found)) return(found)
    tables <- real_files("\\.(csv|tsv|txt)$")
    rois_files <- real_files("\\.geojson$")
    if (length(tables) > 1 && length(rois_files) > 0) {
      rois <- read_rois(rois_files[1])$rois
      linked <- vapply(tables, function(path) {
        table <- read_feature_table(path)
        match <- if (identical(table$format, "spectronaut")) "piece" else "exact"
        !identical(find_roi_id(rois, table$table, match = match)$status, "needs a choice")
      }, logical(1))
      if (any(!linked)) message(sprintf("smoke: %d table(s) that do not link to the ROIs put last", sum(!linked)))
      tables <- tables[order(!linked, file.size(tables))]
    }
    found <<- tables
    tables
  }
})

# Build the dataset; with several project images, use the one whose shape
# fits (names are not printed).
smoke_dataset <- function(image, rois, project, table) {
  d <- build_dataset(image, rois, project, table)
  if (identical(d$scale$status, "choose image")) {
    for (name in project$images$name) {
      try_d <- build_dataset(image, rois, project, table, image_name = name)
      if (try_d$scale$status == "ok") return(try_d)
    }
  }
  d
}

smoke_read <- function(reader, path) {
  seconds <- system.time(res <- read_safely(reader(path)))[["elapsed"]]
  levels <- table(factor(res$messages$level, levels = message_levels))
  list(
    res = res,
    seconds = seconds,
    counts = sprintf("%d notes, %d warnings, %d problems", levels[["note"]], levels[["warning"]], levels[["problem"]])
  )
}

test_that("smoke: real images are read and match their header size", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  files <- real_files("\\.(png|jpe?g|tiff?)$")
  skip_if(length(files) == 0, "no real images")
  for (i in seq_along(files)) {
    s <- smoke_read(read_image, files[i])
    header <- image_header(files[i])
    expect_false("problem" %in% s$res$messages$level)
    expect_s3_class(s$res$image, "nativeRaster")
    expect_identical(c(s$res$width, s$res$height), as.integer(c(header$width, header$height)))
    message(sprintf(
      "smoke image %d: %.1f million pixels, read in %.2f s; %s",
      i, header$width * header$height / 1e6, s$seconds, s$counts
    ))
    rm(s)
    gc()
  }
})

test_that("smoke: real ROI files are read", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  files <- real_files("\\.geojson$")
  skip_if(length(files) == 0, "no real GeoJSON files")
  for (i in seq_along(files)) {
    s <- smoke_read(read_rois, files[i])
    expect_false("problem" %in% s$res$messages$level)
    expect_s3_class(s$res$rois, "sf")
    expect_gt(nrow(s$res$rois), 0)
    expect_identical(nrow(s$res$measurements), nrow(s$res$rois))
    holes <- sum(vapply(sf::st_geometry(s$res$rois), function(g) {
      if (inherits(g, "POLYGON")) length(g) > 1 else any(lengths(g) > 1)
    }, logical(1)))
    message(sprintf(
      paste(
        "smoke ROI file %d: %d ROIs (%d with a hole, %d in several parts),",
        "%d not drawn, %d QuPath measurements, read in %.2f s; %s"
      ),
      i, nrow(s$res$rois), holes, sum(sf::st_geometry_type(s$res$rois) == "MULTIPOLYGON"),
      nrow(s$res$not_drawn), ncol(s$res$measurements), s$seconds, s$counts
    ))
  }
})

test_that("smoke: real QuPath project files are read, with no folder paths kept", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  files <- real_files("\\.qpproj$")
  skip_if(length(files) == 0, "no real project files")
  for (i in seq_along(files)) {
    s <- smoke_read(read_qupath_project, files[i])
    images <- s$res$images
    expect_false("problem" %in% s$res$messages$level)
    expect_gt(nrow(images), 0)
    expect_false(anyNA(images[c("width", "height", "pixel_width_um")]))
    text <- c(unlist(images), unlist(s$res$messages))
    expect_false(any(grepl("file:|/|\\\\", text)))
    message(sprintf(
      "smoke project file %d: %d images, all with size and pixel size: %s, read in %.2f s; %s",
      i, nrow(images), !anyNA(images[c("width", "height", "pixel_width_um")]), s$seconds, s$counts
    ))
  }
})

test_that("smoke: real feature tables are read", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  files <- real_files("\\.(csv|tsv|txt)$")
  skip_if(length(files) == 0, "no real tables")
  for (i in seq_along(files)) {
    s <- smoke_read(read_feature_table, files[i])
    types <- s$res$column_types
    expect_false("problem" %in% s$res$messages$level)
    expect_gt(nrow(s$res$table), 0)
    expect_gt(sum(types == "number"), 0)
    message(sprintf(
      "smoke table %d: %d rows, %d number and %d category columns, %.1f%% missing, read in %.2f s; %s",
      i, nrow(s$res$table), sum(types == "number"), sum(types == "category"),
      100 * mean(is.na(s$res$table)), s$seconds, s$counts
    ))
  }
})

test_that("smoke: a dataset is built from the real files, and the ROIs line up", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  images <- real_files("\\.(png|jpe?g|tiff?)$")
  rois_files <- real_files("\\.geojson$")
  projects <- real_files("\\.qpproj$")
  tables <- linked_tables()
  skip_if(length(images) == 0 || length(rois_files) == 0, "no real image or GeoJSON file")
  rois <- read_rois(rois_files[1])
  project <- if (length(projects) > 0) read_qupath_project(projects[1])
  table <- if (length(tables) > 0) read_feature_table(tables[1])
  for (i in seq_along(images)) {
    image <- read_image(images[i])
    seconds <- system.time(d <- smoke_dataset(image, rois, project, table))[["elapsed"]]
    expect_false("problem" %in% d$messages$level)
    expect_identical(d$needs, character())
    expect_identical(d$scale$status, "ok")
    expect_true(factors_agree(d$scale$factor_x, d$scale$factor_y, d$image$width, d$image$height))
    outside <- rois_outside(d$rois, d$image$width, d$image$height)
    expect_identical(length(outside), 0L)
    expect_identical(nrow(d$features), nrow(d$rois))
    levels <- table(factor(d$messages$level, levels = message_levels))
    message(sprintf(
      paste(
        "smoke dataset %d: ROI ID %s, scale %s (width and height agree: %s), %d of %d ROIs",
        "with a table row, %d table rows without an ROI, %d ROIs outside the image,",
        "%d features, built in %.2f s; %d notes, %d warnings"
      ),
      i, d$id$status, d$scale$status,
      isTRUE(factors_agree(d$scale$factor_x, d$scale$factor_y, d$image$width, d$image$height)),
      sum(!is.na(d$rois$id)) - length(d$matching$rois_without_row), nrow(d$rois),
      length(d$matching$rows_without_roi), length(outside), ncol(d$features), seconds,
      levels[["note"]], levels[["warning"]]
    ))
    rm(image, d)
    gc()
  }
})

test_that("smoke: each quantity of a Spectronaut report with several is built, with an ROI's details (#33)", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  images <- real_files("\\.(png|jpe?g|tiff?)$")
  rois_files <- real_files("\\.geojson$")
  projects <- real_files("\\.qpproj$")
  skip_if(length(images) == 0 || length(rois_files) == 0, "no real image or GeoJSON file")
  tables <- Filter(function(t) identical(t$format, "spectronaut") && length(t$quantities) > 1, lapply(linked_tables(), read_feature_table))
  skip_if(length(tables) == 0, "no real Spectronaut report with several quantities")
  image <- read_image(images[1])
  rois <- read_rois(rois_files[1])
  project <- if (length(projects) > 0) read_qupath_project(projects[1])
  for (i in seq_along(tables)) {
    message(sprintf("smoke report %d: %.0f MB in memory once read", i, as.numeric(utils::object.size(tables[[i]])) / 2^20))
    for (quantity in names(tables[[i]]$quantities)) {
      seconds <- system.time(d <- build_dataset(image, rois, project, tables[[i]], quantity = quantity))[["elapsed"]]
      expect_identical(d$table$quantity, quantity)
      expect_false("problem" %in% d$messages$level)
      expect_identical(d$needs, character())
      linked <- which(!is.na(d$rois$id))[1]
      summary_s <- system.time(summary <- roi_summary(d, d$rois$id[linked]))[["elapsed"]]
      message(sprintf(
        "smoke report %d, a %s quantity: %d features, %d of %d ROIs with a row, built in %.2f s; an ROI's details in %.2f s",
        i, tables[[i]]$quantities[[quantity]]$level, sum(!names(d$features) %in% d$measurements),
        sum(!is.na(d$rois$id)) - length(d$matching$rois_without_row), nrow(d$rois), seconds, summary_s
      ))
    }
  }
})

test_that("smoke: figures are drawn from the real files, and the stand-in lands where the image is", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  images <- real_files("\\.(png|jpe?g|tiff?)$")
  rois_files <- real_files("\\.geojson$")
  projects <- real_files("\\.qpproj$")
  tables <- linked_tables()
  skip_if(length(images) == 0 || length(rois_files) == 0, "no real image or GeoJSON file")
  rois <- read_rois(rois_files[1])
  project <- if (length(projects) > 0) read_qupath_project(projects[1])
  table <- if (length(tables) > 0) read_feature_table(tables[1])
  for (i in seq_along(images)) {
    d <- smoke_dataset(read_image(images[i]), rois, project, table)
    expect_identical(d$needs, character())
    # the first three number features and the first category feature, by position
    numbers <- which(d$column_types == "number")[1:3]
    categories <- which(d$column_types == "category")[1]
    picked <- c(numbers, categories)
    features <- names(d$features)[picked[!is.na(picked)]]
    image_s <- system.time(image <- figure_image(d, figure_settings(), width_px = 2126))[["elapsed"]]
    for (j in seq_along(features)) {
      s <- figure_settings(
        view = list(feature = features[j]),
        labels = list(show = if (j == 1) "id and value" else "none")
      )
      draw_s <- system.time({
        fig <- make_figure(d, s, image)
        draw_figure(fig, width_mm = 180, height_mm = 150)
      })[["elapsed"]]
      messages <- figure_messages(d, s)
      expect_false("problem" %in% messages$level)
      message(sprintf(
        "smoke figure %d.%d: %s feature, labels %s, made and drawn in %.2f s; %d figure messages",
        i, j, d$column_types[[features[j]]], s$labels$show, draw_s, nrow(messages)
      ))
    }
    s <- figure_settings(view = list(feature = features[1]))
    check_s <- system.time({
      real <- girafe_html(make_figure(d, s, image), 180, 150)
      linked <- girafe_html(make_figure(d, s, stand_in_image(image)), 180, 150)
      same <- identical(html_layout(real), html_layout(linked))
    })[["elapsed"]]
    expect_true(same)
    message(sprintf(
      "smoke figure %d: image part %d px wide made in %.2f s; stand-in lands where the image is: %s (%.2f s)",
      i, dim(image$image)[2], image_s, same, check_s
    ))
    rm(d, image, real, linked)
    gc()
  }
})

test_that("smoke: the app loads the real files and draws features, with the image by link", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  images <- real_files("\\.(png|jpe?g|tiff?)$")
  rois_files <- real_files("\\.geojson$")
  projects <- real_files("\\.qpproj$")
  tables <- linked_tables()
  skip_if(length(images) == 0 || length(rois_files) == 0, "no real image or GeoJSON file")
  # feature names are used to pick features, never printed
  features <- if (length(tables) > 0) names(read_feature_table(tables[1])$table)[-1]
  # the smallest and the largest image
  sizes <- file.size(images)
  picked <- unique(c(which.min(sizes), which.max(sizes)))

  for (i in picked) {
    app <- start_app()
    upload_s <- system.time({
      app$upload_file(`upload-image` = images[i], timeout_ = 120000)
      app$upload_file(`upload-rois` = rois_files[1], timeout_ = 60000)
      if (length(projects) > 0) app$upload_file(`upload-project` = projects[1], timeout_ = 60000)
      if (length(tables) > 0) app$upload_file(`upload-table` = tables[1], timeout_ = 60000)
      app$wait_for_idle(timeout = 60000)
    })[["elapsed"]]
    # with several project images, pick the one whose shape fits
    if (is_shown(app, "dataset-image_name")) {
      for (name in read_qupath_project(projects[1])$images$name) {
        app$set_inputs(`dataset-image_name` = name, timeout_ = 60000)
        if (figure_roi_count(app) > 0) break
      }
    }
    problems <- app$get_js("document.querySelectorAll('.roiprot-problem').length")
    expect_identical(problems, 0L)
    expect_true(app$get_value(export = "figure-image_by_link"))
    expect_match(figure_image_href(app), "^session/[0-9a-f]+/dataobj/figure-screen_image\\?")
    rois_drawn <- figure_roi_count(app)
    expect_gt(rois_drawn, 0)

    change_s <- vapply(features[2:3][!is.na(features[2:3])], function(feature) {
      system.time(app$set_inputs(`figure-feature` = feature, timeout_ = 60000))[["elapsed"]]
    }, numeric(1))
    expect_identical(app$get_value(export = "figure-image_links"), 1L)
    expect_identical(image_downloads(app), 1L)
    message(sprintf(
      paste(
        "smoke app, image %d: uploaded and drawn in %.1f s; %d ROI and label shapes with an ID;",
        "image by link, downloaded once; %d feature changes in %s s; %d problems shown"
      ),
      i, upload_s, rois_drawn, length(change_s), paste(sprintf("%.2f", change_s), collapse = ", "), problems
    ))
    app$stop()
    gc()
  }
})

test_that("smoke: crop and labels work on the real files", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  images <- real_files("\\.(png|jpe?g|tiff?)$")
  rois_files <- real_files("\\.geojson$")
  projects <- real_files("\\.qpproj$")
  tables <- linked_tables()
  skip_if(length(images) == 0 || length(rois_files) == 0, "no real image or GeoJSON file")
  rois <- read_rois(rois_files[1])
  project <- if (length(projects) > 0) read_qupath_project(projects[1])
  table <- if (length(tables) > 0) read_feature_table(tables[1])
  for (i in seq_along(images)) {
    d <- smoke_dataset(read_image(images[i]), rois, project, table)
    feature <- names(d$features)[which(d$column_types == "number")[1]]
    # the middle quarter of the image, as "Crop to this view" after a 2x zoom
    whole <- crop_area(d, NULL)
    crop <- view_to_crop(list(left = 0.25, right = 0.75, top = 0.25, bottom = 0.75), whole, d)
    s <- figure_settings(view = list(feature = feature, crop = crop), labels = list(show = "id and value"))
    image_s <- system.time(image <- figure_image(d, s, width_px = 2000))[["elapsed"]]
    expect_identical(image$area, crop)
    draw_s <- system.time({
      fig <- make_figure(d, s, image)
      draw_figure(fig, width_mm = 180, height_mm = 150)
    })[["elapsed"]]
    labels <- Filter(function(l) inherits(l$geom, "GeomTextRepel"), fig$layers)
    n_labels <- if (length(labels) == 0) 0L else nrow(labels[[1]]$data)
    expect_gt(n_labels, 0)
    height <- fit_height_mm(d, s)
    expect_true(height >= 10 && height <= 1000)
    expect_false("problem" %in% figure_messages(d, s)$level)
    message(sprintf(
      paste(
        "smoke crop %d: middle quarter cut from the full image (%d x %d px shown) in %.2f s;",
        "%d of %d ROI labels inside it; drawn in %.2f s; fitted height %d mm"
      ),
      i, dim(image$image)[2], dim(image$image)[1], image_s, n_labels, sum(!is.na(d$rois$id)), draw_s, height
    ))
    rm(d, image, fig)
    gc()
  }
})

test_that("smoke: in the app, labels, the opacity slider and \"Crop to this view\" work on the real files", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  images <- real_files("\\.(png|jpe?g|tiff?)$")
  rois_files <- real_files("\\.geojson$")
  projects <- real_files("\\.qpproj$")
  tables <- linked_tables()
  skip_if(length(images) == 0 || length(rois_files) == 0, "no real image or GeoJSON file")
  # the largest image: the slowest case
  i <- which.max(file.size(images))

  app <- start_app()
  app$upload_file(`upload-image` = images[i], timeout_ = 120000)
  app$upload_file(`upload-rois` = rois_files[1], timeout_ = 60000)
  if (length(projects) > 0) app$upload_file(`upload-project` = projects[1], timeout_ = 60000)
  if (length(tables) > 0) app$upload_file(`upload-table` = tables[1], timeout_ = 60000)
  app$wait_for_idle(timeout = 60000)
  if (is_shown(app, "dataset-image_name")) {
    for (name in read_qupath_project(projects[1])$images$name) {
      app$set_inputs(`dataset-image_name` = name, timeout_ = 60000)
      if (figure_roi_count(app) > 0) break
    }
  }
  rois_drawn <- figure_roi_count(app)

  labels_s <- system.time({
    open_section(app, "Labels")
    app$set_inputs(`figure-labels_show` = "id", timeout_ = 60000)
  })[["elapsed"]]
  with_labels <- figure_roi_count(app)
  expect_gt(with_labels, rois_drawn) # labels carry the ROI ID too

  renders <- figure_renders(app)
  app$set_inputs(`figure-image_opacity` = 0.5)
  expect_identical(figure_image_opacity(app), "0.5")
  expect_identical(figure_renders(app), renders)

  zoom_figure(app)
  crop_s <- system.time({
    app$click(selector = "#figure-crop_view_button")
    app$wait_for_value(export = "figure-image_links", ignore = list(NULL, 1L), timeout = 60000)
    app$wait_for_idle(timeout = 60000)
  })[["elapsed"]]
  crop <- app$get_value(export = "figure-settings")$view$crop
  expect_false(is.null(crop))
  size <- figure_image_size(app)
  expect_true(all(size <= c(crop$x_max - crop$x_min, crop$y_max - crop$y_min)))
  expect_identical(app$get_value(export = "figure-image_links"), 2L)
  expect_identical(figure_image_opacity(app), "0.5")
  problems <- app$get_js("document.querySelectorAll('.roiprot-problem').length")
  expect_identical(problems, 0L)

  # the largest screen copies, back on the whole image
  app$click("figure-crop_reset")
  app$wait_for_idle(timeout = 60000)
  size_s <- vapply(c("9000", "max"), function(px) {
    before <- app$get_value(export = "figure-image_links")
    system.time({
      app$set_inputs(`figure-screen_px` = px, timeout_ = 120000)
      app$wait_for_value(export = "figure-image_links", ignore = list(NULL, before), timeout = 120000)
      app$wait_for_js("document.querySelector('#figure-figure svg image') !== null", timeout = 120000)
    })[["elapsed"]]
  }, numeric(1))
  max_size <- figure_image_size(app)
  # no warning about the drop-down with the table's many columns
  logs <- paste(format(app$get_logs()), collapse = "\n")
  expect_false(grepl("large number of options", logs, fixed = TRUE))

  message(sprintf(
    "smoke app screen size: 9,000 px in %.1f s, Max in %.1f s (%d x %d px); no drop-down warning: %s",
    size_s[[1]], size_s[[2]], max_size[1], max_size[2], !grepl("large number of options", logs, fixed = TRUE)
  ))
  message(sprintf(
    paste(
      "smoke app controls: labels on in %.2f s (%d shapes with an ID, %d before); opacity slider:",
      "no redraw; crop to view (2x zoom) in %.2f s, screen copy %d x %d px, images sent 2; %d problems shown"
    ),
    labels_s, with_labels, rois_drawn, crop_s, size[1], size[2], problems
  ))
  app$stop()
})

test_that("smoke: figures are exported from the real files in every format", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  images <- real_files("\\.(png|jpe?g|tiff?)$")
  rois_files <- real_files("\\.geojson$")
  projects <- real_files("\\.qpproj$")
  tables <- linked_tables()
  skip_if(length(images) == 0 || length(rois_files) == 0, "no real image or GeoJSON file")
  rois <- read_rois(rois_files[1])
  project <- if (length(projects) > 0) read_qupath_project(projects[1])
  table <- if (length(tables) > 0) read_feature_table(tables[1])
  # files go to a temporary folder, deleted when the test ends
  folder <- withr::local_tempdir(tmpdir = tempdir())
  for (i in seq_along(images)) {
    d <- smoke_dataset(read_image(images[i]), rois, project, table)
    numbers <- names(d$features)[which(d$column_types == "number")[1:3]]
    s <- figure_settings(view = list(feature = numbers[1]), labels = list(show = "id and value"))
    s$style$height_mm <- fit_height_mm(d, s)
    image_s <- system.time(image <- export_image(d, s))[["elapsed"]]
    seconds <- vapply(c("png", "tiff", "pdf", "svg"), function(format) {
      file <- file.path(folder, paste0("figure.", export_formats()[[format]]))
      system.time(written <- export_figure(d, s, file, image = image))[["elapsed"]]
    }, numeric(1))
    files <- file.path(folder, paste0("figure.", export_formats()))
    size <- dim(png::readPNG(files[1]))[2:1]
    expect_identical(size, as.integer(export_size_px(s$style)))
    fonts <- pdf_font_names(files[3])
    shipped <- all(fonts %in% pdf_fonts_here(names(shipped_fonts())))
    expect_true(shipped)
    message(sprintf(
      paste(
        "smoke export %d: image part %d of %d px across (smoothed) in %.2f s; PNG %d x %d px at 300 dpi;",
        "PNG %.2f s, TIFF %.2f s, PDF %.2f s, SVG %.2f s; sizes %s MB; PDF uses only the shipped fonts (or their look-alikes on Windows): %s"
      ),
      i, dim(image$image)[2], d$image$width, image_s, size[1], size[2],
      seconds[["png"]], seconds[["tiff"]], seconds[["pdf"]], seconds[["svg"]],
      paste(sprintf("%.1f", file.size(files) / 1024^2), collapse = "/"), shipped
    ))
    unlink(files)

    # the middle quarter at 600 dpi, and three features as a zip
    whole <- crop_area(d, NULL)
    crop <- view_to_crop(list(left = 0.25, right = 0.75, top = 0.25, bottom = 0.75), whole, d)
    cropped <- figure_settings(view = list(feature = numbers[1], crop = crop), style = list(dpi = 600))
    crop_s <- system.time(written <- export_figure(d, cropped, file.path(folder, "crop.png")))[["elapsed"]]
    expect_false("problem" %in% written$messages$level)
    zip_s <- system.time(
      batch <- export_figures(d, s, file.path(folder, "figures.zip"), features = numbers[!is.na(numbers)])
    )[["elapsed"]]
    expect_identical(nrow(zip::zip_list(batch$file)), sum(!is.na(numbers)))
    message(sprintf(
      "smoke export %d: crop at 600 dpi in %.2f s (%d notes); %d features as a zip in %.2f s",
      i, crop_s, sum(written$messages$level == "note"), length(batch$files), zip_s
    ))
    unlink(file.path(folder, c("crop.png", "figures.zip")))
    rm(d, image)
    gc()
  }
})

test_that("smoke: the app downloads a figure and a zip from the real files", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  images <- real_files("\\.(png|jpe?g|tiff?)$")
  rois_files <- real_files("\\.geojson$")
  projects <- real_files("\\.qpproj$")
  tables <- linked_tables()
  skip_if(length(images) == 0 || length(rois_files) == 0, "no real image or GeoJSON file")
  features <- if (length(tables) > 0) names(read_feature_table(tables[1])$table)[-1]
  # the largest image: the slowest case
  i <- which.max(file.size(images))

  app <- start_app()
  app$upload_file(`upload-image` = images[i], timeout_ = 120000)
  app$upload_file(`upload-rois` = rois_files[1], timeout_ = 60000)
  if (length(projects) > 0) app$upload_file(`upload-project` = projects[1], timeout_ = 60000)
  if (length(tables) > 0) app$upload_file(`upload-table` = tables[1], timeout_ = 60000)
  app$wait_for_idle(timeout = 60000)
  if (is_shown(app, "dataset-image_name")) {
    for (name in read_qupath_project(projects[1])$images$name) {
      app$set_inputs(`dataset-image_name` = name, timeout_ = 60000)
      if (figure_roi_count(app) > 0) break
    }
  }
  folder <- withr::local_tempdir(tmpdir = tempdir())
  png_s <- system.time(file <- app$get_download("export-download", filename = file.path(folder, "figure.png")))[["elapsed"]]
  size <- dim(png::readPNG(file))[2:1]
  expect_identical(size, as.integer(export_size_px(app$get_value(export = "export-export_settings")$style)))

  picked <- features[1:3][!is.na(features[1:3])]
  app$set_inputs(`export-batch_features` = picked, timeout_ = 60000)
  zip_s <- system.time(
    zip_file <- app$get_download("export-download_zip", filename = file.path(folder, "figures.zip"))
  )[["elapsed"]]
  n_files <- nrow(zip::zip_list(zip_file))
  expect_identical(n_files, length(picked))
  problems <- app$get_js("document.querySelectorAll('#export-messages .roiprot-problem').length")
  expect_identical(problems, 0L)
  message(sprintf(
    "smoke app export: PNG %d x %d px downloaded in %.1f s; zip with %d files in %.1f s; %d problems shown",
    size[1], size[2], png_s, n_files, zip_s, problems
  ))
  app$stop()
})

test_that("smoke: work saved from the real files opens again the same", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  images <- real_files("\\.(png|jpe?g|tiff?)$")
  rois_files <- real_files("\\.geojson$")
  projects <- real_files("\\.qpproj$")
  tables <- linked_tables()
  skip_if(length(images) == 0 || length(rois_files) == 0, "no real image or GeoJSON file")
  folder <- withr::local_tempdir(tmpdir = tempdir())

  # the largest image: the slowest case
  i <- which.max(file.size(images))
  paths <- list(
    image = images[i], rois = rois_files[1],
    project = if (length(projects) > 0) projects[1], table = if (length(tables) > 0) tables[1]
  )
  parts <- list(
    image = read_image(paths$image), rois = read_rois(paths$rois),
    project = if (!is.null(paths$project)) read_qupath_project(paths$project),
    table = if (!is.null(paths$table)) read_feature_table(paths$table)
  )
  d <- smoke_dataset(parts$image, parts$rois, parts$project, parts$table)
  choices <- if (d$scale$status == "ok" && !is.null(parts$project) && nrow(parts$project$images) > 1) {
    list(image_name = d$scale$image_name)
  }
  numbers <- names(d$column_types)[d$column_types == "number"]
  ids <- d$rois$id[!is.na(d$rois$id)]
  settings <- figure_settings(
    view = list(feature = numbers[2], crop = view_to_crop(
      list(left = 0.25, right = 0.75, top = 0.25, bottom = 0.75), crop_area(d, NULL), d
    )),
    style = list(number_palette = "magma", dpi = 600),
    color_range = stats::setNames(list(list(min = NA, max = 1)), numbers[2]),
    labels = list(show = "id", texts = stats::setNames(list("A"), ids[1])),
    batch = list(features = numbers[1:3])
  )
  files <- lapply(Filter(Negate(is.null), paths), function(p) file_fingerprint(p))
  fingerprint_s <- system.time(lapply(Filter(Negate(is.null), paths), tools::md5sum))[["elapsed"]]

  for (type in c("settings", "style", "everything")) {
    content <- saved_work(type, settings, inputs = list(
      files = files, choices = choices, column_types = list(), project_images = parts$project$images
    ), dataset = d)
    file <- file.path(folder, if (type == "everything") "work.zip" else paste0(type, ".json"))
    data_files <- if (type == "everything") paths[c("image", "rois", "table")]
    save_s <- system.time(
      write_saved_work(content, file, Filter(Negate(is.null), data_files), d$image$format)
    )[["elapsed"]]
    open_s <- system.time(opened <- read_saved_work(file))[["elapsed"]]
    text <- if (type == "everything") {
      zip::unzip(file, files = "settings.json", exdir = folder)
      paste(readLines(file.path(folder, "settings.json"), encoding = "UTF-8"), collapse = "\n")
    } else {
      paste(readLines(file, encoding = "UTF-8"), collapse = "\n")
    }
    # no folder path from the project file or this computer
    expect_false(grepl("file:", text, fixed = TRUE))
    expect_false(grepl(normalizePath(local_data), text, fixed = TRUE))

    if (type == "style") {
      expect_identical(opened$content$style, settings$style)
      fit_level <- "-"
    } else {
      expect_identical(opened$content[names(settings)], settings)
      now <- files
      now_parts <- parts
      if (type == "everything") {
        now <- c(
          lapply(opened$files, function(f) file_fingerprint(f$path, f$name)),
          list(project = opened$content$input_files$files$project)
        )
        now_parts <- list(
          image = read_image(opened$files$image$path), rois = read_rois(opened$files$rois$path),
          project = saved_project_part(opened$content),
          table = if (!is.null(opened$files$table)) read_feature_table(opened$files$table$path)
        )
        unlink(dirname(vapply(opened$files, `[[`, "", "path")), recursive = TRUE)
      }
      fit <- fit_saved_work(opened$content, now_parts, now)
      fit_level <- paste(fit$messages$level, collapse = ", ")
      expect_identical(fit$messages$level, "note")
      expect_identical(fit$content, opened$content)
    }
    message(sprintf(
      "smoke saved work (%s): %.1f MB, saved in %.2f s, opened in %.2f s; put back: %s",
      type, file.size(file) / 1024^2, save_s, open_s, fit_level
    ))
    unlink(file)
  }
  message(sprintf("smoke saved work: checksums of the files in %.2f s", fingerprint_s))
})

test_that("smoke: the main path in the app; everything and settings only come back in a new session", {
  skip_if_not(dir.exists(local_data), "local-data/ is missing")
  images <- real_files("\\.(png|jpe?g|tiff?)$")
  rois_files <- real_files("\\.geojson$")
  projects <- real_files("\\.qpproj$")
  tables <- linked_tables()
  skip_if(length(images) == 0 || length(rois_files) == 0, "no real image or GeoJSON file")
  features <- if (length(tables) > 0) names(read_feature_table(tables[1])$table)[-1]
  i <- which.max(file.size(images))
  size <- image_header(images[i])[c("width", "height")]
  folder <- withr::local_tempdir(tmpdir = tempdir())

  upload_real <- function(app) {
    app$upload_file(`upload-image` = images[i], timeout_ = 120000)
    app$upload_file(`upload-rois` = rois_files[1], timeout_ = 60000)
    if (length(projects) > 0) app$upload_file(`upload-project` = projects[1], timeout_ = 60000)
    if (length(tables) > 0) app$upload_file(`upload-table` = tables[1], timeout_ = 60000)
    app$wait_for_idle(timeout = 60000)
  }
  app <- start_app()
  upload_real(app)
  if (is_shown(app, "dataset-image_name")) {
    for (name in read_qupath_project(projects[1])$images$name) {
      app$set_inputs(`dataset-image_name` = name, timeout_ = 60000)
      if (figure_roi_count(app) > 0) break
    }
  }
  unsaved_after_upload <- app$get_js("window.roiprotUnsavedWork")
  expect_false(unsaved_after_upload)
  # the main path: a feature, the style, labels, the middle quarter as crop
  if (length(features) >= 2) app$set_inputs(`figure-feature` = features[2], timeout_ = 60000)
  app$set_inputs(`figure-number_palette` = "magma", `figure-labels_show` = "id", `export-dpi` = 150, timeout_ = 60000)
  app$set_inputs(
    `figure-crop_left` = round(size$width / 4), `figure-crop_right` = round(size$width * 3 / 4),
    `figure-crop_bottom` = round(size$height / 4), `figure-crop_top` = round(size$height * 3 / 4)
  )
  crop_s <- system.time({
    app$click("figure-crop_apply", timeout_ = 60000)
    wait_for_export_settings(app, function(s) {
      s$style$dpi == 150 && s$labels$show == "id" && !is.null(s$view$crop)
    }, timeout = 60)
  })[["elapsed"]]
  unsaved_after_change <- wait_for_unsaved(app, TRUE)
  saved <- app$get_value(export = "export-export_settings")
  export_s <- system.time(
    exported <- app$get_download("export-download", filename = file.path(folder, "figure.png"))
  )[["elapsed"]]
  app$set_inputs(`save-type` = "everything")
  zip_s <- system.time(
    zip_file <- app$get_download("save-save", filename = file.path(folder, "work.zip"))
  )[["elapsed"]]
  unsaved_after_save <- wait_for_unsaved(app, FALSE)
  expect_false(unsaved_after_save)
  settings_file <- {
    app$set_inputs(`save-type` = "settings")
    app$get_download("save-save", filename = file.path(folder, "settings.json"))
  }
  app$stop()

  app <- start_app()
  open_s <- system.time({
    app$upload_file(`save-open` = zip_file, timeout_ = 120000)
    wait_for_export_settings(app, function(s) identical(s, saved), timeout = 120)
  })[["elapsed"]]
  back_zip <- grepl("Your saved work is back", app$get_text("#figure-messages"), fixed = TRUE)
  expect_true(back_zip)
  rois_zip <- figure_roi_count(app)
  expect_gt(rois_zip, 0)
  app$wait_for_idle(timeout = 60000)
  unsaved_reopened <- app$get_js("window.roiprotUnsavedWork")
  expect_false(unsaved_reopened)
  again <- app$get_download("export-download", filename = file.path(folder, "again.png"))
  same_export <- identical(unname(tools::md5sum(again)), unname(tools::md5sum(exported)))
  expect_true(same_export)
  app$stop()

  app <- start_app()
  app$upload_file(`save-open` = settings_file)
  settings_s <- system.time({
    upload_real(app)
    wait_for_export_settings(app, function(s) identical(s, saved), timeout = 120)
  })[["elapsed"]]
  back_settings <- grepl("Your saved work is back", app$get_text("#figure-messages"), fixed = TRUE)
  expect_true(back_settings)
  problems <- app$get_js("document.querySelectorAll('#figure-messages .roiprot-problem').length")
  expect_identical(problems, 0L)
  app$stop()
  message(sprintf(
    paste(
      "smoke app main path: crop in %.1f s, PNG exported in %.1f s; unsaved warning after upload %s,",
      "after a change %s, after saving %s"
    ),
    crop_s, export_s, unsaved_after_upload, unsaved_after_change, unsaved_after_save
  ))
  message(sprintf(
    paste(
      "smoke app saved work: everything %.0f MB saved in %.1f s, opened and back in %.1f s (%s, %d ROIs drawn,",
      "unsaved warning %s, same export %s); settings only: files uploaded and back in %.1f s (%s); %d problems shown"
    ),
    file.size(zip_file) / 1024^2, zip_s, open_s, back_zip, rois_zip, unsaved_reopened, same_export, settings_s,
    back_settings, problems
  ))
})
