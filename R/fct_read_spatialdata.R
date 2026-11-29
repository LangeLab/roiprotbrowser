#' Read a SpatialData file
#'
#' Reads a SpatialData `.zarr` folder, uploaded as one `.zip`, into the same
#' parts as the other readers: the image (as [read_image()]), the ROI shapes
#' (as [read_rois()]) and the feature table (as [read_feature_table()]), plus
#' the image scale. Made for ROI data: an image, a few to a few hundred ROI
#' shapes, and a table with one row per ROI. All three are needed.
#'
#' **What is read.** Only what is needed is unzipped: the metadata, the
#' chosen image level, the ROI shapes and the table. The table is the one
#' that annotates shapes (its `region`); its shapes are the ROIs. With
#' several images, the first (by name) is used unless `image_name` says
#' otherwise; the others are listed as choices.
#'
#' **Image level.** The sharpest level that fits the image limit
#' (`limits$image_pixels`). A grey image (1 channel) and a color image (3
#' channels) are shown as they are; with any other number of channels (e.g.
#' fluorescence), the first channel is shown in grey. Values are shown as
#' they are when they are whole numbers from 0 to 255; otherwise they are
#' stretched from their lowest to their highest value.
#'
#' **Scale.** The image and the shapes are placed in a shared coordinate
#' system by their transforms ("global" if both have it). Scale, translation,
#' a sequence of these, and affine transforms without rotation are read. The
#' ROIs are returned in pixels of the image's sharpest level, y counted from
#' the top, as QuPath's; `scale` says how much smaller the chosen level is.
#' The pixel size is known when the coordinate system's axes have a length
#' unit (e.g. micrometer); otherwise it is `NA`.
#'
#' **ROI ID.** The shapes' index (e.g. "roi_1"), matched to the table's
#' instance key. A shapes file with Python's default index has the row
#' numbers 0, 1, 2, ... as IDs, as SpatialData counts them.
#'
#' @param path The `.zip` file with the `.zarr` folder.
#' @param image_name The image to use, if the file has several; `NULL` for
#'   the first.
#' @inheritParams read_image
#'
#' @return A list with
#'   * `image`: as [read_image()], with `format` "spatialdata";
#'   * `rois`: as [read_rois()]: `rois` (sf: `name` holds the ROI ID,
#'     `class` is `NA`), `measurements` (no columns), `not_drawn` and
#'     `messages`;
#'   * `table`: as [read_feature_table()], with `format` "spatialdata",
#'     `id_column` (the instance key) and `matrix_columns` (the features
#'     from the table's matrix X; the others are its obs columns);
#'   * `scale`: `full_width`, `full_height` (the sharpest level, pixels),
#'     `factor_x`, `factor_y` (how much smaller the chosen level is),
#'     `pixel_width_um`, `pixel_height_um` (of the sharpest level; `NA` if
#'     not known), `unit`, `coordinate_system`, `messages`;
#'   * `spatialdata`: what was used: `image_name`, `image_names` (all
#'     images), `level`, `channels`, `shapes`, `table`.
#'
#'   If the file cannot be used, the function stops with a plain-language
#'   message.
#' @export
read_spatialdata <- function(path, image_name = NULL, limits = upload_limits()) {
  check_upload_size(path, "spatialdata", limits)
  entries <- sd_zip_entries(path)
  root <- sd_zip_root(entries$filename)

  dir <- tempfile("spatialdata-")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  in_root <- entries[startsWith(entries$filename, root), , drop = FALSE]
  is_meta <- basename(in_root$filename) %in% c("zarr.json", ".zattrs", ".zgroup", ".zarray", ".zmetadata")
  # the tables' keys (region, instance key) are small arrays, needed to choose
  is_keys <- grepl("^tables/[^/]+/uns/spatialdata_attrs/", substring(in_root$filename, nchar(root) + 1))
  sd_unzip(path, in_root$filename[is_meta | is_keys], dir)
  z <- file.path(dir, root)

  found <- lapply(c(images = "images", shapes = "shapes", tables = "tables"), function(l) sd_children(z, l))
  missing <- names(found)[lengths(found) == 0]
  if (length(missing) > 0) stop_problem(text_sd_missing_parts(missing))

  table_info <- sd_pick_table(z, found$tables, found$shapes)
  shapes_name <- table_info$shapes
  image <- sd_image_info(z, found$images, image_name)
  level <- sd_pick_level(image, limits)
  cs <- sd_coordinate_system(image, sd_shape_transforms(z, shapes_name), shapes_name)

  wanted <- c(
    paste0(root, "images/", image$name, "/", image$levels$path[level], "/"),
    paste0(root, "shapes/", shapes_name, "/"),
    paste0(root, "tables/", table_info$name, "/")
  )
  data_files <- in_root$filename[!is_meta & Reduce(`|`, lapply(wanted, function(w) startsWith(in_root$filename, w)))]
  sd_check_unzipped_size(in_root[in_root$filename %in% data_files, , drop = FALSE], limits)
  sd_unzip(path, data_files, dir)

  img <- sd_read_image(file.path(z, "images", image$name, image$levels$path[level]), image, level)
  img$messages <- rbind(image$messages, img$messages)

  # ROI coordinates: shapes -> coordinate system -> the image's own coordinates
  # -> pixels of its sharpest level
  to_image <- sd_compose(cs$shapes, sd_inverse(cs$image))
  level0 <- image$levels[1, ]
  to_full <- sd_compose(to_image, sd_inverse(c(level0$scale_x, level0$scale_y, level0$translate_x, level0$translate_y)))
  rois <- sd_read_shapes(file.path(z, "shapes", shapes_name), to_full)

  table <- sd_read_table(file.path(z, "tables", table_info$name), table_info)

  chosen <- image$levels[level, ]
  pixel <- abs(c(cs$image[1] * level0$scale_x, cs$image[2] * level0$scale_y)) * cs$unit_um
  scale <- list(
    full_width = level0$width, full_height = level0$height,
    factor_x = chosen$scale_x / level0$scale_x, factor_y = chosen$scale_y / level0$scale_y,
    pixel_width_um = pixel[1], pixel_height_um = pixel[2],
    unit = cs$unit, coordinate_system = cs$name,
    messages = new_messages()
  )

  list(
    image = img,
    rois = rois,
    table = table,
    scale = scale,
    spatialdata = list(
      image_name = image$name, image_names = image$names, level = chosen$path,
      channels = image$channels, shapes = shapes_name, table = table_info$name
    )
  )
}

# ---- the zip -------------------------------------------------------------------

#' The files in the zip, as a data frame with `filename` and `size`
#' (uncompressed bytes); stops if it is not a zip
#' @noRd
sd_zip_entries <- function(path) {
  entries <- tryCatch(zip::zip_list(path), error = function(e) stop_problem(text_sd_not_zip()))
  entries <- data.frame(filename = entries$filename, size = entries$uncompressed_size)
  entries[sd_safe_names(entries$filename) & !endsWith(entries$filename, "/"), , drop = FALSE]
}

#' Which names in a zip stay inside the folder they are unzipped into (no
#' "..", no folder from the top of the disk)
#' @noRd
sd_safe_names <- function(filenames) {
  !(grepl("(^|/)\\.\\.(/|$)", filenames) | startsWith(filenames, "/") |
    grepl("^[A-Za-z]:", filenames) | grepl("\\\\", filenames))
}

#' The path of the `.zarr` folder inside the zip ("" if its files are at
#' the top), ending in "/"; stops if there is none
#' @noRd
sd_zip_root <- function(filenames) {
  meta <- filenames[basename(filenames) %in% c("zarr.json", ".zgroup")]
  roots <- unique(ifelse(dirname(meta) == ".", "", paste0(dirname(meta), "/")))
  roots <- roots[vapply(roots, function(r) {
    any(startsWith(filenames, paste0(r, "images/")) | startsWith(filenames, paste0(r, "shapes/")) |
      startsWith(filenames, paste0(r, "tables/")))
  }, logical(1))]
  roots <- roots[!grepl("(^|/)__MACOSX/", roots)]
  if (length(roots) == 0) stop_problem(text_sd_no_zarr())
  roots[which.min(nchar(roots))]
}

#' Unzip some files of the zip into `dir`
#' @noRd
sd_unzip <- function(path, files, dir) {
  if (length(files) == 0) return(invisible())
  tryCatch(
    zip::unzip(path, files = files, exdir = dir),
    error = function(e) stop_problem(text_sd_damaged())
  )
  invisible()
}

#' Stop if the parts to unzip are much larger than an upload may be
#' (a zip can hold files that grow a lot when unzipped)
#' @noRd
sd_check_unzipped_size <- function(entries, limits) {
  mb <- sum(entries$size) / 1024^2
  if (mb > 2 * limits$spatialdata_mb) stop_problem(text_sd_unzipped_too_large(mb))
}

# ---- zarr metadata ------------------------------------------------------------------

#' The elements of one layer ("images", "shapes", "tables"), by name
#' @noRd
sd_children <- function(z, layer) {
  d <- file.path(z, layer)
  if (!dir.exists(d)) return(character())
  kids <- list.dirs(d, full.names = FALSE, recursive = FALSE)
  kids <- kids[file.exists(file.path(d, kids, "zarr.json")) | file.exists(file.path(d, kids, ".zgroup")) |
    file.exists(file.path(d, kids, ".zattrs"))]
  sort(kids)
}

#' The attributes of a zarr group or array (format 3 or 2)
#' @noRd
sd_attrs <- function(path) {
  v3 <- file.path(path, "zarr.json")
  if (file.exists(v3)) return(sd_json(v3)$attributes %||% list())
  v2 <- file.path(path, ".zattrs")
  if (file.exists(v2)) return(sd_json(v2))
  list()
}

#' The shape of a zarr array (format 3 or 2)
#' @noRd
sd_array_shape <- function(path) {
  v3 <- file.path(path, "zarr.json")
  meta <- if (file.exists(v3)) sd_json(v3) else if (file.exists(file.path(path, ".zarray"))) sd_json(file.path(path, ".zarray"))
  if (is.null(meta$shape)) stop_problem(text_sd_damaged())
  as.numeric(unlist(meta$shape))
}

#' Is this a zarr array (not a group)?
#' @noRd
sd_is_array <- function(path) {
  v3 <- file.path(path, "zarr.json")
  if (file.exists(v3)) return(identical(sd_json(v3)$node_type, "array"))
  file.exists(file.path(path, ".zarray"))
}

sd_json <- function(file) {
  tryCatch(jsonlite::read_json(file, simplifyVector = FALSE), error = function(e) stop_problem(text_sd_damaged()))
}

#' Read a whole zarr array, or part of it (`index`, as in Rarr)
#' @noRd
sd_read_array <- function(path, index = NULL) {
  sd_unshard(path)
  tryCatch(
    if (is.null(index)) Rarr::read_zarr_array(path) else Rarr::read_zarr_array(path, index = index),
    error = function(e) stop_problem(text_sd_damaged())
  )
}

#' Turn a sharded zarr array (format 3) into an array with one file per
#' chunk, which Rarr 2.0 reads
#'
#' A shard file holds several chunks one after the other, and an index: for
#' each chunk, where it starts and how many bytes it has (two 8-byte
#' numbers, in row order; all bits set for a chunk that is not stored). The
#' chunks are already encoded with the shard's inner codecs, so each one is
#' copied to its own file as it is, and `zarr.json` is changed to say so.
#' Rarr reads sharded arrays from version 2.1 on; this can go then.
#' @noRd
sd_unshard <- function(path) {
  meta_file <- file.path(path, "zarr.json")
  if (!file.exists(meta_file)) return(invisible())
  meta <- sd_json(meta_file)
  codec <- meta$codecs[[1]]
  if (length(meta$codecs) != 1 || !identical(codec$name, "sharding_indexed")) return(invisible())

  config <- codec$configuration
  shard_shape <- as.numeric(unlist(meta$chunk_grid$configuration$chunk_shape))
  inner_shape <- as.numeric(unlist(config$chunk_shape))
  per_shard <- shard_shape / inner_shape
  if (any(per_shard != round(per_shard))) stop_problem(text_sd_damaged())
  n_inner <- prod(per_shard)
  index_names <- vapply(config$index_codecs %||% list(), function(x) x$name %||% "", "")
  index_bytes <- 16 * n_inner + if ("crc32c" %in% index_names) 4 else 0
  at_end <- !identical(config$index_location, "start")
  separator <- meta$chunk_key_encoding$configuration$separator %||% "/"
  default_keys <- !identical(meta$chunk_key_encoding$name, "v2")
  key <- function(coords) {
    k <- paste(coords, collapse = separator)
    if (default_keys) paste0("c", separator, k) else k
  }

  old_dir <- file.path(path, "shards")
  files <- list.files(path, recursive = TRUE, all.files = TRUE)
  files <- files[files != "zarr.json"]
  dir.create(old_dir)
  for (f in files) {
    target <- file.path(old_dir, f)
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    file.rename(file.path(path, f), target)
  }
  if (default_keys && dir.exists(file.path(path, "c"))) unlink(file.path(path, "c"), recursive = TRUE)

  # inner chunk positions within a shard, in row order (the last axis
  # changes fastest)
  inner_grid <- as.matrix(rev(expand.grid(lapply(rev(per_shard), function(n) seq_len(n) - 1))))
  for (f in files) {
    rel <- if (default_keys) sub(paste0("^c", "\\", separator), "", f) else f
    shard_coords <- as.numeric(strsplit(rel, separator, fixed = TRUE)[[1]])
    if (length(shard_coords) != length(shard_shape) || anyNA(shard_coords)) next
    bytes <- readBin(file.path(old_dir, f), "raw", n = file.size(file.path(old_dir, f)))
    if (length(bytes) < index_bytes) stop_problem(text_sd_damaged())
    index_start <- if (at_end) length(bytes) - index_bytes else 0
    index <- readBin(bytes[index_start + seq_len(16 * n_inner)], "integer", n = 4 * n_inner, size = 4, endian = "little")
    index <- matrix(as.numeric(index), ncol = 4, byrow = TRUE)
    index[index < 0] <- index[index < 0] + 2^32
    offsets <- index[, 1] + index[, 2] * 2^32
    sizes <- index[, 3] + index[, 4] * 2^32
    for (i in seq_len(n_inner)) {
      if (offsets[i] == 2^64 - 1 || sizes[i] == 2^64 - 1 || offsets[i] >= 2^53) next
      target <- file.path(path, key(shard_coords * per_shard + inner_grid[i, ]))
      dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
      writeBin(bytes[offsets[i] + seq_len(sizes[i])], target)
    }
  }
  unlink(old_dir, recursive = TRUE)

  meta$chunk_grid$configuration$chunk_shape <- as.list(inner_shape)
  meta$codecs <- config$codecs
  jsonlite::write_json(meta, meta_file, auto_unbox = TRUE, digits = NA, null = "null")
  invisible()
}

# ---- the table and its shapes ---------------------------------------------------------

#' The table that annotates shapes, with its region, region key and
#' instance key; stops if none does
#' @noRd
sd_pick_table <- function(z, tables, shapes) {
  for (t in tables) {
    attrs_dir <- file.path(z, "tables", t, "uns", "spatialdata_attrs")
    # older files keep the keys as attributes, newer ones as small arrays
    a <- sd_attrs(file.path(z, "tables", t))$spatialdata_attrs
    read_key <- function(k) {
      if (!is.null(a[[k]])) return(unlist(a[[k]]))
      p <- file.path(attrs_dir, k)
      if (sd_is_array(p)) as.vector(sd_read_array(p)) else NULL
    }
    region <- read_key("region")
    region_key <- read_key("region_key")
    instance_key <- read_key("instance_key")
    if (is.null(region) || is.null(instance_key)) next
    on_shapes <- intersect(region, shapes)
    if (length(on_shapes) > 0) {
      return(list(
        name = t, shapes = on_shapes[1], regions = region,
        region_key = region_key %||% NA_character_, instance_key = instance_key[1]
      ))
    }
  }
  stop_problem(text_sd_no_table_on_shapes(tables, shapes))
}

# ---- images -------------------------------------------------------------------------------

#' What is known about the chosen image before reading it: its levels
#' (path, width, height, channels, scale and translation of each), axes,
#' channel names, transforms, and the names of all images
#' @noRd
sd_image_info <- function(z, images, image_name) {
  messages <- new_messages()
  name <- image_name %||% images[1]
  if (!name %in% images) {
    messages <- add_message(messages, "warning", text_sd_image_not_found(name, images[1]))
    name <- images[1]
  }
  if (length(images) > 1) messages <- add_message(messages, "note", text_sd_several_images(images, name))

  attrs <- sd_attrs(file.path(z, "images", name))
  ms <- (attrs[["ome"]] %||% attrs)[["multiscales"]]
  if (length(ms) == 0) stop_problem(text_sd_damaged())
  ms <- ms[[1]]
  axes <- vapply(ms$axes, function(a) if (is.list(a)) a$name else a, "")
  if (!identical(axes, c("c", "y", "x")) && !identical(axes, c("y", "x"))) {
    stop_problem(text_sd_image_axes(axes))
  }
  levels <- do.call(rbind, lapply(ms$datasets, function(d) {
    shape <- sd_array_shape(file.path(z, "images", name, d$path))
    s <- c(1, 1); t <- c(0, 0)
    for (ct in d$coordinateTransformations) {
      if (identical(ct$type, "scale")) s <- sd_xy(ct$scale, axes)
      if (identical(ct$type, "translation")) t <- sd_xy(ct$translation, axes)
    }
    data.frame(
      path = d$path, width = shape[length(shape)], height = shape[length(shape) - 1],
      channels = if (length(axes) == 3) shape[1] else 1,
      scale_x = s[1], scale_y = s[2], translate_x = t[1], translate_y = t[2]
    )
  }))
  levels <- levels[order(-levels$width * levels$height), , drop = FALSE]
  omero <- (attrs[["ome"]] %||% attrs)[["omero"]]
  channels <- vapply(omero$channels %||% list(), function(ch) as.character(ch$label %||% NA), "")
  if (length(channels) != levels$channels[1]) channels <- paste("channel", seq_len(levels$channels[1]))

  list(
    name = name, names = images, axes = axes, levels = levels, channels = channels,
    transforms = ms$coordinateTransformations %||% list(), messages = messages
  )
}

#' The sharpest level that fits the image limit; stops if none does
#' @noRd
sd_pick_level <- function(image, limits) {
  fits <- which(image$levels$width * image$levels$height <= limits$image_pixels)
  if (length(fits) == 0) {
    smallest <- image$levels[nrow(image$levels), ]
    stop_problem(text_sd_image_too_large(smallest$width, smallest$height, limits$image_pixels))
  }
  fits[1]
}

#' Read one image level into a nativeRaster, as `read_image()` gives it
#' @noRd
sd_read_image <- function(level_dir, image, level) {
  messages <- new_messages()
  n <- image$levels$channels[level]
  three_d <- length(image$axes) == 3
  if (three_d && !n %in% c(1, 3)) {
    pixels <- sd_read_array(level_dir, index = list(1, NULL, NULL))
    messages <- add_message(messages, "note", text_sd_first_channel(n, image$channels[1]))
    n <- 1
  } else {
    pixels <- sd_read_array(level_dir)
  }
  height <- image$levels$height[level]
  width <- image$levels$width[level]
  dim(pixels) <- c(n, height, width)

  # 8-bit images are shown as they are; anything else is checked and, if
  # needed, stretched (whole numbers throughout: a large image has ~100
  # million values per channel)
  if (!sd_data_type(level_dir) %in% c("uint8", "|u1", "u1")) {
    range <- suppressWarnings(range(pixels, na.rm = TRUE, finite = TRUE))
    as_is <- is.integer(pixels) && all(is.finite(range)) && range[1] >= 0 && range[2] <= 255
    if (!as_is && all(is.finite(range))) {
      span <- if (range[2] > range[1]) range[2] - range[1] else 1
      pixels <- (pixels - range[1]) * (255 / span)
      messages <- add_message(messages, "note", text_sd_stretched(range[1], range[2]))
    }
    pixels[!is.finite(pixels)] <- 0
    pixels <- array(as.integer(round(pmin(pmax(pixels, 0), 255))), dim = c(n, height, width))
  }

  # nativeRaster: one 4-byte number per pixel, red + green * 2^8 + blue *
  # 2^16 + alpha (255) * 2^24, which as a signed integer is minus 2^24 at
  # the end; stored row by row
  channel <- function(i) matrix(pixels[i, , ], nrow = height, ncol = width)
  red <- channel(1)
  green <- if (n == 1) red else channel(2)
  blue <- if (n == 1) red else channel(3)
  packed <- red + 256L * green + 65536L * blue - 16777216L
  image <- structure(as.vector(t(packed)), dim = c(height, width), class = "nativeRaster", channels = 4L)
  list(image = image, width = width, height = height, format = "spatialdata", messages = messages)
}

#' The data type of a zarr array: "uint8", "uint16", ... (format 3) or
#' "|u1", "<u2", ... (format 2)
#' @noRd
sd_data_type <- function(path) {
  v3 <- file.path(path, "zarr.json")
  if (file.exists(v3)) return(as.character(sd_json(v3)$data_type %||% NA))
  v2 <- file.path(path, ".zarray")
  if (file.exists(v2)) return(as.character(sd_json(v2)$dtype %||% NA))
  NA_character_
}

# ---- transforms ---------------------------------------------------------------------------------
# A transform is kept as c(scale_x, scale_y, translate_x, translate_y):
# x' = scale_x * x + translate_x (and y the same way). Rotations are not read.

#' The x and y values of a vector given in the order of `axes`
#' @noRd
sd_xy <- function(values, axes) {
  values <- as.numeric(unlist(values))
  if (length(values) != length(axes)) stop_problem(text_sd_transform_unknown())
  c(values[axes == "x"], values[axes == "y"])
}

#' Apply `a`, then `b`
#' @noRd
sd_compose <- function(a, b) c(a[1] * b[1], a[2] * b[2], b[1] * a[3] + b[3], b[2] * a[4] + b[4])

sd_inverse <- function(a) {
  if (any(a[1:2] == 0)) stop_problem(text_sd_transform_unknown())
  c(1 / a[1], 1 / a[2], -a[3] / a[1], -a[4] / a[2])
}

#' Read one transform (scale, translation, identity, sequence, or an affine
#' without rotation) given in the order of `axes`
#' @noRd
sd_transform <- function(t, axes) {
  in_axes <- vapply(t$input$axes %||% list(), function(a) a$name, "")
  if (length(in_axes) > 0) axes <- in_axes
  switch(t$type %||% "",
    identity = c(1, 1, 0, 0),
    scale = c(sd_xy(t$scale, axes), 0, 0),
    translation = c(1, 1, sd_xy(t$translation, axes)),
    sequence = Reduce(sd_compose, lapply(t$transformations, sd_transform, axes = axes), c(1, 1, 0, 0)),
    affine = sd_affine(t$affine, axes),
    stop_problem(text_sd_transform_unknown())
  )
}

#' An affine matrix (rows: output axes, then 0 ... 1) without rotation
#' @noRd
sd_affine <- function(rows, axes) {
  m <- do.call(rbind, lapply(rows, function(r) as.numeric(unlist(r))))
  n <- length(axes)
  if (ncol(m) != n + 1) stop_problem(text_sd_transform_unknown())
  m <- m[seq_len(min(nrow(m), n)), , drop = FALSE]
  if (nrow(m) != n) stop_problem(text_sd_transform_unknown())
  x <- which(axes == "x")
  y <- which(axes == "y")
  if (m[x, y] != 0 || m[y, x] != 0) stop_problem(text_sd_transform_rotated())
  c(m[x, x], m[y, y], m[x, n + 1], m[y, n + 1])
}

#' The transforms of a shapes element
#' @noRd
sd_shape_transforms <- function(z, shapes) {
  sd_attrs(file.path(z, "shapes", shapes))$coordinateTransformations %||% list()
}

#' The coordinate system shared by the image (from `sd_image_info()`) and the shapes ("global" if
#' both have it), and each one's transform to it, with the unit in
#' micrometers (`unit_um`, `NA` if the unit is not a length)
#' @noRd
sd_coordinate_system <- function(image, shape_transforms, shapes_name) {
  image_transforms <- image$transforms
  out_name <- function(t) as.character(t$output$name %||% t$output %||% NA)
  image_cs <- vapply(image_transforms, out_name, "")
  shape_cs <- vapply(shape_transforms, out_name, "")
  shared <- intersect(image_cs, shape_cs)
  if (length(shared) == 0) stop_problem(text_sd_no_shared_system(image$name, shapes_name))
  name <- if ("global" %in% shared) "global" else shared[1]
  t_image <- image_transforms[[which(image_cs == name)[1]]]
  t_shape <- shape_transforms[[which(shape_cs == name)[1]]]
  units <- vapply(t_image$output$axes %||% list(), function(a) {
    if (identical(a$type, "space")) as.character(a$unit %||% NA) else NA_character_
  }, "")
  unit <- unique(units[!is.na(units)])
  unit <- if (length(unit) == 1) unit else NA_character_
  list(
    name = name,
    image = sd_transform(t_image, image$axes),
    shapes = sd_transform(t_shape, c("x", "y")),
    unit = unit,
    unit_um = sd_unit_um(unit)
  )
}

#' How many micrometers one unit is; `NA` if it is not a length
#' @noRd
sd_unit_um <- function(unit) {
  um <- c(
    nanometer = 1e-3, micrometer = 1, micron = 1, um = 1, "µm" = 1,
    millimeter = 1e3, mm = 1e3, centimeter = 1e4, meter = 1e6
  )
  if (is.na(unit) || !tolower(unit) %in% names(um)) return(NA_real_)
  um[[tolower(unit)]]
}

# ---- shapes ----------------------------------------------------------------------------------------

#' Read the ROI shapes (polygons, and circles as polygons), with the ROI ID
#' from the index, and move them by `transform`
#' @noRd
sd_read_shapes <- function(dir, transform) {
  messages <- new_messages()
  file <- file.path(dir, "shapes.parquet")
  if (!file.exists(file)) stop_problem(text_sd_shapes_layout())
  pq <- tryCatch(nanoparquet::read_parquet(file), error = function(e) stop_problem(text_sd_damaged()))
  if (!"geometry" %in% names(pq) || !is.list(pq$geometry) || !all(vapply(pq$geometry, is.raw, logical(1)))) {
    stop_problem(text_sd_shapes_layout())
  }
  geometry <- tryCatch(
    sf::st_as_sfc(structure(unclass(pq$geometry), class = "WKB")),
    error = function(e) stop_problem(text_sd_damaged())
  )
  geometry <- sf::st_set_crs(geometry, NA)
  ids <- sd_shape_ids(file, pq)

  type <- as.character(sf::st_geometry_type(geometry))
  circles <- type == "POINT" & "radius" %in% names(pq)
  if (any(circles)) {
    geometry[circles] <- sf::st_buffer(geometry[circles], pq$radius[circles], nQuadSegs = 16)
    messages <- add_message(messages, "note", text_sd_circles(sum(circles)))
  }
  is_area <- circles | type %in% c("POLYGON", "MULTIPOLYGON")
  kind <- ifelse(grepl("LINE", type), "line", ifelse(grepl("POINT", type), "point", "unreadable"))
  not_drawn <- data.frame(name = ids[!is_area], class = rep(NA_character_, sum(!is_area)), type = kind[!is_area])
  if (!any(is_area)) stop_problem(text_sd_no_areas())

  geometry <- geometry[is_area] * diag(transform[1:2]) + transform[3:4]
  rois <- sf::st_sf(name = ids[is_area], class = NA_character_, geometry = geometry)
  list(
    rois = rois,
    measurements = data.frame(row.names = seq_len(nrow(rois))),
    not_drawn = not_drawn,
    messages = messages
  )
}

#' The ROI IDs: the shapes' index, as pandas saved it in the file (a column,
#' or a range of row numbers); row numbers from 0 if it says nothing
#' @noRd
sd_shape_ids <- function(file, pq) {
  n <- nrow(pq)
  kv <- tryCatch(nanoparquet::read_parquet_metadata(file)$file_meta_data$key_value_metadata[[1]], error = function(e) NULL)
  pandas <- if (!is.null(kv) && "pandas" %in% kv$key) {
    tryCatch(jsonlite::fromJSON(kv$value[kv$key == "pandas"][1], simplifyVector = FALSE), error = function(e) NULL)
  }
  index <- pandas$index_columns
  if (length(index) == 1 && is.character(index[[1]]) && index[[1]] %in% names(pq)) {
    return(sd_id_text(pq[[index[[1]]]]))
  }
  if (length(index) == 1 && is.list(index[[1]]) && identical(index[[1]]$kind, "range")) {
    r <- index[[1]]
    return(sd_id_text(r$start + (seq_len(n) - 1) * (r$step %||% 1)))
  }
  sd_id_text(seq_len(n) - 1)
}

#' IDs as text: whole numbers without decimals
#' @noRd
sd_id_text <- function(x) {
  if (is.numeric(x)) {
    out <- format(x, scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
    out[is.na(x)] <- NA_character_
    return(out)
  }
  as.character(x)
}

# ---- the table (AnnData) ------------------------------------------------------------------------------

#' Read the table: one row per ROI of the chosen shapes, the ROI ID in the
#' instance key's column, then the matrix's columns (numbers) and the other
#' obs columns
#' @noRd
sd_read_table <- function(dir, info) {
  messages <- new_messages()
  obs_attrs <- sd_attrs(file.path(dir, "obs"))
  obs_names <- unlist(obs_attrs$`column-order`)
  obs <- lapply(stats::setNames(nm = obs_names), function(n) sd_column(file.path(dir, "obs", n)))
  if (!info$instance_key %in% names(obs)) stop_problem(text_sd_no_instance_key(info$instance_key))
  ids <- sd_id_text(obs[[info$instance_key]])
  n <- length(ids)

  keep <- rep(TRUE, n)
  if (!is.na(info$region_key) && info$region_key %in% names(obs) && length(info$regions) > 1) {
    keep <- as.character(obs[[info$region_key]]) == info$shapes
  }

  features <- list()
  n_matrix <- 0L
  if (dir.exists(file.path(dir, "X"))) {
    var_names <- sd_column(file.path(dir, "var", sd_attrs(file.path(dir, "var"))$`_index` %||% "_index"))
    x <- sd_matrix(file.path(dir, "X"), n, length(var_names))
    features <- stats::setNames(lapply(seq_along(var_names), function(j) x[, j]), as.character(var_names))
    n_matrix <- length(var_names)
  }
  others <- obs[setdiff(names(obs), c(info$instance_key, info$region_key))]
  others <- lapply(others, function(v) if (is.factor(v) || is.logical(v)) as.character(v) else v)
  features <- c(features, others)
  # missing values: NA, as from a CSV (Python writes NaN)
  features <- lapply(features, function(v) {
    if (is.double(v)) v[is.nan(v)] <- NA
    v
  })
  if (length(features) == 0) stop_problem(text_sd_no_features())

  # repeated names are told apart by finish_feature_table(), as for a CSV
  table <- data.frame(c(stats::setNames(list(ids), info$instance_key), features), check.names = FALSE)
  table <- table[keep, , drop = FALSE]
  rownames(table) <- NULL

  result <- finish_feature_table(table, messages)
  result$format <- "spatialdata"
  result$id_column <- info$instance_key
  # the matrix's columns, as named in the table (right after the ID): the
  # ones "Show log2 values" changes
  result$matrix_columns <- names(result$table)[1 + seq_len(n_matrix)]
  result
}

#' Read one obs or var column: an array, or a group encoded by AnnData
#' (categorical, nullable integer, boolean or text)
#' @noRd
sd_column <- function(path) {
  if (sd_is_array(path)) return(as.vector(sd_read_array(path)))
  attrs <- sd_attrs(path)
  type <- attrs$`encoding-type` %||% ""
  if (type == "categorical") {
    codes <- as.vector(sd_read_array(file.path(path, "codes")))
    categories <- as.character(as.vector(sd_read_array(file.path(path, "categories"))))
    return(factor(ifelse(codes < 0, NA, categories[codes + 1]), levels = categories))
  }
  if (type %in% c("nullable-integer", "nullable-boolean", "nullable-string-array")) {
    values <- as.vector(sd_read_array(file.path(path, "values")))
    mask <- as.logical(as.vector(sd_read_array(file.path(path, "mask"))))
    values[mask] <- NA
    return(values)
  }
  stop_problem(text_sd_column_unknown(basename(path), type))
}

#' Read the matrix X (dense, or sparse: csr or csc) as a dense matrix with
#' `n_obs` rows
#' @noRd
sd_matrix <- function(path, n_obs, n_var) {
  if (sd_is_array(path)) {
    x <- sd_read_array(path)
    return(matrix(as.numeric(x), nrow = n_obs, ncol = n_var))
  }
  type <- sd_attrs(path)$`encoding-type` %||% ""
  if (!type %in% c("csr_matrix", "csc_matrix")) stop_problem(text_sd_column_unknown("X", type))
  data <- as.numeric(as.vector(sd_read_array(file.path(path, "data"))))
  indices <- as.vector(sd_read_array(file.path(path, "indices")))
  indptr <- as.vector(sd_read_array(file.path(path, "indptr")))
  x <- matrix(0, nrow = n_obs, ncol = n_var)
  major <- rep(seq_len(length(indptr) - 1), diff(indptr))
  if (type == "csr_matrix") x[cbind(major, indices + 1)] <- data else x[cbind(indices + 1, major)] <- data
  x
}
