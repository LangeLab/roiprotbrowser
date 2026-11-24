# An upload as Shiny gives it: the file copied into its own folder inside
# R's temporary folder, and the input's table.
fake_upload <- function(fixture) {
  folder <- tempfile("upload-")
  dir.create(folder)
  path <- file.path(folder, paste0("0.", tools::file_ext(fixture)))
  file.copy(test_path("fixtures", fixture), path)
  data.frame(name = fixture, size = file.size(path), type = "", datapath = path)
}

test_that("each upload is read once, and a file that cannot be used shows its problem", {
  testServer(mod_upload_server, {
    session$setInputs(image = fake_upload("image.png"))
    expect_identical(session$returned$image()$width, 200L)
    expect_null(output$image_status$html)

    session$setInputs(rois = fake_upload("features.csv"))
    expect_null(session$returned$rois())
    expect_match(as.character(output$rois_status$html), "roiprot-problem", fixed = TRUE)
  })
})

test_that("a file is in once it was read without a problem", {
  expect_identical(
    files_in(list()),
    c(image = FALSE, rois = FALSE, project = FALSE, table = FALSE, spatialdata = FALSE, metadata = FALSE)
  )
  testServer(mod_upload_server, {
    session$setInputs(image = fake_upload("image.png"), rois = fake_upload("features.csv"))
    expect_identical(files_in(session$returned$files()), c(image = TRUE, rois = FALSE, project = FALSE, table = FALSE, spatialdata = FALSE, metadata = FALSE))
    session$setInputs(rois = fake_upload("rois.geojson"))
    expect_true(files_in(session$returned$files())[["rois"]])
    # a file with a problem in place of a good one: not in any more
    session$setInputs(image = fake_upload("features.csv"))
    expect_false(files_in(session$returned$files())[["image"]])
  })
})

test_that("a file stopped in the browser gets the size message, and the last good file stays", {
  testServer(mod_upload_server, {
    session$setInputs(table = fake_upload("features.csv"))
    session$setInputs(table_too_large = list(size = 450 * 1024^2))
    expect_match(
      as.character(output$table_status$html),
      "This table is 450 MB; the limit is 200 MB. Please remove the columns you do not need", fixed = TRUE
    )
    expect_false(is.null(session$returned$table()))
  })
})

test_that("upload folders are deleted when a file is replaced and when the session ends", {
  first <- fake_upload("image.png")
  second <- fake_upload("image.png")
  table <- fake_upload("features.csv")
  testServer(mod_upload_server, {
    session$setInputs(image = first, table = table)
    session$setInputs(image = second)
    expect_false(dir.exists(dirname(first$datapath)))
    expect_true(dir.exists(dirname(second$datapath)))
    session$close()
  })
  expect_false(dir.exists(dirname(second$datapath)))
  expect_false(dir.exists(dirname(table$datapath)))
})

test_that("only folders inside R's temporary folder are deleted", {
  expect_false(remove_upload(NULL))
  expect_false(remove_upload(test_path("fixtures")))
  expect_true(dir.exists(test_path("fixtures")))
})

test_that("the name and checksum of each file in use are kept", {
  testServer(mod_upload_server, {
    session$setInputs(image = fake_upload("image.png"), table = fake_upload("features.csv"))
    files <- session$returned$files()
    expect_identical(files$image[c("name", "md5")], fixture_files()$image)
    expect_identical(files$table[c("name", "md5")], fixture_files()$table)
    expect_true(file.exists(files$image$path))
    # a file that cannot be used has no fingerprint
    session$setInputs(rois = fake_upload("features.csv"))
    expect_null(session$returned$files()$rois)
  })
})

test_that("the demo files are read like uploads, with a note, and their folder is never deleted", {
  demo <- read_demo_folder(local_demo_folder(saved = FALSE))
  table <- fake_upload("features.tsv")
  testServer(mod_upload_server, {
    session$setInputs(table = table)
    session$returned$use_demo(demo$files)
    session$flushReact()
    expect_identical(files_in(session$returned$files()), c(image = TRUE, rois = TRUE, project = TRUE, table = TRUE, spatialdata = FALSE, metadata = FALSE))
    expect_identical(session$returned$image()$width, 200L)
    expect_identical(session$returned$files()$table[c("name", "md5")], fixture_files()$table)
    expect_match(as.character(output$rois_status$html), "Demo data: \"rois.geojson\"", fixed = TRUE)
    # the uploaded table it replaced is deleted
    expect_false(dir.exists(dirname(table$datapath)))

    # replaced by an upload: the demo file stays
    session$setInputs(image = fake_upload("image.jpg"))
    expect_true(file.exists(demo$files$image$path))
  })
  # nor when the session ends
  expect_true(all(file.exists(vapply(demo$files, `[[`, "", "path"))))
})

test_that("files from saved work are read like uploads, with a note next to their field", {
  copy <- function(fixture) fake_upload(fixture)$datapath
  saved <- list(
    image = list(path = copy("image.png"), name = "image.png"),
    rois = list(path = copy("rois.geojson"), name = "rois.geojson")
  )
  project <- list(part = fixture_parts()$project, fingerprint = fixture_files()$project)
  table <- fake_upload("features.csv")
  testServer(mod_upload_server, {
    session$setInputs(table = table)
    session$returned$use_saved(saved, project)
    session$flushReact()
    expect_identical(session$returned$image()$width, 200L)
    expect_identical(session$returned$files()$rois[c("name", "md5")], fixture_files()$rois)
    expect_match(as.character(output$image_status$html), "From your saved work: \"image.png\"", fixed = TRUE)
    # the project: what the app read from it, without a file
    expect_identical(session$returned$project()$images, fixture_parts()$project$images)
    expect_identical(session$returned$files()$project, fixture_files()$project)
    # the saved work had no table: the uploaded one is gone
    expect_null(session$returned$table())
    expect_null(session$returned$files()$table)
    expect_false(dir.exists(dirname(table$datapath)))
  })
})

test_that("a feature metadata table is read with the files of either choice (#21)", {
  testServer(mod_upload_server, {
    session$setInputs(metadata = fake_upload("feature_metadata.csv"))
    expect_identical(names(session$returned$metadata()$table)[1], "Protein group")
    expect_identical(session$returned$files()$metadata$name, "feature_metadata.csv")
    session$setInputs(source = "spatialdata")
    expect_false(is.null(session$returned$metadata()))
    expect_false(is.null(session$returned$files()$metadata))
    # a file that cannot be used shows its problem
    session$setInputs(metadata = fake_upload("image.png"))
    expect_null(session$returned$metadata())
    expect_match(as.character(output$metadata_status$html), "roiprot-problem", fixed = TRUE)
    session$setInputs(metadata_too_large = list(size = 60 * 1024^2))
    expect_match(
      as.character(output$metadata_status$html), "This feature metadata table is 60 MB; the limit is 50 MB.", fixed = TRUE
    )
  })
})

test_that("the metadata field is shown for both choices", {
  ui <- as.character(mod_upload_ui("upload"))
  # the block around the field has no "-only" class of one choice
  before <- substr(ui, 1, regexpr('for="upload-metadata"', ui, fixed = TRUE))
  blocks <- regmatches(before, gregexpr('class="roiprot-upload[^"]*"', before))[[1]]
  expect_identical(utils::tail(blocks, 1), 'class="roiprot-upload"')
  expect_match(ui, "data-max-mb=\"50\"", fixed = TRUE)
})

test_that("the demo's feature metadata table is read with its files, and none clears an uploaded one (#21)", {
  with_metadata <- read_demo_folder(local_demo_folder(saved = FALSE, metadata = TRUE))
  without <- read_demo_folder(local_demo_folder(saved = FALSE))
  testServer(mod_upload_server, {
    session$returned$use_demo(with_metadata$files)
    session$flushReact()
    expect_identical(session$returned$files()$metadata$name, "metadata.csv")
    expect_match(as.character(output$metadata_status$html), "Demo data: \"metadata.csv\"", fixed = TRUE)
    session$returned$use_demo(without$files)
    session$flushReact()
    expect_null(session$returned$metadata())
    # the demo folder is never deleted
    expect_true(file.exists(with_metadata$files$metadata$path))
  })
})
