test_that("the demo folder's demo.txt names the four files, the saved work and the note", {
  folder <- local_demo_folder()
  demo <- read_demo_folder(folder)
  expect_named(demo$files, c("image", "rois", "project", "table"))
  expect_identical(vapply(demo$files, `[[`, "", "name"), c(
    image = "image.png", rois = "rois.geojson", project = "project.qpproj", table = "features.csv"
  ))
  expect_true(all(file.exists(vapply(demo$files, `[[`, "", "path"))))
  expect_identical(demo$saved$name, "work-example.zip")
  expect_identical(demo$note, "The values are made up.")
  # the image's checksum, as the upload keeps it
  expect_identical(demo$image_md5, file_fingerprint(test_path("fixtures", "image.png"))$md5)
  # and the table's (it starts with log2 values)
  expect_identical(demo$table_md5, file_fingerprint(test_path("fixtures", "features.csv"))$md5)
})

test_that("saved work and the note can be left out; other files and comments are fine", {
  folder <- local_demo_folder(saved = FALSE, note = NULL)
  file.copy(test_path("fixtures", "features.tsv"), folder)
  demo <- read_demo_folder(folder)
  expect_null(demo$saved)
  expect_null(demo$note)
  # spaces and capitals are forgiven
  folder <- local_demo_folder(saved = FALSE, lines = c(
    "  IMAGE :image.png", "rois:   rois.geojson", "project: project.qpproj", "table: features.csv  "
  ))
  expect_identical(read_demo_folder(folder)$files$table$name, "features.csv")
})

test_that("a mistake in the demo folder stops with a message that says what is wrong", {
  expect_error(read_demo_folder(file.path(tempdir(), "no-such-demo-folder")), "was not found")
  expect_error(read_demo_folder(NULL), "was not found")

  folder <- local_demo_folder(saved = FALSE)
  unlink(file.path(folder, "demo.txt"))
  expect_error(read_demo_folder(folder), "has no demo.txt")

  four <- c("image: image.png", "rois: rois.geojson", "project: project.qpproj", "table: features.csv")
  expect_error(read_demo_folder(local_demo_folder(lines = c(four, "just a file name"))), "is not \"kind: file name\"")
  expect_error(read_demo_folder(local_demo_folder(lines = c(four, "picture: image.png"))), "\"picture\", which the app does not know")
  expect_error(read_demo_folder(local_demo_folder(lines = c(four, "image: image.png"))), "\"image\" twice")
  expect_error(read_demo_folder(local_demo_folder(lines = four[1:2])), "does not name the project, table")
  expect_error(
    read_demo_folder(local_demo_folder(lines = c(four[-4], "table: missing.csv"))),
    "file for \"table\", \"missing.csv\", is not in its folder"
  )
})

test_that("run_app() reads the demo folder once, when it starts, and stops on a mistake", {
  withr::local_envvar(APP_USER = NA, APP_PASSWORD = NA)
  expect_error(run_app(demo_data = file.path(tempdir(), "no-such-demo-folder")), "was not found")
  app <- run_app(demo_data = local_demo_folder())
  expect_s3_class(app, "shiny.appobj")
})

test_that("a demo folder can name a feature metadata table (#21)", {
  demo <- read_demo_folder(local_demo_folder(metadata = TRUE))
  expect_named(demo$files, c("image", "rois", "project", "table", "metadata"))
  expect_identical(demo$files$metadata$name, "metadata.csv")
  expect_true(file.exists(demo$files$metadata$path))
})
