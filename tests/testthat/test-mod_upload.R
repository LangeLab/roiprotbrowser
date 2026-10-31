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
