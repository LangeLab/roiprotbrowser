# The dataset module on its own, with the upload's reactives stood in for.

# What mod_upload_server() returns, with the made-up files read; `set_table()`
# puts in another table (a fixture's name).
fake_upload_parts <- function(table = "spectronaut_report.tsv") {
  parts <- fixture_parts()
  read_table <- function(name) {
    list(part = read_feature_table(test_path("fixtures", name)), file = file_fingerprint(test_path("fixtures", name)))
  }
  current <- reactiveVal(read_table(table))
  files <- fixture_files()
  list(
    image = reactive(parts$image), rois = reactive(parts$rois), project = reactive(parts$project),
    table = reactive(current()$part), spatialdata = reactive(NULL), metadata = reactive(NULL),
    source = reactive("qupath"),
    files = reactive(c(files[setdiff(names(files), "table")], list(table = current()$file))),
    set_table = function(name) current(read_table(name))
  )
}

test_that("the demo's Spectronaut report starts with log2 values; another table without", {
  upload <- fake_upload_parts()
  demo <- list(table_md5 = file_fingerprint(test_path("fixtures", "spectronaut_report.tsv"))$md5)
  testServer(mod_dataset_server, args = list(upload = upload, demo = demo), {
    session$flushReact()
    expect_true(session$returned$dataset()$table$log2)
    # it can be unticked
    session$setInputs(log2 = FALSE)
    expect_false(session$returned$dataset()$table$log2)
    # another table: the report's values
    upload$set_table("features.csv")
    session$flushReact()
    expect_false(isTRUE(session$returned$dataset()$table$log2))
  })
})

test_that("without demo data, a Spectronaut report starts with the report's values", {
  upload <- fake_upload_parts()
  testServer(mod_dataset_server, args = list(upload = upload), {
    session$flushReact()
    expect_false(session$returned$dataset()$table$log2)
  })
})

test_that("a demo table that is not a Spectronaut report has no log2 choice", {
  upload <- fake_upload_parts("features.csv")
  demo <- list(table_md5 = file_fingerprint(test_path("fixtures", "features.csv"))$md5)
  testServer(mod_dataset_server, args = list(upload = upload, demo = demo), {
    session$flushReact()
    expect_null(session$returned$choices()$log2)
  })
})
