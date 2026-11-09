test_that("the help page has the QuPath export steps, the downscale rule and the checks", {
  page <- as.character(help_page())
  for (heading in c("Prepare your files", "1. The image", "Which downscale factor?", "2. The ROI file (GeoJSON)",
                    "3. The QuPath project file", "4. The feature table", "Option A: your own table",
                    "Option B: a Spectronaut protein report", "What the app checks", "Size limits")) {
    expect_match(page, sprintf(">%s</h", heading), fixed = TRUE, label = heading)
  }
  for (step in c("Rendered RGB (with overlays)", "Hide all annotations and detections", "nothing is selected",
                 "divide it by 10,000 and round up", "Export as GeoJSON", "annotations only", "FeatureCollection",
                 "JPEG also works", "does not have the same shape",
                 # the Spectronaut report: the columns it needs, and how samples find their ROI
                 "PG.ProteinGroups", "one <code>PG.Quantity</code> column per sample", "tab-separated",
                 "must contain its QuPath ROI name", "Feature names from", "Show log2 values",
                 # the values are not normalized by the app: that is chosen in Spectronaut
                 "does not normalize them", "cross-run normalization", "is your responsibility")) {
    expect_match(page, step, fixed = TRUE, label = step)
  }
})

test_that("the help page gives the app's limits", {
  page <- as.character(help_page())
  expect_no_match(page, "{{", fixed = TRUE)
  expect_match(page, "up to 100 million pixels (e.g. 10,000", fixed = TRUE)
  expect_match(page, "<td>100 million pixels and 300 MB</td>", fixed = TRUE)
  expect_match(page, "<td>500 MB</td>", fixed = TRUE)

  changed <- as.character(help_page(utils::modifyList(upload_limits(), list(image_pixels = 50e6, table_mb = 1000))))
  expect_match(changed, "up to 50 million pixels", fixed = TRUE)
  expect_match(changed, "<td>1,000 MB</td>", fixed = TRUE)
})

test_that("each screenshot still to add is marked on the page, with its own file name", {
  page <- as.character(help_page())
  boxes <- regmatches(page, gregexpr("(?s)<div class=\"roiprot-screenshot-placeholder\">.*?</div>", page, perl = TRUE))[[1]]
  expect_length(boxes, 4)
  for (box in boxes) expect_match(box, "Screenshot to add:", fixed = TRUE)
  files <- regmatches(boxes, regexpr("qupath-[a-z-]+\\.png", boxes))
  expect_length(unique(files), 4)
  # the note on where the screenshots go stays in the file, not on the page
  expect_no_match(page, "unpublished data", fixed = TRUE)
  source <- readLines(app_sys("app", "help", "prepare_files.md"), encoding = "UTF-8")
  expect_true(any(grepl("must show NO unpublished data", source, fixed = TRUE)))
  expect_true(any(grepl("inst/app/www/help/", source, fixed = TRUE)))
})

test_that("the How to use page has the five steps, the tips and the three ways to save", {
  page <- as.character(guide_page())
  for (heading in c("How to use the app in 2 min", "Your files", "View", "Style", "Export", "Save your work",
                    "Good to know", "Zooming is just for looking", "Click an ROI", "The screen is not the file",
                    "Coming back later", "Settings only", "Everything", "Style only")) {
    expect_match(page, sprintf(">%s</h", heading), fixed = TRUE, label = heading)
  }
  # the limit is filled in, and the editing note stays in the file
  expect_no_match(page, "{{", fixed = TRUE)
  expect_match(page, "up to 500 MB", fixed = TRUE)
  expect_no_match(page, "Edit the words freely", fixed = TRUE)
  # the names it uses are the ones on the screen
  expect_match(page, "Crop to this view", fixed = TRUE)
  expect_match(page, "Continue saved work", fixed = TRUE)
  expect_match(page, "Screen image size", fixed = TRUE)
})
