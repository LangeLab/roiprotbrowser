# The figure module's server, without a browser (shiny::testServer), with
# the made-up files. These tests send the browser's replies in an order a
# slow computer can give, which the app tests can only meet by chance.

figure_server_args <- function(restore = reactive(NULL)) {
  parts <- fixture_parts()
  d <- fixture_dataset()
  list(dataset = reactive(d), messages = reactive(new_messages()), image = reactive(parts$image), restore = restore)
}

test_that("saved work fills the color range and legend title only once its feature is shown", {
  saved <- reactiveVal(NULL)
  testServer(mod_figure_server, args = figure_server_args(saved), {
    # the page as it starts: the first feature, empty fields
    session$setInputs(feature = "Gls", color_min = NA, color_max = NA, legend_title = "")
    session$elapse(700)

    # saved work for Vim is put back while Gls is still shown: the fields
    # stay Gls's, so the browser's reply cannot carry Vim's range or title
    saved(list(content = reopened(fixture_saved_work())))
    session$flushReact()
    expect_identical(range_feature(), "Gls")
    expect_identical(title_feature(), "Gls")
    session$setInputs(color_min = NA, color_max = NA, legend_title = "")
    session$elapse(700)
    expect_identical(color_range(), list(Vim = list(min = 0, max = 10), Actb = list(min = NA_real_, max = 5)))
    expect_identical(legend_titles(), list(Vim = "Vimentin (a.u.)", Actb = "Actin"))

    # Vim is shown: now its fields are filled, and the reply keeps them
    session$setInputs(feature = "Vim")
    expect_identical(range_feature(), "Vim")
    expect_identical(title_feature(), "Vim")
    session$setInputs(color_min = 0L, color_max = 10L, legend_title = "Vimentin (a.u.)")
    session$elapse(700)
    expect_identical(color_range()$Vim, list(min = 0, max = 10))
    expect_null(color_range()$Gls)
    expect_null(legend_titles()$Gls)
  })
})

test_that("a range or title cleared just after switching features is cleared", {
  testServer(mod_figure_server, args = figure_server_args(), {
    session$setInputs(feature = "Vim", color_min = NA, color_max = NA, legend_title = "")
    session$elapse(700)
    session$setInputs(color_min = 0, color_max = 10, legend_title = "Vimentin")
    session$elapse(700)
    expect_identical(color_range(), list(Vim = list(min = 0, max = 10)))
    expect_identical(legend_titles(), list(Vim = "Vimentin"))

    # to Gls (empty fields) and back, then emptied at once
    session$setInputs(feature = "Gls", color_min = NA, color_max = NA, legend_title = "")
    session$elapse(700)
    session$setInputs(feature = "Vim", color_min = 0L, color_max = 10L, legend_title = "Vimentin")
    session$elapse(700)
    session$setInputs(color_min = NA, color_max = NA, legend_title = "")
    session$elapse(700)
    expect_length(color_range(), 0)
    expect_length(legend_titles(), 0)
  })
})

test_that("a reply still waiting when the user goes back to a feature stays with its own feature (#35)", {
  testServer(mod_figure_server, args = figure_server_args(), {
    session$setInputs(feature = "Vim", color_min = NA, color_max = NA, legend_title = "")
    session$elapse(700)
    session$setInputs(color_min = 0, color_max = 10, legend_title = "Vimentin")
    session$elapse(700)

    # to Gls: the browser's reply (empty fields) still waits its 600 ms
    # when Vim is shown again (e.g. with the back link), before Vim's reply
    session$setInputs(feature = "Gls")
    session$setInputs(color_min = NA, color_max = NA, legend_title = "")
    session$elapse(100)
    session$setInputs(feature = "Vim")
    session$elapse(700)
    expect_identical(color_range(), list(Vim = list(min = 0, max = 10)))
    expect_identical(legend_titles(), list(Vim = "Vimentin"))
  })
})

test_that("a label text typed just before the dataset is made again is kept (#24)", {
  # what the app writes into the label text field, which the browser then
  # sends back
  written <- character()
  local_mocked_bindings(updateTextInput = function(session, inputId, label = NULL, value = NULL, placeholder = NULL) {
    if (identical(inputId, "label_text")) written <<- c(written, value)
  }, .package = "roiprotbrowser")
  d <- fixture_dataset()
  data <- reactiveVal(d)
  args <- figure_server_args()
  args$dataset <- data
  testServer(mod_figure_server, args = args, {
    session$setInputs(feature = "Vim", labels_show = "id", label_roi = "roi_2", label_text = "roi_2")
    session$elapse(700)
    written <<- character()

    # typed, and the dataset made again (e.g. by the number or category
    # switch) before the app has kept it (it waits 600 ms after typing)
    session$setInputs(label_text = "Tumor A")
    data(set_column_types(d, list(Vim = "category")))
    session$flushReact()
    # the browser sends back what the app wrote, if anything
    if (length(written) > 0) session$setInputs(label_text = written[length(written)])
    session$elapse(700)
    expect_identical(written, character())
    expect_identical(label_edits(), list(roi_2 = "Tumor A"))
  })
})

test_that("the label text field is filled when the label or its text changes", {
  written <- character()
  local_mocked_bindings(updateTextInput = function(session, inputId, label = NULL, value = NULL, placeholder = NULL) {
    if (identical(inputId, "label_text")) written <<- c(written, value)
  }, .package = "roiprotbrowser")
  d <- fixture_dataset()
  text <- function(f, show, roi) unname(label_texts(d, settings_for(f, labels = list(show = show)))[[roi]])
  last <- function() written[length(written)]
  testServer(mod_figure_server, args = figure_server_args(), {
    session$setInputs(feature = "Vim", labels_show = "id", label_roi = "roi_1")
    expect_identical(last(), "roi_1")
    # what labels show, the feature and the label change the text
    session$setInputs(labels_show = "id and value")
    expect_identical(last(), text("Vim", "id and value", "roi_1"))
    session$setInputs(feature = "Gls")
    expect_identical(last(), text("Gls", "id and value", "roi_1"))
    expect_false(identical(text("Gls", "id and value", "roi_1"), text("Vim", "id and value", "roi_1")))
    session$setInputs(label_roi = "roi_3")
    expect_identical(last(), text("Gls", "id and value", "roi_3"))
    # an edit is not written back; "Use the automatic text" fills the field
    n <- length(written)
    session$setInputs(label_text = "Tumor B")
    session$elapse(700)
    expect_identical(label_edits(), list(roi_3 = "Tumor B"))
    expect_length(written, n)
    session$setInputs(label_reset = 1)
    expect_length(written, n + 1)
    expect_identical(last(), text("Gls", "id and value", "roi_3"))
  })
})

test_that("the figure says whether only the image zooms (#37)", {
  testServer(mod_figure_server, args = figure_server_args(), {
    session$setInputs(feature = "Gls")
    expect_true(figure()$x$zoom_image)
  })
  args <- figure_server_args()
  args$zoom_image <- FALSE
  testServer(mod_figure_server, args = args, {
    session$setInputs(feature = "Gls")
    expect_false(figure()$x$zoom_image)
  })
})

test_that("the figure says which image and crop it shows, so the browser knows when to keep the zoom", {
  parts <- fixture_parts()
  image <- reactiveVal(parts$image)
  args <- figure_server_args()
  args$image <- image
  testServer(mod_figure_server, args = args, {
    session$setInputs(feature = "Gls")
    whole <- view_area()

    # a feature or style change: the same image and area
    session$setInputs(feature = "Vim", roi_opacity = 0.5)
    expect_identical(view_area(), whole)

    # a crop: another area
    crop(list(x_min = 50, x_max = 150, y_min = 50, y_max = 150))
    session$flushReact()
    expect_false(identical(view_area(), whole))
    crop(NULL)
    session$flushReact()
    expect_identical(view_area(), whole)

    # another image of the same size, without a crop: not the same
    other <- parts$image
    attr(other, "upload") <- 2
    image(other)
    session$flushReact()
    expect_false(identical(view_area(), whole))
  })
})
