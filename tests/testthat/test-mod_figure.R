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

test_that("the marker's controls set its settings; an empty field is no marker (#39)", {
  testServer(mod_figure_server, args = figure_server_args(), {
    session$setInputs(feature = "Vim", marker_feature = "")
    session$elapse(700)
    expect_true(is.na(settings()$view$marker_feature))
    expect_identical(marker_type(), "")

    session$setInputs(
      marker_feature = "Gls", marker_shape = "triangle", marker_size_pt = 9, marker_outline = TRUE,
      marker_outline_color = "#FFFFFF", marker_number_palette = "PuOr", marker_reverse_palette = TRUE,
      marker_category_palette = "Dark2"
    )
    session$elapse(700)
    s <- settings()
    expect_identical(s$view$feature, "Vim")
    expect_identical(s$view$marker_feature, "Gls")
    expect_identical(marker_type(), "number")
    expect_identical(s$style$marker_shape, "triangle")
    expect_identical(s$style$marker_size_pt, 9)
    expect_identical(s$style$marker_outline_color, "#FFFFFF")
    expect_identical(s$style$marker_number_palette, "PuOr")
    expect_true(s$style$marker_reverse_palette)
    expect_identical(s$style$marker_category_palette, "Dark2")

    # no outline: the box off
    session$setInputs(marker_outline = FALSE)
    expect_true(is.na(settings()$style$marker_outline_color))
    # a category feature
    session$setInputs(marker_feature = "Grade")
    expect_identical(marker_type(), "category")
    # emptied: no marker
    session$setInputs(marker_feature = "")
    expect_true(is.na(settings()$view$marker_feature))
  })
})

test_that("the marker's range and title fields are its feature's, the same as when it colors the ROIs (#39)", {
  testServer(mod_figure_server, args = figure_server_args(), {
    session$setInputs(
      feature = "Vim", color_min = NA, color_max = NA, legend_title = "",
      marker_feature = "Gls", marker_color_min = NA, marker_color_max = NA, marker_legend_title = ""
    )
    session$elapse(700)
    expect_identical(marker_range_fields$feature(), "Gls")
    expect_identical(marker_title_feature(), "Gls")

    # typed in the marker's fields: Gls's range and title
    session$setInputs(marker_color_min = 5, marker_color_max = 15, marker_legend_title = "pS72 / Gls")
    session$elapse(700)
    expect_identical(color_range(), list(Gls = list(min = 5, max = 15)))
    expect_identical(legend_titles(), list(Gls = "pS72 / Gls"))
    s <- settings()
    expect_identical(s$color_range$Gls, list(min = 5, max = 15))
    expect_identical(legend_title(s, "Gls"), "pS72 / Gls")
    # the fill's fields are still Vim's
    expect_identical(range_feature(), "Vim")
    expect_identical(title_feature(), "Vim")

    # Gls colors the ROIs: its fields there are filled for Gls, and its
    # range and title stay
    session$setInputs(feature = "Gls", marker_feature = "")
    expect_identical(range_feature(), "Gls")
    expect_identical(title_feature(), "Gls")
    expect_true(is.na(marker_range_fields$feature()))
    session$setInputs(color_min = 5L, color_max = 15L, legend_title = "pS72 / Gls")
    session$elapse(700)
    expect_identical(color_range(), list(Gls = list(min = 5, max = 15)))
    expect_identical(legend_titles(), list(Gls = "pS72 / Gls"))
  })
})

test_that("the box 'Title in italics' is kept per feature, for the fill's and the marker's legend", {
  saved <- reactiveVal(NULL)
  testServer(mod_figure_server, args = figure_server_args(saved), {
    session$setInputs(feature = "Vim", legend_title = "", legend_italic = FALSE)
    session$elapse(700)
    session$setInputs(legend_italic = TRUE)
    expect_identical(italic_titles(), "Vim")
    expect_identical(settings()$italic_titles, "Vim")

    # another feature: its box is unticked, a click is its own
    session$setInputs(feature = "Gls")
    session$setInputs(legend_italic = FALSE)
    expect_identical(italic_titles(), "Vim")
    session$setInputs(legend_italic = TRUE)
    expect_identical(italic_titles(), c("Vim", "Gls"))

    # Vim as the marker: its box there is Vim's; unticked, Vim is upright
    session$setInputs(marker_feature = "Vim", marker_legend_title = "", marker_legend_italic = TRUE)
    session$elapse(700)
    expect_identical(marker_title_feature(), "Vim")
    session$setInputs(marker_legend_italic = FALSE)
    expect_identical(italic_titles(), "Gls")

    # saved work puts its features back
    saved(list(content = reopened(fixture_saved_work())))
    session$flushReact()
    expect_identical(italic_titles(), "Vim")
  })
})

test_that("a marker feature renamed with the features waits for its new name; the same name does not wait (#39)", {
  d <- reactiveVal(fixture_dataset())
  parts <- fixture_parts()
  args <- list(dataset = d, messages = reactive(new_messages()), image = reactive(parts$image))
  renamed <- function(dataset, from, to) {
    names(dataset$features)[names(dataset$features) == from] <- to
    for (part in c("feature_keys", "feature_labels", "column_types")) {
      names(dataset[[part]])[names(dataset[[part]]) == from] <- to
    }
    dataset$feature_labels[[to]] <- to
    dataset
  }
  testServer(mod_figure_server, args = args, {
    session$setInputs(feature = "Vim", marker_feature = "Gls")
    expect_identical(settings()$view$marker_feature, "Gls")

    # a new feature list with Gls in it: sent again with Gls, no waiting,
    # and taking the marker away works
    more <- d()
    more$features$Extra <- 1
    more$feature_keys[["Extra"]] <- "Extra"
    more$feature_labels[["Extra"]] <- "Extra"
    more$column_types[["Extra"]] <- "number"
    d(more)
    session$flushReact()
    expect_identical(marker_feature(), "Gls")
    session$setInputs(marker_feature = "")
    expect_true(is.na(settings()$view$marker_feature))

    # Gls renamed (its key stays): the field has the old name until the new
    # one comes back, and the figure waits meanwhile, also if the field is
    # empty for a moment
    session$setInputs(marker_feature = "Gls")
    d(renamed(d(), "Gls", "GLS_HUMAN"))
    session$flushReact()
    expect_error(marker_feature(), class = "shiny.silent.error")
    session$setInputs(marker_feature = "")
    expect_error(marker_feature(), class = "shiny.silent.error")
    session$setInputs(marker_feature = "GLS_HUMAN")
    expect_identical(settings()$view$marker_feature, "GLS_HUMAN")
    # then taken away by the user: no marker
    session$setInputs(marker_feature = "")
    expect_true(is.na(settings()$view$marker_feature))
  })
})

test_that("the figure's layout counts the marker's legend (#39)", {
  testServer(mod_figure_server, args = figure_server_args(), {
    session$setInputs(feature = "Vim", width_mm = 120, height_auto = TRUE, marker_feature = "")
    session$elapse(700)
    without <- fitted_height()
    session$setInputs(marker_feature = "Grade")
    session$elapse(700)
    expect_identical(layout_settings(list(width_mm = 120))$view$marker_feature, "Grade")
    expect_lt(fitted_height(), without) # the legend is wider: less room for the image
  })
})

test_that("a size the app wrote is known when the browser sends it back, however late; a typed one is not (#24)", {
  written <- numeric()
  local_mocked_bindings(updateNumericInput = function(session, inputId, label = NULL, value = NULL, min = NULL, max = NULL, step = NULL) {
    if (inputId == "height_mm") written <<- c(written, value)
  }, .package = "roiprotbrowser")
  testServer(mod_figure_server, args = figure_server_args(), {
    written <<- numeric()
    # several writes while the app is busy, the replies all late, in order
    height_field$write(150)
    height_field$write(150) # the same value is not written twice in a row
    height_field$write(160)
    height_field$write(170)
    expect_identical(written, c(150, 160, 170))
    Sys.sleep(5.5) # longer than the 5 s the app used to wait for a reply
    expect_false(height_field$typed(150))
    expect_false(height_field$typed(160))
    expect_false(height_field$typed(170))
    # a value the app did not write is typed, and kept
    expect_true(height_field$typed(165))
    expect_identical(height_field$kept(), 165)
    # once answered, a write is no longer waiting: the same value typed again
    # later is typed
    height_field$write(180)
    expect_false(height_field$typed(180))
    expect_true(height_field$typed(170))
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

test_that("the switch the app writes, answered late, is not a switch by the user (#24)", {
  types <- reactiveVal(list())
  first <- fixture_dataset()
  args <- figure_server_args()
  # the dataset is built again from the types, as app_dataset() does
  args$dataset <- reactive(set_column_types(first, types()))
  args$column_types <- types
  testServer(mod_figure_server, args = args, {
    # Actb is shown; the app writes its type, a number, into the switch
    session$setInputs(feature = "Actb")
    expect_identical(feature_type(), "number")

    # the user makes it a category, which builds the dataset again
    session$setInputs(feature_type = "category")
    expect_identical(types(), list(Actb = "category"))
    expect_identical(feature_type(), "category")

    # the browser answers the app's own write only now, with the type as it
    # was. Taken for a switch by the user, it undid the user's own, the
    # dataset was built again and the switch written again: the two types
    # flipped without end, about a figure a second (#24)
    session$setInputs(feature_type = "number")
    expect_identical(types(), list(Actb = "category"))
    expect_identical(feature_type(), "category")

    # a switch by the user is still made, for the feature it was made for
    session$setInputs(feature = "Vim")
    expect_identical(feature_type(), "number")
    session$setInputs(feature_type = "category")
    expect_identical(types(), list(Actb = "category", Vim = "category"))
    expect_identical(feature_type(), "category")
  })
})

test_that("the switch written for the feature shown first, answered after saved work shows another, is not a switch", {
  types <- reactiveVal(list())
  saved <- reactiveVal(NULL)
  first <- fixture_dataset()
  args <- figure_server_args(saved)
  args$dataset <- reactive(set_column_types(first, types()))
  args$column_types <- types
  testServer(mod_figure_server, args = args, {
    # the files are in and their first feature is a category (e.g. a
    # Region column): the app writes Categories into the switch
    session$setInputs(feature = "Grade")
    expect_identical(feature_type(), "category")

    # saved work for Vim, a number, is put back; Vim is shown and the app
    # writes Numbers into the switch
    saved(list(content = reopened(fixture_saved_work())))
    session$flushReact()
    session$setInputs(feature = "Vim")
    expect_identical(feature_type(), "number")

    # only now does the browser answer the first write (with large files it
    # is slow), then the second: neither is a switch by the user
    session$setInputs(feature_type = "category")
    session$setInputs(feature_type = "number")
    expect_length(types(), 0)
    expect_identical(feature_type(), "number")

    # a switch by the user is still made
    session$setInputs(feature_type = "category")
    expect_identical(types(), list(Vim = "category"))
    expect_identical(feature_type(), "category")
  })
})
