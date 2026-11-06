# The figure module's server, without a browser (shiny::testServer), with
# the made-up files. These tests send the browser's replies in an order a
# slow computer can give, which the app tests can only meet by chance.

figure_server_args <- function() {
  parts <- fixture_parts()
  d <- fixture_dataset()
  list(dataset = reactive(d), messages = reactive(new_messages()), image = reactive(parts$image))
}

test_that("a color range the app wrote for another feature is not taken for a typed one", {
  testServer(mod_figure_server, args = figure_server_args(), {
    session$setInputs(feature = "Vim", color_min = NA, color_max = NA) # the page as it starts
    session$elapse(700)
    session$setInputs(color_min = 0, color_max = 10)
    session$elapse(700)
    expect_identical(color_range(), list(Vim = list(min = 0, max = 10)))

    # the app fills the fields for Gls (empty), then for Vim (0 to 10); the
    # browser's reply with Vim's range comes in after Gls is shown again
    session$setInputs(feature = "Gls", color_min = NA, color_max = NA)
    session$elapse(700)
    session$setInputs(feature = "Vim")
    session$setInputs(feature = "Gls")
    session$setInputs(color_min = 0L, color_max = 10L)
    session$elapse(700)
    expect_identical(color_range(), list(Vim = list(min = 0, max = 10)))

    # typed for Gls by the user: kept for Gls
    session$setInputs(color_min = 1, color_max = 5)
    session$elapse(700)
    expect_identical(color_range()$Gls, list(min = 1, max = 5))
  })
})

test_that("a legend title the app wrote for another feature is not taken for a typed one", {
  testServer(mod_figure_server, args = figure_server_args(), {
    session$setInputs(feature = "Vim", legend_title = "") # the page as it starts
    session$elapse(700)
    session$setInputs(legend_title = "Vimentin")
    session$elapse(700)
    expect_identical(legend_titles(), list(Vim = "Vimentin"))

    session$setInputs(feature = "Gls", legend_title = "")
    session$elapse(700)
    session$setInputs(feature = "Vim")
    session$setInputs(feature = "Gls")
    session$setInputs(legend_title = "Vimentin")
    session$elapse(700)
    expect_identical(legend_titles(), list(Vim = "Vimentin"))

    session$setInputs(legend_title = "Glutaminase")
    session$elapse(700)
    expect_identical(legend_titles()$Gls, "Glutaminase")
  })
})

test_that("feature_fills() knows the values the app wrote for other features, for a few seconds", {
  fills <- feature_fills(seconds = 60)
  fills$add("Vim", list(min = 0, max = 10))
  expect_true(fills$from_other("Gls", list(min = 0, max = 10)))
  expect_false(fills$from_other("Vim", list(min = 0, max = 10)))
  expect_false(fills$from_other("Gls", list(min = 1, max = 10)))
  old <- feature_fills(seconds = 0)
  old$add("Vim", "Vimentin")
  expect_false(old$from_other("Gls", "Vimentin"))
})
