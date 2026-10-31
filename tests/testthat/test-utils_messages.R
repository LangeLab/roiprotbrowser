test_that("new_messages() makes a level + text table", {
  m <- new_messages()
  expect_identical(names(m), c("level", "text"))
  expect_identical(nrow(m), 0L)

  m <- add_message(m, "note", "Good to know.")
  m <- add_message(m, "warning", "Please check.")
  expect_identical(m$level, c("note", "warning"))
  expect_identical(m$text, c("Good to know.", "Please check."))

  expect_error(new_messages("oops", "x"))
})

test_that("stop_problem() stops with a classed error and the plain text", {
  expect_error(stop_problem("Please export it again."), class = "roiprot_problem")
  expect_error(stop_problem("Please export it again."), "Please export it again.", fixed = TRUE)
})

test_that("read_safely() returns results, and turns errors into problem messages", {
  ok <- list(value = 1, messages = new_messages())
  expect_identical(read_safely(ok), ok)

  res <- read_safely(stop_problem("This file is too large."))
  expect_identical(res$messages$level, "problem")
  expect_identical(res$messages$text, "This file is too large.")

  res <- read_safely(stop("subscript out of bounds"))
  expect_identical(res$messages$level, "problem")
  expect_match(res$messages$text, "^This file could not be read")
  expect_match(res$messages$text, "subscript out of bounds", fixed = TRUE)
})
