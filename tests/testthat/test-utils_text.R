test_that("format_count() and format_examples() make short readable text", {
  expect_identical(format_count(100e6), "100,000,000")
  expect_identical(format_count(4000), "4,000")
  expect_identical(format_examples(c("a", "b", "c", "d")), "a, b, c and 1 more")
  expect_identical(format_examples(c("a", "b", "c")), "a, b, c")
  expect_identical(format_examples(c("a", "b", "c", "d"), more = FALSE), "a, b, c")
  expect_identical(format_examples("a"), "a")
})

test_that("count_text() uses the plural from 2 on", {
  expect_identical(count_text(1, "detection"), "1 detection")
  expect_identical(count_text(2, "detection"), "2 detections")
  expect_identical(count_text(1200, "ROI"), "1,200 ROIs")
})

test_that("as_text() gives one text value or NA", {
  expect_identical(as_text("roi_1"), "roi_1")
  expect_identical(as_text(3L), "3")
  expect_identical(as_text(NULL), NA_character_)
  expect_identical(as_text(""), NA_character_)
  expect_identical(as_text(list("a")), NA_character_)
  expect_identical(as_text(c("a", "b")), NA_character_)
})

test_that("%|NA|% and first_present() fill in missing values", {
  expect_identical(c("a", NA) %|NA|% "b", c("a", "b"))
  expect_identical(first_present(c("a", NA, NA), c("x", "y", NA), "none"), c("a", "y", "none"))
})

test_that("escape_html() makes text safe for a tooltip", {
  expect_identical(escape_html("a<b & \"c\">"), "a&lt;b &amp; &quot;c&quot;&gt;")
  expect_identical(escape_html(c("plain", NA)), c("plain", NA))
})

test_that("sort_text() sorts text in the computer's own encoding", {
  # as on Windows computers where R does not run in UTF-8: the first text
  # has a "µ" that is not marked as UTF-8 (radix sorting alone stops here)
  x <- enc2native(c("µm (QuPath)", "Vim", "Area"))
  Encoding(x) <- "unknown"
  expect_error(order(x, method = "radix"), "encoding")
  expect_identical(enc2utf8(sort_text(x)), c("Area", "Vim", "µm (QuPath)"))
  expect_identical(sort_text(c("b", "a", NA)), c("a", "b", NA))
  expect_identical(sort_text(character()), character())
})
