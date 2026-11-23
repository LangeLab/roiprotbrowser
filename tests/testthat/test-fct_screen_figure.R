test_that("the stand-in is one opaque black pixel, kept as one pixel", {
  image <- figure_image(fixture_dataset(), figure_settings())
  s <- stand_in_image(image)
  expect_identical(dim(s$image), c(1L, 1L))
  expect_identical(as.integer(s$image), pixel(0, 0, 0))
  expect_true(s$interpolate)
  expect_identical(s[c("area", "invert", "grayscale")], image[c("area", "invert", "grayscale")])
  expect_match(stand_in_href(), "^data:image/png;base64,[A-Za-z0-9+/=]+$")
})

test_that("the link replaces the stand-in, with either quote style", {
  href <- stand_in_href()
  for (q in c("'", "\"")) {
    html <- paste0("<image x=", q, "1", q, " xlink:href=", q, href, q, "/>")
    out <- insert_image_link(html, "session/abc/dataobj/img?w=&nonce=1")
    expect_identical(out, paste0(
      "<image x=", q, "1", q, " image-rendering=", q, "pixelated", q,
      " xlink:href=", q, "session/abc/dataobj/img?w=&amp;nonce=1", q, "/>"
    ))
  }
})

test_that("the swap can apply the image opacity in the browser", {
  html <- paste0("<image xlink:href='", stand_in_href(), "'/>")
  expect_match(insert_image_link(html, "IMAGE", opacity = 0.4), "<image opacity='0.4' image-rendering='pixelated'", fixed = TRUE)
  expect_no_match(insert_image_link(html, "IMAGE", opacity = 1), "opacity=")
})

test_that("without a stand-in in the drawing, the swap gives NULL", {
  expect_null(insert_image_link("<image xlink:href='data:image/png;base64,AAAA'/>", "IMAGE"))
})

test_that("the screen figure has the image by link, or inside when there is no link", {
  d <- fixture_dataset()
  s <- settings_for("Vim")
  image <- figure_image(d, s)
  linked <- screen_figure(d, s, image, url = "session/x/dataobj/screen_image?w=&nonce=2")
  inside <- screen_figure(d, s, image)
  expect_s3_class(linked, "girafe")
  expect_true(attr(linked, "image_by_link"))
  expect_false(attr(inside, "image_by_link"))
  first_image <- function(html) regmatches(html, regexpr("<image[^>]*>", html))
  expect_match(first_image(linked$x$html), "xlink:href='session/x/dataobj/screen_image?w=&amp;nonce=2'", fixed = TRUE)
  expect_match(first_image(inside$x$html), "xlink:href='data:image/png;base64,", fixed = TRUE)
  # the link drawing is far smaller: it has no image inside
  expect_lt(nchar(linked$x$html), nchar(inside$x$html))
})

test_that("on screen the browser applies the image opacity, not the stand-in's pixel", {
  d <- fixture_dataset()
  s <- settings_for("Vim", style = list(image_opacity = 0.5))
  image <- figure_image(d, s)
  linked <- screen_figure(d, s, image, url = "IMAGE")
  expect_true(attr(linked, "image_by_link"))
  expect_match(linked$x$html, "<image [^>]*opacity='0.5' image-rendering='pixelated' xlink:href='IMAGE'")
  # inside the figure, ggplot applies it to the pixels instead
  inside <- screen_figure(d, s, image)
  expect_no_match(inside$x$html, "opacity='0.5' image-rendering")
})

test_that("the startup check passes with the installed ggiraph", {
  expect_true(check_image_link())
})

test_that("the startup check notices a drawing that differs apart from the image", {
  local_mocked_bindings(insert_image_link = function(html, url, opacity = 1) {
    sub("xlink:href='data:image/png;base64,[A-Za-z0-9+/=]+'", "x='1' xlink:href='IMAGE'", html)
  })
  expect_false(check_image_link())
  local_mocked_bindings(insert_image_link = function(html, url, opacity = 1) NULL)
  expect_false(check_image_link())
})

test_that("the zoom check finds the image's group with the installed ggiraph (#37)", {
  expect_true(check_zoom_image())
  # also in a figure of the made-up files, with the image by link
  d <- fixture_dataset()
  s <- settings_for("Vim", labels = list(show = "id and value"))
  html <- screen_figure(d, s, figure_image(d, s), url = "IMAGE")$x$html
  expect_true(check_zoom_image(html))
})

test_that("the zoom check notices a drawing without the image's group as expected (#37)", {
  html <- check_drawing()
  # the image's group without its clip
  expect_false(check_zoom_image(sub("<g clip-path='url\\(#check_c3\\)'>", "<g>", html)))
  # the legend's color bar (the second picture) moved into the image's
  # group, just before the legend's group starts
  bar <- regmatches(html, gregexpr("<image [^>]*/>", html))[[1]][2]
  legend_start <- "(</g>\\s*<g clip-path='url\\(#check_c1\\)'>)"
  expect_match(html, legend_start)
  moved <- sub(legend_start, paste0(bar, "\\1"), sub(bar, "", html, fixed = TRUE))
  expect_false(check_zoom_image(moved))
  # no image at all
  expect_false(check_zoom_image(gsub("<image [^>]*/>", "", html)))
  expect_false(check_zoom_image(""))
})

test_that("the app runs the zoom check once, logs it, and falls back to zooming the whole figure (#37)", {
  local_screen_cache()
  expect_message(expect_true(zoom_image_only()), "only the image")
  expect_silent(expect_true(zoom_image_only())) # cached, not checked again

  local_screen_cache()
  local_mocked_bindings(check_zoom_image = function(html) stop("ggiraph changed"))
  expect_message(expect_false(zoom_image_only()), "whole figure zooms")
})

test_that("the app runs the check once, logs it, and falls back to the image inside", {
  local_screen_cache()
  expect_message(expect_true(image_by_link()), "by link")
  expect_silent(expect_true(image_by_link())) # cached, not checked again

  local_screen_cache()
  local_mocked_bindings(check_image_link = function() stop("ggiraph changed"))
  expect_message(expect_false(image_by_link()), "inside the figure")
})
