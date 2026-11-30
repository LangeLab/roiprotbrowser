test_that("the shipped fonts are in the package, with their license", {
  for (name in shipped_fonts()) {
    for (face in c("Regular", "Bold", "Italic")) {
      expect_true(file.exists(system.file("fonts", paste0(name, "-", face, ".ttf"), package = "roiprotbrowser")))
    }
  }
  license <- readLines(system.file("fonts", "LICENSE", package = "roiprotbrowser"))
  expect_true(any(grepl("SIL Open Font License", license)))
})

test_that("the shipped fonts are registered when the package loads", {
  registered <- systemfonts::registry_fonts()
  expect_true(all(names(shipped_fonts()) %in% registered$family))
  match <- systemfonts::match_fonts("Liberation Serif", weight = "bold")
  expect_match(basename(match$path), "LiberationSerif-Bold.ttf")
  # italic, for a legend title in italics
  match <- systemfonts::match_fonts("Liberation Sans", italic = TRUE)
  expect_match(basename(match$path), "LiberationSans-Italic.ttf")
})

test_that("the browser gets the shipped font files, and only those", {
  dep <- font_dependency()
  expect_identical(normalizePath(dep$src$file), normalizePath(system.file("fonts", package = "roiprotbrowser")))
  css <- readLines(file.path(dep$src$file, dep$stylesheet))
  files <- paste0(rep(c("LiberationSans", "LiberationSerif"), each = 3), "-", c("Regular", "Bold", "Italic"), ".ttf")
  for (file in files) {
    expect_true(any(grepl(file, css, fixed = TRUE)))
    expect_true(file.exists(file.path(dep$src$file, file)))
  }
  expect_true(any(grepl("font-style: italic", css, fixed = TRUE)))

  d <- fixture_dataset()
  s <- settings_for("Vim")
  widget <- screen_figure(d, s, figure_image(d, s), url = "IMAGE")
  names <- vapply(htmltools::findDependencies(widget), function(x) x$name, "")
  expect_true("roiprotbrowser-fonts" %in% names)
  expect_false(any(grepl("^liberation", names)))
  expect_match(widget$x$html, "font-family='Liberation Sans'", fixed = TRUE)
})
