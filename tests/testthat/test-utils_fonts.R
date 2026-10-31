test_that("the shipped fonts are in the package, with their license", {
  for (name in shipped_fonts()) {
    for (face in c("Regular", "Bold")) {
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
})
