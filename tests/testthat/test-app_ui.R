test_that("the top bar links to the lab and to GitHub, each in a new tab", {
  html <- paste(as.character(lab_link()), as.character(github_link()))
  for (href in c("https://langelab.med.ubc.ca/", "https://github.com/LangeLab/roiprotbrowser")) {
    link <- regmatches(html, regexpr(paste0('<a[^>]*href="', href, '"[^>]*>'), html))
    expect_length(link, 1)
    expect_match(link, 'target="_blank"', fixed = TRUE)
    expect_match(link, 'rel="noopener noreferrer"', fixed = TRUE)
  }
  expect_match(html, paste0('aria-label="', text_github_link(), '"'), fixed = TRUE)
  expect_match(html, text_lab_link(), fixed = TRUE)
})

test_that("the top bar links come before the light/dark switch", {
  html <- as.character(app_ui(NULL))
  expect_lt(regexpr("roiprot-github-link", html, fixed = TRUE), regexpr("dark_mode", html, fixed = TRUE))
})
