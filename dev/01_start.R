# Start script: a record of how this package was set up (Oct 31, 2026).
#
# Everything below has ALREADY been run. The calls are commented out so that
# running this file again cannot undo anything (e.g. fill_desc() and
# use_mit_license() would rewrite DESCRIPTION and LICENSE).
# 02_dev.R: for day-to-day development. 03_deploy.R: for deployment later.
#
########################################
#### CURRENT FILE: ON START SCRIPT #####
########################################

## Created with golem 1.0.1 ----
# golem::create_golem("roiprotbrowser", open = FALSE)
# (made in a temporary folder and copied here; create_golem(overwrite = TRUE)
# would have deleted this folder)

## Fill the DESCRIPTION ----
## /!\ To rename the app later, re-run this, or call golem::set_golem_name() /!\
# golem::fill_desc(
# 	pkg_name = "roiprotbrowser",
# 	pkg_title = "ROI Protein Browser",
# 	pkg_description = "A Shiny app that shows per-ROI data on a tissue image and exports publication-quality figures. ROIs are drawn in QuPath, measured elsewhere, and colored by any feature in the app, without coding.",
# 	authors = person(
# 		given = "Bianca",
# 		family = "Ribeiro de Souza",
# 		email = "bianca.ribeiro@ubc.ca",
# 		role = c("aut", "cre")
# 	),
# 	repo_url = "https://github.com/biancarsbio/roiprotbrowser",
# 	pkg_version = "0.0.0.9000",
# 	set_options = TRUE
# )

## Common files ----
# usethis::use_mit_license("Bianca Ribeiro de Souza")
# usethis::use_lifecycle_badge("experimental") # badge pasted into README.md by hand
# README.md is plain Markdown, written by hand (no README.Rmd).

## Testing ----
# usethis::use_testthat(3)
# One test written by hand: tests/testthat/test-run_app.R
# Made-up test files: source("dev/make_fixtures.R")

## Package versions ----
# renv::init(settings = list(snapshot.type = "implicit"))
# renv::settings$ignored.packages("roiprotbrowser")
# renv records DESCRIPTION + dev/dev_packages.R; the rest of dev/ is skipped
# (see .renvignore).

## Editor ----
# usethis::use_rstudio() # roiprotbrowser.Rproj, for testers who use RStudio

## Git and GitHub ----
# git init -b main; author set for this repo only (git config --local)
# gh repo create biancarsbio/roiprotbrowser --private --source . --remote origin --push

## Skipped on purpose (golem's template suggests these) ----
# golem::install_dev_deps()       # installs optional tools we do not use
# golem::use_readme_rmd()         # plain README.md is enough
# usethis::use_code_of_conduct()  # not needed for a private repo
# usethis::use_news_md()          # add when there are releases
# golem::use_recommended_tests()  # own test instead (see above)
# golem::use_utils_ui() / golem::use_utils_server()  # add if needed
# golem::use_favicon()            # done by hand: the hex logo, inst/app/www/favicon.ico (Nov 11, 2026)

# Next: dev/02_dev.R
