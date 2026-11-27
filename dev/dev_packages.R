# Packages needed to develop and test the app (not to run it).
# This file is never run. It only tells renv to record these packages in
# renv.lock, next to the ones listed in DESCRIPTION.
# The rest of dev/ is skipped by renv (see .renvignore).

library(devtools)   # check(), test(), document()
library(pkgload)    # load_all(), used to run the app from the repo
library(roxygen2)   # documentation
library(rcmdcheck)  # used by devtools::check()
library(testthat)   # tests
library(covr)       # test coverage, by hand (#41)
library(usethis)    # setup helpers
library(httpuv)     # used by dev/run_dev.R
library(jsonlite)   # used by dev/make_fixtures.R
library(png)        # used by dev/make_fixtures.R
