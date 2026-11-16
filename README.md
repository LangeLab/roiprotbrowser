# ROI Protein Browser

<!-- badges: start -->

[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)

<!-- badges: end -->

ROI Protein Browser is an R Shiny app that shows per-ROI data on a tissue
image. You draw ROIs in QuPath, measure them anywhere you like, then upload
the image, the ROI shapes and a feature table, and color the ROIs by any
feature. It exports publication-quality figures that match the screen, with
no coding or instalation needed.

## Install and run

Requires R ≥ 4.5. To clone the repo:

```sh
git clone https://github.com/biancarsbio/roiprotbrowser.git
```

Start R in the `roiprotbrowser` folder, then:

```r
renv::restore()      # once, and again after each git pull
pkgload::load_all()
run_app()
```

The app opens in your browser. The "How to use" tab gives the steps at a
glance, and "Prepare your files" shows how to export the files from QuPath
(and which feature tables work, including a Spectronaut protein report).

## Details

- Built with [golem](https://thinkr-open.github.io/golem/).
- Dependencies recorded with [renv](https://rstudio.github.io/renv/)
  in `renv.lock`.
- Tests: `devtools::test()`. Full check: `devtools::check()`.
- The app tests run the app in a headless browser: Google Chrome (or
  Chromium or Brave), also when Chrome is installed for your user only
  (Windows, in `AppData\Local`), otherwise Microsoft Edge, which every
  Windows computer has. To use another browser, set
  `CHROMOTE_CHROME` to its program file, e.g. in `.Renviron`. Without a
  browser the app tests are skipped, with one reason in the summary.
- Test files in `tests/testthat/fixtures/` (see the README there).

## License

MIT © Bianca Ribeiro de Souza
