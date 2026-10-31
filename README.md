# ROI Protein Browser

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

ROI Protein Browser is an R Shiny app that shows per-ROI data on a tissue
image. You draw ROIs in QuPath, measure them anywhere you like, then upload
the image, the ROI shapes and a feature table, and color the ROIs by any
feature. It exports publication-quality figures that match the screen, with
no coding needed.

## Install and run

Requires R ≥ 4.6. To clone the repo:

```sh
git clone https://github.com/biancarsbio/roiprotbrowser.git
```

Start R in the `roiprotbrowser` folder, then:

```r
renv::restore()      # once, and again after each git pull
pkgload::load_all()
run_app()
```

## Details

- Built with [golem](https://thinkr-open.github.io/golem/).
- Dependencies recorded with [renv](https://rstudio.github.io/renv/)
  in `renv.lock`.
- Tests: `devtools::test()`. Full check: `devtools::check()`.
- Test files in `tests/testthat/fixtures/` (see the README there).

## License

MIT © Bianca Ribeiro de Souza
