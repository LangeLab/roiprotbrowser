# ROI Protein Browser

<!-- badges: start -->

[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![Test coverage: 95% on Nov 27, 2026](https://img.shields.io/badge/coverage-95%25%20on%20Nov%2027%2C%202026-brightgreen.svg)](https://github.com/biancarsbio/roiprotbrowser/issues/41)

<!-- badges: end -->

ROI Protein Browser is an R Shiny app that shows per-ROI data on a tissue
image. You draw ROIs in QuPath, measure them anywhere you like, then upload
the image, the ROI shapes and the feature data (or one SpatialData `.zarr`
folder, zipped, with all three), and color the ROIs by any feature. It exports publication-quality figures that match the screen, with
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
(and which feature data works, including Spectronaut protein, peptide and
precursor reports), and what a SpatialData file needs.

## If you want to test with the demo data

The demo data (the test data set of the paper) is on Zenodo: [Zenodo DOI].
Download it (unzip it if it is a zip) and then, in the app:

- **To start from scratch:** upload the image, the ROI file, the QuPath
  project file and one of the two feature data files (the Spectronaut report
  or the log2 normalized CSV).
- **To continue saved work:** open `roiprot-work-example.zip` in
  "Continue saved work". It puts back a figure that has already been
  customized (feature, colors, labels, legend titles, export settings).

The `README.txt` with the data says what is real and what is made up.

## Run the app with a "Try it with demo data" button

Point the app to a folder with demo data:

```r
run_app(demo_data = "path/to/demo_data")
```

"Home" then has a "Try it with demo data" button (and the sidebar a link)
that loads the demo files in one click, with nothing to download or
upload. The folder needs a `demo.txt` that names its files, one per line:

```
image: demo_image_downsample4.png
rois: demo_rois.geojson
project: project.qpproj
table: demo_spectronaut_protein_report.tsv
metadata: demo_feature_metadata.csv
saved: roiprot-work-example.zip
note: The image and ROIs are real; the protein values are made up.
```

`metadata` (the feature metadata), `saved` (saved work with everything,
for a "See a finished figure" link) and `note` (shown under the button and
next to the figure) are optional.
The app checks the folder when it starts, and never changes or deletes
its files. See `?run_app`.

## Details

- Built with [golem](https://thinkr-open.github.io/golem/).
- Dependencies recorded with [renv](https://rstudio.github.io/renv/)
  in `renv.lock`, from CRAN, and Rarr from Bioconductor (for SpatialData);
  `renv::restore()` installs both.
- SpatialData test files are made with Python's spatialdata
  (`dev/make_spatialdata_fixture.py`); the app itself needs no Python.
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
