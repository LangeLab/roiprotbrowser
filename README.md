# ROI Protein Browser

ROI Protein Browser is an R Shiny app that shows per-ROI data on a tissue
image. You draw ROIs in QuPath, measure them anywhere you like, then upload
the image, the ROI shapes and a feature table, and color the ROIs by any
feature. It exports publication-quality figures that match the screen, with
no coding and no QuPath installation needed.

**Status: in development.** The app does not do anything useful yet.

## For testers: install and run

The repository is private, so you first need access to it. Ask Bianca to add
you, then accept the invitation in the email from GitHub.

### What you need (once)

- [R](https://cran.r-project.org/) (version 4.6 or newer)
- [RStudio](https://posit.co/download/rstudio-desktop/)
- [GitHub Desktop](https://desktop.github.com/), signed in with your GitHub
  account

### Get the app (once)

1. In GitHub Desktop: **File › Clone repository…**, choose
   `biancarsbio/roiprotbrowser`, pick a folder on your computer and click
   **Clone**.
2. In that folder, double-click `roiprotbrowser.Rproj`. RStudio opens.
3. In the RStudio console, run:

   ```r
   renv::restore()
   ```

   Type `y` when asked. This installs the exact package versions the app was
   built with, into this project only (your other R projects are not
   touched). The first time can take a few minutes.

### Run the app

In RStudio (with `roiprotbrowser.Rproj` open), run:

```r
pkgload::load_all()
run_app()
```

The app opens in your browser or in the RStudio viewer.

### Get the latest version

1. In GitHub Desktop, click **Fetch origin**, then **Pull origin**.
2. In RStudio, run `renv::restore()` again (it only installs what changed),
   then run the app as above.

## For developers

- The app is an R package built with [golem](https://thinkr-open.github.io/golem/).
- Package versions are recorded with [renv](https://rstudio.github.io/renv/)
  in `renv.lock`.
- Tests: `devtools::test()`. Full check: `devtools::check()`.
- Made-up test files are in `tests/testthat/fixtures/` (see the README there).
- Real data never goes into this repository. Keep it in `local-data/`, which
  git ignores.

## License

MIT © Bianca Ribeiro de Souza
