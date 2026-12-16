# ROI Protein Browser

<!-- badges: start -->

[![Lifecycle: stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![Test coverage: 95%](https://img.shields.io/badge/coverage-95%25-brightgreen.svg)](https://github.com/LangeLab/roiprotbrowser/issues/41)
[![bioRxiv preprint](https://img.shields.io/badge/bioRxiv-preprint-b31b1b.svg)](https://doi.org/10.64898/2026.12.12.773555)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25264607.svg)](https://doi.org/10.5281/zenodo.25264607)

<!-- badges: end -->

ROI Protein Browser is an R Shiny app that shows your per-ROI data back on the
tissue image and makes publication-ready figures, with no coding or
installation. It works with any ROI-level data: proteomics,
phosphoproteomics, transcriptomics, image analysis measurements or
pathology scores.

**Use it online, for free:** https://proteinbrowser.langelab.org

You can also run your own copy (see "Install and run" below).

In ROI Protein Browser you can:

- Color ROIs by any feature, number or category.
- Browse thousands of features, and filter them with a feature
  metadata table (e.g., p-values, log2FC).
- Click an ROI to see its top features.
- Show a second feature as a marker inside each ROI (e.g., a protein
  and its phosphosite).
- Style everything: colors, opacity, grayscale, background, outlines
  and labels.
- Export PNG or TIFF (50 to 2,400 dpi), or PDF or SVG that stay
  editable in Illustrator, Affinity Designer or Inkscape.
- Batch export: one figure per feature, all in the same style, in one ZIP.
- Save your work three ways: settings only, everything (to share with
  others), or style only (to use on other images).

## Inputs

Either the files from QuPath:

- the image (PNG, JPEG or TIFF, up to 100 million pixels)
- the ROI outlines (GeoJSON)
- the project file (recommended, for the pixel size and scale bar)
- a feature data table, one row per ROI. Spectronaut reports (protein,
  peptide, precursor or PTM level) work as they are.

Or one SpatialData `.zarr` folder, zipped, with the image, outlines, data
and scale.

A feature metadata table is optional, for filtering features.

Uploaded files are not stored. They are deleted when the session closes.

## Install and run

Requires R ≥ 4.5. To clone the repo:

```sh
git clone https://github.com/LangeLab/roiprotbrowser.git
```

Start R in the `roiprotbrowser` folder, then:

```r
renv::restore()      # once, and again after each git pull
pkgload::load_all()
run_app()
```

The app opens in your browser. The "How to use" tab gives the steps at a
glance, and "Prepare your files" shows how to export the files from QuPath
(and which feature data works, including Spectronaut protein, peptide,
precursor or PTM reports), and what a SpatialData file needs.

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

## Citation

If you use ROI Protein Browser in your work, please cite:

Ribeiro de Souza B, Gomez-Cardona E, Nazri J, Aletaha M, Ghaffari-Nazari H,
Ghavami M, Lim CJ, Reid GSD, Lange PF. ROI Protein Browser: from tissue
regions of interest to publication-ready spatial omics figures. bioRxiv
(2026). https://doi.org/10.64898/2026.12.12.773555

```bibtex
@article{ribeirodesouza2026roi,
  title   = {{ROI Protein Browser}: from tissue regions of interest to publication-ready spatial omics figures},
  author  = {Ribeiro de Souza, B. and Gomez-Cardona, E. and Nazri, J. and Aletaha, M. and Ghaffari-Nazari, H. and Ghavami, M. and Lim, C. J. and Reid, G. S. D. and Lange, P. F.},
  journal = {bioRxiv},
  year    = {2026},
  doi     = {10.64898/2026.12.12.773555},
  url     = {https://doi.org/10.64898/2026.12.12.773555}
}
```

In R, `citation("roiprotbrowser")` gives the same.

## Contributing

If you find any issues or would like to contribute, please report them in the [ROI Protein Browser issues](https://github.com/LangeLab/roiprotbrowser/issues). We appreciate it, thank you very much!

## License

MIT © Bianca Ribeiro de Souza
