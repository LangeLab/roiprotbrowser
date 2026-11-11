# ROI Protein Browser <img src="man/figures/logo.png" align="right" height="139" alt="ROI Protein Browser hex logo" />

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

The app opens in your browser. The "How to use" tab gives the steps at a
glance, and "Prepare your files" shows how to export the files from QuPath
(and which feature tables work, including a Spectronaut protein report).

## Share the app on the lab network

Lab members on the same network can use the app running on your computer,
in their own browser, without installing anything.

1. **Set a user name and password** (recommended). Create a file called
   `.Renviron` in the `roiprotbrowser` folder with two lines:

   ```
   APP_USER=choose-a-user-name
   APP_PASSWORD=choose-a-password
   ```

   The `.Renviron` file is never sent to GitHub (git ignores it). Restart R
   after creating or changing it. Without both `APP_USER` and `APP_PASSWORD`
   (one missing or empty), the app opens without a login, as on your own
   computer.

2. **Start the app for the network:**

   ```r
   pkgload::load_all()
   run_app(options = list(host = "0.0.0.0", port = 3838, launch.browser = FALSE))
   ```

3. **Find your computer's address.** On Windows: run `ipconfig` and look for
   "IPv4 Address", e.g. `10.0.0.12`. On macOS: System Settings › Wi-Fi (or
   Network) › Details, "IP address". On Linux: run `hostname -I`.

4. **Send lab members the link** `http://10.0.0.12:3838` (with your address),
   the user name and the password. You can open it yourself the same
   way, or at `http://localhost:3838`.

Good to know:

- **The password is a lock against casual visitors, not strong security.**
  Over plain `http` on the network it is sent unencrypted. Do not reuse a
  password from another account.
- **The app works only while your computer is on**, awake and running R.
  Each person's uploads stay in their own session and are deleted when they
  close the tab; the browser warns before a tab with unsaved work is closed.
- **UBC's network may block it**, e.g. between Wi-Fi and wired computers, or
  your computer's firewall may ask whether R may accept connections (allow
  it). If others cannot open the link, testers can run their own copy
  instead (see Install and run).
- To stop the app, press Esc (or Ctrl+C) in R.

## Details

- **PDFs made on Windows** use Arial and Times New Roman instead of the
  app's fonts (Liberation Sans and Liberation Serif): R for Windows cannot
  give its PDF tool other font files. They have the same letter widths, so
  the layout is the same; the app says so when it exports a PDF. PNG, TIFF
  and SVG files use the app's fonts everywhere.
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
