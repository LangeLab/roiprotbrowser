# Test files (made up)

**Every file in this folder is made up.** None of it comes from real,
unpublished data. The files copy only the *layout* of QuPath exports and the
*situations* found in real data, so the tests can check them.

Real data never goes into this repository. Keep it in `local-data/` (which git
ignores).

The files are made by `dev/make_fixtures.R`. To change them, edit that script
and run `source("dev/make_fixtures.R")` from the package folder.

## The made-up scale

| | Value |
| --- | --- |
| Full-resolution image | 4,000 × 4,000 px |
| Pixel size | 0.225 µm |
| `image.png` | 200 × 200 px, a 20× downscale |

## Files

| File | What it is | What it tests |
| --- | --- | --- |
| `rois.geojson` | QuPath-style GeoJSON: a FeatureCollection of 6 annotations, `roi_1` to `roi_6`. Coordinates are in full-resolution pixels, y counted from the top. The ROI ID is both the annotation name and the class. Each ROI has two QuPath measurements (`Area µm^2`, `Cells inside`). | Reading ROI shapes; finding the ROI ID (name or class); QuPath measurements as features; the `µ` character. |
| | `roi_3` has a hole. | ROIs with holes are drawn correctly. |
| | `roi_4` has decimal coordinates. | Coordinates are not always whole numbers. |
| | `roi_6` has no row in `features.csv`. | Reporting ROIs with no table row. |
| `features.csv` | Feature table: ROIs as rows, a `ROI` column plus features `Gls`, `Gls.1`, `Vim`, `Actb` (numbers) and `Grade` (a category). | Reading the table; number vs category columns. |
| | Some cells are empty or `NA`. | Missing values. |
| | `Gls` and `Gls.1`. | The "features may share a name" note. |
| | `roi_7` has no shape in `rois.geojson`. | Reporting table rows with no ROI. |
| `image.png` | 200 × 200 px picture: dark background with a colored shape where each ROI is (`roi_3` with its hole). | Reading the image; ROIs line up with the image after scaling (a misaligned overlay is easy to see). |
| `project.qpproj` | QuPath 0.7.0-style project file with one image: 4,000 × 4,000 px, 0.225 µm per pixel, made-up folder paths. | Reading full-resolution size and pixel size; downscale factor = 4000 ÷ 200 = 20; folder paths are ignored. |
