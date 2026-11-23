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
| `image.png`, `image.jpg`, `image.tif` | 200 × 200 px, a 20× downscale |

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
| `project.qpproj` | QuPath 0.7.0-style project file with one image: 4,000 × 4,000 px, 0.225 µm per pixel, made-up folder paths. | Reading full-resolution size and pixel size; downsample factor = 4000 ÷ 200 = 20; folder paths are ignored. |
| `image.jpg` | The same picture as JPEG (quality 90). Pixels differ a little, because JPEG is lossy. | Reading JPEG; the JPEG note. |
| `image.tif` | The same picture as TIFF (LZW, lossless). Pixels are the same as in `image.png`. | Reading TIFF; TIFF and PNG give the same pixels. |
| `rois_extra.geojson` | QuPath-style GeoJSON with the cases `rois.geojson` does not have. | |
| | `roi_8` is one ROI in two parts (a MultiPolygon); the second part has a hole. It has only the `Area µm^2` measurement. | ROIs with several parts; a measurement missing for some ROIs. |
| | A polygon annotation with no name and no class (like a tissue outline). | Annotations without an ID are kept. |
| | `line_1` (a line) and `point_1` (a point, ID in the class). | Lines and points are not drawn; they are listed separately. |
| | A detection (class `cell`), not an annotation. | Detections are skipped. |
| `features_semicolon.csv` | The same table as `features.csv`, with `;` between cells and decimal commas (`12,5`), as Excel saves it in many European languages. | Semicolon tables; decimal commas. |
| `features.tsv` | The same table as `features.csv`, with tabs between cells. | Tab-separated tables. |
| `features_same_names.csv` | Two columns named exactly `Gls`, and one column with no name. | Exactly repeated names are told apart; unnamed columns get a name. |
| `spectronaut_report.tsv` | Spectronaut protein report in the default layout: 5 proteins as rows (`PG.ProteinGroups`, `PG.Genes`, `PG.ProteinDescriptions`, `PG.ProteinNames`), then 7 `[n] <run name>.d.PG.Quantity` columns. Tabs, Windows line endings (kept by `.gitattributes`). | Finding the format; turning it around; sample names. |
| | The samples contain `roi_1` to `roi_5`; `roi_6` has none; `roi_10` matches no ROI (it is not `roi_1`); `roi_2_roi_3` has two ROI names. | The ROI name as a whole piece of the sample's name. |
| | Two proteins share the gene `Gls`; `P00003` has no gene; `Vim;Vim2` has two; `Actb` has a 0; some values are `NaN`. | Feature names; log2 (0 has none); missing values. |
| `spectronaut_precursor_report.tsv` | Spectronaut report at precursor level, in the long layout: one row per precursor and run, the run in `R.FileName` (no `[n]`, no `.d`), the protein's columns, `PG.Quantity` (repeated on each of its precursors' rows), `PEP.StrippedSequence`, `EG.ModifiedSequence`, `EG.TotalQuantity (Settings)` and `FG.Charge`, as the lab exports it. 5 runs, `roi_1` to `roi_5`. Tabs, Windows line endings (kept by `.gitattributes`). | Finding the long layout; two quantities (proteins and precursors); turning each around. |
| | Gls (`P00001`) has `LMEGEESR` twice at charge 2, once with an oxidized M; Gls (`P00002`) shares the gene; Vim has `LLEGEESR` at charges 2 and 3; Actb's precursor is `NaN` in `roi_3` and has no row in `roi_4`. | Precursor names (gene, sequence, charge; the modified sequence when shared); missing values, as `NaN` or as no row. |
| `feature_metadata.csv` | Feature metadata table (#21): results of a made-up analysis, one row per protein of the two Spectronaut reports: `Protein group`, `Gene`, `log2 fold change`, `p-value` (numbers) and `Pathway` (text). | Reading a metadata table; number and text columns; finding its ID column. |
| | Two rows share the gene `Gls`, so `Protein group` matches more rows than `Gene`; `Vim` is the first gene of `Vim;Vim2`; `P00003` has no row; `P99999` matches no protein; Actb's fold change and the last pathway are missing. | Matching by protein group or gene; a precursor gets its protein group's row; rows and features left unmatched. |
| `project_two_images.qpproj` | Project file with two images: the first as in `project.qpproj`, the second 3,000 × 2,000 px with no pixel size (QuPath writes `1 px`). | Several images; a missing pixel size. |
| `spatialdata.zarr.zip` | SpatialData `.zarr` folder, zipped, as the app takes it (#20), zarr format 3. The three SpatialData files are made by `dev/make_spatialdata_fixture.py` (Python's spatialdata 0.9.0; no R package writes SpatialData), from `image.png`, `rois.geojson` and `features.csv`. Image `image`: 3 levels (800, 400 and 200 px), Scale(5) to the coordinate system `global` (full-resolution pixels). Shapes `rois`: the 6 polygons, the ROI ID as the index (`roi_id`). Table `table`: the 4 number columns as the matrix, `Grade` in obs; it annotates `rois`, matched by `roi_id`. | Reading SpatialData: picking an image level; the transform; shapes with holes; the table matched to the ROIs by their ID. |
| | As in the CSV and GeoJSON: `roi_6` has no table row, `roi_7` has no shape, some values are missing. The unit of `global` is `unit`, so the pixel size is not known. | Unmatched ROIs and rows; a missing pixel size. |
| `spatialdata_v2.zarr.zip` | The same data in zarr format 2, as older spatialdata wrote it. Image: 1 channel (grey), 1 level, 200 px, Scale(20). Shapes: no ROI ID column, only Python's row numbers 0 to 5. Table: a sparse matrix; obs `roi_id` holds the whole numbers 0 to 4 (`roi_1` to `roi_5`) and 99 (`roi_7`, no shape). | Zarr format 2; a grey image; one level; ROIs matched by row numbers counted from 0; a sparse table. |
| `spatialdata_variants.zarr.zip` | Zarr format 3, `global` in micrometers (the axes' unit is `micrometer`). Image `fluo`: 4 channels of 16-bit values (`DAPI`, `CD3`, `PHOX2B`, `GD2`), the right half only (100 × 200 px), Scale(4.5 µm) then Translation (450 µm in x), so it starts at x = 2,000 full-resolution px. Image `overview`: RGB, 100 × 100 px, Scale(9 µm). Shapes `spots`: circles at `roi_1` to `roi_5`'s centers, radius 150 px, Scale(0.225) to `global`. Table: as in `spatialdata.zarr.zip`, plus a whole-number obs column `Cells`. | The pixel size from the unit (0.225 µm); a transform with a shift; two images to choose from; more than 3 channels (the first shown in grey); 16-bit values; circles; a number column in obs. |
