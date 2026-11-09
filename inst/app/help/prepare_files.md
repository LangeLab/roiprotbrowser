<!--
  The "Prepare your files" page of the ROI Protein Browser.

  This is plain Markdown: edit the text freely. The app shows it on the
  "Prepare your files" tab (help_page() in R/fct_help_page.R).

  Words in double curly brackets, e.g. {{image_mb}}, are filled in by the
  app from its upload limits (upload_limits() in R/utils_limits.R), so the
  page always gives the limits the app checks. Keep them as they are.

  SCREENSHOTS: each box marked "Screenshot to add" is a placeholder. To add
  a screenshot:
    1. Save the picture as a PNG in the folder inst/app/www/help/, under
       the file name given in the box (e.g. qupath-export-image.png).
    2. Replace the whole <div class="roiprot-screenshot-placeholder"> ... </div>
       block with one line like this:
       ![QuPath's "Export image" dialog](www/help/qupath-export-image.png)
  The screenshots must show NO unpublished data: no real image, and no
  real slide, file, project, ROI or protein names. Use a made-up or a
  published image.
-->


# Prepare your files

You need three or four files. Export them once per image, and you're set.

| File | What it is | Needed? |
| --- | --- | --- |
| Image | A smaller copy of the whole image, from QuPath (PNG is best) | Yes |
| ROI file | The ROI shapes, as GeoJSON, from QuPath | Yes |
| QuPath project file | `project.qpproj`, from your QuPath project folder | Recommended: it gives the app the image scale. Without it, you type the downscale factor yourself |
| Feature table | Your own table, or a Spectronaut protein report | Yes, unless the ROI file has QuPath measurements |

## 1. The image

In QuPath, open the image, then:

1. **Hide all annotations and detections.** The app draws the ROIs itself.
2. **Click on an empty part of the image**, so nothing is selected. Otherwise QuPath exports only the selection, and the ROIs won't line up.
3. **Set the channel colors and brightness** the way you want them in your figure.
4. **File › Export images… › Rendered RGB (with overlays)**, as **PNG** (TIFF works too; JPEG also works, but can look blurry).
5. **Downscale factor:** see below.

<div class="roiprot-screenshot-placeholder">
<strong>Screenshot to add:</strong> QuPath's toolbar with annotations and detections hidden.
<br>File: <code>qupath-hide-objects.png</code>
</div>

<div class="roiprot-screenshot-placeholder">
<strong>Screenshot to add:</strong> QuPath's "Export image" dialog with Rendered RGB (with overlays), PNG and the downscale factor.
<br>File: <code>qupath-export-image.png</code>
</div>

### Which downscale factor?

Take the longer side of the full-size image in pixels (QuPath's Image tab shows it), divide it by 10,000 and round up. For example, 38,700 px gives 4, and 9,000 px gives 1 (no downscale).

The app takes images of up to {{image_pixels_million}} million pixels (e.g. 10,000 × 10,000). If yours is too big, the app tells you which factor to use. Not uploading the project file? Write the factor down, the app will ask for it.

## 2. The ROI file (GeoJSON)

1. **File › Object data… › Export as GeoJSON.**
2. Export **annotations only** (no detections or cells), as a **FeatureCollection**.
3. **Measurements:** keep them if you'd like to color the ROIs by them (e.g. area or cell counts). In the app, their names end in "(QuPath)".

**The ROI ID:** each ROI's **name** or **class** in QuPath must match the IDs in your table. The app works out which one it is, and you can change it. Annotations without an ID (e.g. a tissue outline) can be hidden.

<div class="roiprot-screenshot-placeholder">
<strong>Screenshot to add:</strong> QuPath's GeoJSON export dialog with annotations only and FeatureCollection.
<br>File: <code>qupath-export-geojson.png</code>
</div>

## 3. The QuPath project file

Upload `project.qpproj` from your QuPath project folder, as it is. The app only reads the image sizes, the pixel size and the image names, to line up the ROIs and draw the scale bar. If the project has several images, pick yours from the list.

**No project file?** The GeoJSON has no image scale, so click **Type the downscale factor and pixel size**, under "QuPath project file", and type the factor you used. You can also type the pixel size of the full-size image (µm, from QuPath's Image tab) to get a scale bar.

<div class="roiprot-screenshot-placeholder">
<strong>Screenshot to add:</strong> a QuPath project folder with the file project.qpproj.
<br>File: <code>qupath-project-folder.png</code>
</div>

## 4. The feature table

Two options: your own table, or a Spectronaut report straight out of Spectronaut.

### Option A: your own table

- **CSV or TSV** (commas, semicolons or tabs all work).
- **One row per ROI, one column per feature**, plus **one column with the ROI ID** (the same IDs as in QuPath).
- Numbers or categories (e.g. a grade). Empty cells are missing values.

| ROI | Protein A | Protein B | Grade |
| --- | --- | --- | --- |
| roi_1 | 12.5 | 0.8 | high |
| roi_2 | 9.1 | | low |

### Option B: a Spectronaut protein report

Upload it as it is, no need to change anything. The app recognizes it and flips it around, so each sample becomes a row.

**The format:** Spectronaut's protein report, as a tab-separated text file (`.tsv` or `.txt`), with **one row per protein** and these columns:

- `PG.ProteinGroups` (needed);
- **one `PG.Quantity` column per sample** (needed), named like `[1] run_tumor_1.d.PG.Quantity`;
- `PG.Genes` and `PG.ProteinNames` (optional, for nicer feature names). Other columns are ignored.

| PG.ProteinGroups | PG.Genes | [1] run_tumor_1.d.PG.Quantity | [2] run_tumor_2.d.PG.Quantity |
| --- | --- | --- | --- |
| P20152 | Vim | 1520.3 | 980.1 |
| Q9Z0X1 | Aifm1 | NaN | 210.7 |

**Name your samples after your ROIs.** Each sample's name must contain its QuPath ROI name, as a whole piece: `tumor_1` is found in `run_tumor_1_slot3`, but not in `run_tumor_10_slot3`. Samples that match no ROI (or two) are listed, so you can check them.

**Good to know:** gene names are used as feature names at first. You can switch to protein groups or protein names with **Feature names from**, below your files. Values are PG.Quantity as in the report; tick **Show log2 values** to see them as log2. `NaN` and `Filtered` are missing values.

## What the app checks

After you upload, **What the app found** (under the figure) tells you what it noticed, and what to do about it. For example:

- **The image does not have the same shape as in the QuPath project:** it was probably cropped, or only a selected region was exported. The ROIs are then not drawn, so they're never shown in the wrong place.
- **ROIs reach past the edge of the image:** the downscale factor may be wrong.
- **ROIs without a table row, rows without an ROI, or IDs used twice.**
- **Files that are too large** are stopped before they're sent.

## Size limits

| File | Limit |
| --- | --- |
| Image | {{image_pixels_million}} million pixels and {{image_mb}} MB |
| ROI file (GeoJSON) | {{geojson_mb}} MB |
| QuPath project file | {{qpproj_mb}} MB |
| Feature table | {{table_mb}} MB |
| Saved work with your files (zip) | {{saved_mb}} MB |
| Saved settings or style | {{settings_mb}} MB |
