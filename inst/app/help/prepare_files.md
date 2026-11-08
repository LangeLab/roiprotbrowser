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

The app needs three or four files: an image, the ROI shapes and the QuPath project file, all exported from QuPath, and a feature table from your own analysis. This page shows how to export them so the ROIs line up with the image. You do this once per image.

| File | What it is | Needed? |
| --- | --- | --- |
| Image | A smaller copy of the whole image, as PNG (recommended) or TIFF | Yes |
| ROI file | The ROI shapes, as GeoJSON | Yes |
| QuPath project file | `project.qpproj`, from the QuPath project folder | Recommended: the app reads the image scale from it |
| Feature table | One row per ROI and one column per feature, plus a column with the ROI ID; or a Spectronaut protein report | Yes, unless the ROI file has QuPath measurements |

## 1. The image

In QuPath, open the image, then:

1. **Hide all annotations and detections.** The app draws the ROIs itself, so they should not be part of the image.
2. **Click on an empty part of the image**, so that nothing is selected. Otherwise QuPath exports only the selected region, and the ROIs will not line up.
3. **Set the channel colors and brightness** the way you want them in the figure. The app uses the image as it looks in QuPath.
4. Choose **File › Export images… › Rendered RGB (with overlays)**.
5. **Format: PNG** (recommended) or TIFF. JPEG also works, but it can make the image look blurred or blocky.
6. **Downscale factor:** see below.

<div class="roiprot-screenshot-placeholder">
<strong>Screenshot to add:</strong> QuPath's toolbar with annotations and detections hidden.
<br>File: <code>qupath-hide-objects.png</code>
</div>

<div class="roiprot-screenshot-placeholder">
<strong>Screenshot to add:</strong> QuPath's "Export image" dialog with Rendered RGB (with overlays), PNG and the downscale factor.
<br>File: <code>qupath-export-image.png</code>
</div>

### Which downscale factor?

The full-size image is usually too large for the app, so QuPath exports a smaller copy. To find the factor, take the longer side of the full-size image in pixels, divide it by 10,000 and round up:

| Longer side of the full-size image | Downscale factor |
| --- | --- |
| 38,700 px | 4 |
| 20,000 px | 2 |
| 9,000 px | 1 (no downscale) |

QuPath shows the image's width and height in the Image tab on the left. The app takes images of up to {{image_pixels_million}} million pixels (e.g. 10,000 × 10,000) and {{image_mb}} MB. If your image is larger, the app says which factor to use instead.

If you will not upload the QuPath project file, write the factor down: the app then asks for it.

## 2. The ROI file (GeoJSON)

1. Choose **File › Object data… › Export as GeoJSON**.
2. Export **annotations only** (not detections or cells), as a **FeatureCollection**.
3. **Measurements:** keep them if you want to color the ROIs by QuPath measurements too (e.g. area, or cell counts made in QuPath). In the app their names end in "(QuPath)". Otherwise leave them out.

**The ROI ID:** each ROI needs an ID, stored as its annotation **name** or its annotation **class** in QuPath, with the same IDs as in your table. The app finds out which one it is and shows its choice; you can change it. Annotations without an ID (e.g. a tissue outline) are listed, and you can hide them.

The ROI file can be up to {{geojson_mb}} MB.

<div class="roiprot-screenshot-placeholder">
<strong>Screenshot to add:</strong> QuPath's GeoJSON export dialog with annotations only and FeatureCollection.
<br>File: <code>qupath-export-geojson.png</code>
</div>

## 3. The QuPath project file

Upload `project.qpproj` from the QuPath project folder, as it is. The app reads only the image sizes, the pixel size and the image names from it, to work out how much smaller the exported image is and to draw the scale bar. It ignores the folder paths in the file and never saves them. If the project has several images, you pick yours from a list.

**Without the project file**, type the downscale factor you used in the export. You can also type the pixel size of the full-size image (in µm, as shown in QuPath's Image tab); without it there is no scale bar.

<div class="roiprot-screenshot-placeholder">
<strong>Screenshot to add:</strong> a QuPath project folder with the file project.qpproj.
<br>File: <code>qupath-project-folder.png</code>
</div>

## 4. The feature table

The table comes from your own analysis:

- **CSV or TSV**, with commas, semicolons or tabs between the cells.
- **One row per ROI** and **one column per feature**. Values can be numbers or categories (e.g. a grade); empty cells are missing values.
- **One column with the ROI ID**, with the same IDs as in QuPath. Extra spaces and upper or lower case are ignored (with a note).
- Up to {{table_mb}} MB.

For example:

| ROI | Protein A | Protein B | Grade |
| --- | --- | --- | --- |
| roi_1 | 12.5 | 0.8 | high |
| roi_2 | 9.1 | | low |

**A Spectronaut protein report** can be used as it is: the default protein report, as a tab-separated file, with one row per protein and one PG.Quantity column per sample. The app finds it on its own and turns it around, so each sample becomes a row.

- **Each sample is linked to its ROI by name:** the QuPath ROI name must be part of the sample's name, as a whole piece. For example, the ROI `tumor_1` is found in `20260820_IF_tumor_1_Slot1-39_1_12009`, but not in `..._tumor_10_...`. A sample with no ROI name, or with two, is listed.
- **Feature names:** gene names (PG.Genes) at first. Under "What the app found" you can choose protein groups or protein names instead. Where a protein has no gene name, its protein group is used; where two proteins share a name, the protein group is added, e.g. `Gls (D3Z7P3-2)`. The feature list shows each protein's gene and protein group, so you can search by either.
- **Values:** PG.Quantity as in the report. "Show log2 values" shows their log2 instead (only on screen and in the export; your file is not changed). `NaN` and `Filtered` are missing values.

## What the app checks

After the upload, "What the app found" lists what the app noticed, in calm words, and what to do about it. For example:

- **The image does not have the same shape as in the QuPath project:** a sign that the image was cropped, or that only a selected region was exported. The ROIs are then not drawn, so they are never shown in the wrong place.
- **ROIs reach past the edge of the image:** the downscale factor may be wrong, or the image may be cropped.
- **An image over {{image_pixels_million}} million pixels, or a file over its size limit:** it is stopped before it is sent, with a message saying what to do.
- **A JPEG image:** it works, but PNG gives sharper figures.
- **ROIs without a table row, table rows without an ROI, or IDs used twice.**

## Size limits

| File | Limit |
| --- | --- |
| Image | {{image_pixels_million}} million pixels and {{image_mb}} MB |
| ROI file (GeoJSON) | {{geojson_mb}} MB |
| QuPath project file | {{qpproj_mb}} MB |
| Feature table | {{table_mb}} MB |
| Saved work with your files (zip) | {{saved_mb}} MB |
| Saved settings or style | {{settings_mb}} MB |
