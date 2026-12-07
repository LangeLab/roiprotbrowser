<!--
  The "Prepare your files" page of the ROI Protein Browser.

  This is plain Markdown: edit the text freely. The app shows it on the
  "Prepare your files" tab (help_page() in R/fct_help_page.R).

  Words in double curly brackets, e.g. {{image_mb}}, are filled in by the
  app from its upload limits (upload_limits() in R/utils_limits.R), so the
  page always gives the limits the app checks. Keep them as they are.

  LAYOUT: each section is a row, the text on the left and boxes on the
  right (the .roiprot-row classes in custom.css):
    <div class="roiprot-row"><div class="roiprot-main">
    (blank line, then the Markdown text, then a blank line)
    </div><aside class="roiprot-aside">
    (the boxes, in HTML)
    </aside></div>
  A row can also have no boxes: end it with </div></div> right after the
  text.
  The seven numbered sections open and close, and start closed. Each is
  wrapped in <details>, with its heading and a short line about it in
  the <summary> (in HTML, as the heading is not Markdown there):
    <details class="roiprot-section">
    <summary><h2>1. The image</h2><span class="roiprot-section-gist">The short line.</span></summary>
    (the section's rows)
    </details>
  The short line shows while the section is closed. A section that a
  link opens has an id on its heading, e.g. <h2 id="feature-metadata">:
  the link names it, here <a href="#" data-roiprot-section="feature-metadata">section 6</a>,
  and on "How to use" also with data-roiprot-tab="help" (back_link.js).
  Keep the id when you change the heading.
  A section's box
  starts level with its first line of text. Section 4 is two rows: the
  intro and Option A, with no box, then Option B, with both boxes (how a
  sample finds its ROI, and the workflow) beside it.
  With class="roiprot-row roiprot-row-fill" (section 1), the numbered
  steps spread out so the last one ends level with the box beside them.
  With class="roiprot-row roiprot-row-beside" (section 2), the box
  beside the steps runs from the first step to the end of the last one.
  Screenshots go on a line of their own across the whole row (text and
  boxes), so they are shown big enough to read:
    <div class="roiprot-shots">
    (blank line, the screenshots, blank line)
    </div>
  inside the row, after </aside> or after the text's </div>. Text after
  them goes in a new <div class="roiprot-main"> (section 2 does this for
  "The ROI ID", under its screenshot).
  Keep the blank lines around the Markdown text, and NO blank lines inside
  the boxes: a blank line there ends the HTML and the rest shows as text.
  The two "Before you upload" boxes (QuPath files, beside "What the app
  found", after the sections; a SpatialData file, in section 5) have real checkboxes
  (roiprot-check-tick): each line is
    <li><label><input type="checkbox" autocomplete="off">The text</label></li>
  (autocomplete="off", or Firefox ticks them again after a reload). Their
  "Go to upload" link goes to the image's upload field
  (data-roiprot-upload="image"; help_checklists.js) or to the SpatialData
  field (data-roiprot-upload="spatialdata"), and turns the switch above
  the upload fields to that kind of files.

  SCREENSHOTS: PNGs in the folder inst/app/www/help/. There are four:
    - screenshot_1.png: QuPath's toolbar, the buttons that hide annotations
      and detections (in "1. The image", under the steps and the box);
    - screenshot_2.png: File > Export images > Rendered RGB (with overlays)
      and the "Export image region" dialog, PNG and downsample factor (in
      "1. The image", after screenshot_1.png);
    - screenshot_3.png: the "Export objects" (GeoJSON) dialog, with the
      Export choice and "Export as FeatureCollection" ticked (in "2. The
      ROI file", after the steps);
    - screenshot_4.png: a QuPath project folder with the file
      project.qpproj (end of "3. The QuPath project file").
  On the page they are shown at most about 1,200 px wide (never larger
  than the PNG): keep the text in them big enough at that width, e.g. by
  cropping to the part that matters. A click on a screenshot opens it big,
  over the page (image_zoom.js), with its alt text (in the square
  brackets) under it.
  To replace one, save the new PNG under the same name. To add one, save
  it there and put one line like this in a roiprot-shots line, with a
  blank line before and after it:
       ![What the picture shows](www/help/screenshot_5.png)
  The screenshots show a real, unpublished image (file and ROI names).
  That is fine while v1 is for internal testing only; the data will be
  published by the time the app is hosted for others.
-->

<div class="roiprot-row"><div class="roiprot-main">

# Prepare your files

You need three or four files to start. Export them once per image, and you are ready. Or, if your data is a SpatialData object, use just one file instead (see <a href="#" data-roiprot-section="spatialdata">section 5</a>). Have statistics for features, e.g. p-values? Add them as feature metadata: see <a href="#" data-roiprot-section="feature-metadata">section 6</a>. Global and phospho data from the same ROIs? Use one feature data file for both (see <a href="#" data-roiprot-section="second-feature">section 7</a>).

| File | What it is | Needed? |
| --- | --- | --- |
| Image | A smaller copy of the whole image, from QuPath (PNG recommended) | Yes |
| ROI file | A `.geojson` file from QuPath, with the ROI shapes | Yes |
| QuPath project file | `project.qpproj`, from your QuPath project folder | Recommended: it gives the app the image scale. Without it, you have to type the downsample factor yourself |
| Feature data | Your own table, or a Spectronaut report (protein, peptide, precursor or PTM site) | Yes, unless the ROI file has QuPath measurements |
| *Or:* SpatialData file | A `.zarr` folder, zipped, with the image, the ROI shapes and the table in one | Instead of the four files above |
| Feature metadata | Results of your own analysis, one row per feature (e.g. p-values) | Optional (works with the separate files or SpatialData) |

</div><aside class="roiprot-aside">
<div class="roiprot-box">
<div class="roiprot-box-label">Input files</div>
<h4>Where each file comes from</h4>
<div class="roiprot-sources-head">From QuPath</div>
<div class="roiprot-file"><span>Image</span><code>.png</code></div>
<div class="roiprot-file"><span>ROI file</span><code>.geojson</code></div>
<div class="roiprot-file roiprot-file-optional"><span>Project file</span><code>project.qpproj</code></div>
<div class="roiprot-sources-head">From your analysis</div>
<div class="roiprot-file"><span>Feature data</span><code>.csv / .tsv</code></div>
<div class="roiprot-file roiprot-file-optional"><span>Feature metadata</span><code>.csv / .tsv</code></div>
<div class="roiprot-sources-or">or</div>
<div class="roiprot-sources-head">From SpatialData</div>
<div class="roiprot-file roiprot-file-bundle">
<div class="roiprot-file-bundle-head"><span>One file</span><code>.zarr, zipped</code></div>
<ul class="roiprot-file-parts"><li>Image</li><li>ROI shapes</li><li>Feature data</li></ul>
</div>
<div class="roiprot-sources-arrow" aria-hidden="true">&darr;</div>
<div class="roiprot-sources-app">ROI Protein Browser</div>
<p class="roiprot-box-note" style="margin-top: 0.5rem;">Dashed: recommended or optional, not needed.</p>
</div>
</aside></div>

<details class="roiprot-section">
<summary><h2>1. The image</h2><span class="roiprot-section-gist">Export the whole image from QuPath as a PNG, with the downsample factor you want.</span></summary>
<div class="roiprot-row roiprot-row-fill"><div class="roiprot-main">

In QuPath, open your project and the image with your ROIs, then:

1. **Hide all annotations and detections.**
2. **Click on an empty part of the image**, so nothing is selected. Otherwise QuPath exports only the selection, and the ROIs won't line up.
3. **Set the channel colors and brightness** the way you want them in your figure.
4. **File › Export images… › Rendered RGB (with overlays)**, as **PNG** (TIFF works too; JPEG also works, but can look blurry). "Rendered RGB" keeps your channel colors. "With overlays" would also draw any annotations shown, which is why you hid them in step 1.
5. **Downsample factor:** see the box on the right, "Which downsample factor?". If you are not uploading the project file, write it down: the app will ask for it.

</div><aside class="roiprot-aside">
<div class="roiprot-box">
<div class="roiprot-box-label">Examples</div>
<h4>Which downsample factor?</h4>
<p>Take the longer side of the full-size image in pixels (QuPath's Image tab shows it), divide it by 10,000 and round up.</p>
<table>
<thead><tr><th>Longer side</th><th>&divide; 10,000</th><th>Factor</th></tr></thead>
<tbody>
<tr><td>9,000 px</td><td>0.9</td><td><strong>1</strong></td></tr>
<tr><td>18,500 px</td><td>1.85</td><td><strong>2</strong></td></tr>
<tr><td>38,700 px</td><td>3.87</td><td><strong>4</strong></td></tr>
<tr><td>61,000 px</td><td>6.1</td><td><strong>7</strong></td></tr>
</tbody>
</table>
<p class="roiprot-box-note">Always round up, even from 6.1.</p>
<p class="roiprot-box-note">The app takes images of up to {{image_pixels_million}} million pixels (e.g. 10,000 × 10,000). Too big? The app tells you which factor to use.</p>
</div>
</aside><div class="roiprot-shots">

![QuPath's toolbar: the buttons that show and hide annotations (A) and detections (D)](www/help/screenshot_1.png)

![QuPath's File › Export images… › Rendered RGB (with overlays), and the Export image region dialog with PNG and a downsample factor of 4](www/help/screenshot_2.png)

</div></div>
</details>

<details class="roiprot-section">
<summary><h2>2. The ROI file (GeoJSON)</h2><span class="roiprot-section-gist">Export the ROIs from QuPath as GeoJSON. Their names (or classes) must match the ROI IDs in your feature data.</span></summary>
<div class="roiprot-row roiprot-row-beside"><div class="roiprot-main">

1. **Only some ROIs?** Select them first: in the **Annotations** tab, Ctrl+click each one (Cmd+click on a Mac). Exporting all of them? Skip this step.
2. **File › Export objects as GeoJSON…**
3. Under **Export**, pick one of the two options, and tick **Export as FeatureCollection**:
    - **All objects**: every annotation.
    - **Selected objects**: only the ones you selected in step 1.

    Detections (e.g. cells) in the file are fine: the app uses only the annotations.
4. **Measurements:** to color the ROIs by them (e.g. area or cell counts), leave **Exclude measurements** unticked. In the app, they're under **View › Feature**, with "(QuPath)" at the end of the name, e.g. "Area µm^2 (QuPath)". Type "QuPath" to see them all.

</div><aside class="roiprot-aside">
<div class="roiprot-box">
<div class="roiprot-box-label">Visual example</div>
<h4>How an ROI finds its row</h4>
<div class="roiprot-link-ids">
<div class="roiprot-link-ids-head">Name in QuPath</div><div></div><div class="roiprot-link-ids-head">ROI column of the feature data</div>
<code>tumor_1</code><span class="roiprot-link-ids-arrow" aria-hidden="true">&rarr;</span><code>tumor_1</code>
<code>tumor_2</code><span class="roiprot-link-ids-arrow" aria-hidden="true">&rarr;</span><code>tumor_2</code>
<code>stroma_1</code><span class="roiprot-link-ids-arrow" aria-hidden="true">&rarr;</span><code>stroma_1</code>
<span class="roiprot-link-ids-none">Tissue outline, no name</span><span aria-hidden="true"></span><span class="roiprot-link-ids-none">no row: can be hidden</span>
</div>
<p class="roiprot-box-note">The same idea works with the class instead of the name, if that's where your IDs are.</p>
<p class="roiprot-box-note"><strong>Upper or lower case doesn't matter:</strong> <code>Tumor_1</code> still finds <code>tumor_1</code>, but <strong>What the app found</strong> asks you to check that they're the same ROI.</p>
</div>
</aside><div class="roiprot-shots">

![QuPath's Export objects dialog: Export set to All objects, Exclude measurements unticked, Export as FeatureCollection ticked](www/help/screenshot_3.png)

</div><div class="roiprot-main">

**The ROI ID:** each ROI's **name** or **class** in QuPath must match the ROI IDs in your feature data. The app works out whether to use the name or the class, and which feature data column has the IDs. If it picks wrong, change it under **Your files**: **ROI ID from** and **Feature data column with the ROI ID**. Annotations without an ID (e.g. a tissue outline) can be hidden: untick **Show annotations without an ROI ID** under **Style › ROIs**.

</div></div>
</details>

<details class="roiprot-section">
<summary><h2>3. The QuPath project file</h2><span class="roiprot-section-gist">Recommended: upload <code>project.qpproj</code> as it is, for the image scale and the scale bar.</span></summary>
<div class="roiprot-row"><div class="roiprot-main">

Upload `project.qpproj` (not the `.backup` copy) from your QuPath project folder, as it is. The app only reads the image sizes, the pixel size and the image names, to line up the ROIs and draw the scale bar. If the project has several images, pick the one you exported under **Your files › Image in the QuPath project**.

**No project file?** The GeoJSON has no image scale, so click **Type the downsample factor and pixel size**, under "QuPath project file", and type the factor you used. You can also type the pixel size of the full-size image (µm, from QuPath's Image tab) to get a scale bar.

</div><div class="roiprot-shots">

![A QuPath project folder, with the file project.qpproj selected](www/help/screenshot_4.png)

</div></div>
</details>

<details class="roiprot-section">
<summary><h2 id="feature-data">4. The feature data</h2><span class="roiprot-section-gist">Your own CSV or TSV table, one row per ROI, or a Spectronaut report as it is.</span></summary>
<div class="roiprot-row"><div class="roiprot-main">

Two options: your own table, or a Spectronaut report straight out of Spectronaut.

### Option A: your own table

- **CSV or TSV** (commas, semicolons or tabs all work).
- **One row per ROI, one column per feature**, plus **one column with the ROI ID** (the same IDs as in QuPath).
- Numbers or categories (e.g. a grade). Empty cells are missing values.

| ROI | Protein A | Protein B | Grade |
| --- | --- | --- | --- |
| roi_1 | 12.5 | 0.8 | high |
| roi_2 | 9.1 | | low |

</div></div>

<div class="roiprot-row"><div class="roiprot-main">

### Option B: a Spectronaut report

Upload it as it is, no need to change anything. The app recognizes it and flips it around, so each sample becomes a row.

**The format:** a Spectronaut report, as a tab-separated text file (`.tsv` or `.txt`). The protein report is the simplest, with **one row per protein** and these columns:

- `PG.ProteinGroups` (needed);
- **one `PG.Quantity` column per sample** (needed), named like `[1] run_tumor_1.d.PG.Quantity`;
- `PG.Genes` and `PG.ProteinNames` (optional, for nicer feature names). Other columns are ignored.

| PG.ProteinGroups | PG.Genes | [1] run_tumor_1.d.PG.Quantity | [2] run_tumor_2.d.PG.Quantity |
| --- | --- | --- | --- |
| P20152 | Vim | 1520.3 | 980.1 |
| Q9Z0X1 | Aifm1 | NaN | 210.7 |

**A precursor or peptide report works too.** Either with one quantity column per sample, as above, or with **one row per precursor and run**: the run in `R.FileName` (needed), and the quantities as columns, e.g. `PG.Quantity` and `EG.TotalQuantity (Settings)`. A precursor is named by its gene, sequence and charge, e.g. `Vim · LLEGEESR/2+`; a peptide by its gene and sequence. These reports are large: the limit is {{table_mb}} MB.

**A PTM site report works too** (e.g. phosphosites), in either layout: one `PTM.Quantity` column per sample, or one row per site and run, with `R.FileName`. Each site is a feature, named by its gene and site, e.g. `Stat1 Y701`, with its multiplicity when the site was seen multiply modified, e.g. `Stat1 S727 M2`. Spectronaut's default PTM report has no gene names, so the sites are named by their protein, e.g. `P42225 Y701`; for gene names, add `PG.Genes` to the report in Spectronaut. The sites are used as exported: the localization probability cutoff, and which modifications are in the report, are set in Spectronaut.

**Several quantities?** If the report has more than one (e.g. `PG.Quantity` for proteins and `EG.TotalQuantity (Settings)` for precursors, or `PG.IBAQ`), choose the one that colors the ROIs with **Quantity**, below your files. `PG.Quantity` is shown first; in a PTM report, `PTM.Quantity`.

**Name your samples after your ROIs.** Each sample's name must contain its QuPath ROI name (or class, if that's the ROI ID), as a whole piece. The sample's name is its column name without the number in brackets, the quantity and the raw file's ending (e.g. `.d` or `.raw`): `[1] run_tumor_1_slot3.d.PG.Quantity` gives `run_tumor_1_slot3`. In a report with one row per run, it's the run in `R.FileName`, without that ending. The rule:

- **The whole ROI name, with no letter or digit just before or after it.** The start or end of the sample's name, `_`, `-`, `.` or a space are all fine. `tumor_1` is found in `run_tumor_1_slot3`, but not in `run_tumor_10_slot3` (a `0` follows) or `run_xtumor_1` (an `x` comes before).
- **Upper and lower case don't matter.**
- **A name inside a longer one found doesn't count:** with the ROIs `tumor` and `tumor_1`, the sample `run_tumor_1` goes with `tumor_1`.
- **Two ROI names in one sample** (e.g. `run_tumor_1_tumor_2`): the sample goes with neither.

**What the app found** lists the samples that match no ROI or two, and the ROIs found in two samples (the first sample is used), so you can check them.

**Good to know:** gene names are used as feature names at first. You can switch to protein groups or protein names with **Feature names from**, below your files. Tick **Show log2 values** to see the values as log2. `NaN` and `Filtered` are missing values.

**Normalization is up to you.** The app shows the values as they are in the report and does not normalize them. For normalized values, choose **cross-run normalization** in Spectronaut before you export the report. **Show log2 values** only changes the scale; it does not normalize, and the lists you get when you click an ROI compare the values as they are. Checking that the values suit your question is your responsibility.

</div><aside class="roiprot-aside">
<div class="roiprot-box">
<div class="roiprot-box-label">Examples</div>
<h4>Which sample goes with ROI <code>tumor_1</code>?</h4>
<div class="roiprot-match roiprot-yes"><code>tumor_1</code><span class="roiprot-match-why">the same name: the simplest</span></div>
<div class="roiprot-match roiprot-yes"><code>run_tumor_1_slot3</code><span class="roiprot-match-why"><code>_</code> before and after <code>tumor_1</code></span></div>
<div class="roiprot-match roiprot-yes"><code>RUN-Tumor_1</code><span class="roiprot-match-why">case doesn't matter, and <code>-</code> is fine</span></div>
<div class="roiprot-match roiprot-no"><code>run_tumor_10_slot3</code><span class="roiprot-match-why">a <code>0</code> follows: that's <code>tumor_10</code></span></div>
<div class="roiprot-match roiprot-no"><code>run_tumor_1_tumor_2</code><span class="roiprot-match-why">two ROI names: goes with neither, and is listed</span></div>
<p class="roiprot-box-note">Just before and after the ROI name: the start or end of the sample's name, or anything but a letter or digit.</p>
</div>
<div class="roiprot-box">
<div class="roiprot-box-label">Example workflow</div>
<h4>From Spectronaut to a figure</h4>
<ol class="roiprot-flow">
<li>In Spectronaut, choose cross-run normalization if you want normalized values, then export the protein report as a <code>.tsv</code>.</li>
<li>Upload it under <strong>Feature data</strong>, as it is, with your other files.</li>
<li>Check <strong>What the app found</strong>: samples that match no ROI, or two, are listed there.</li>
<li>Gene names are used at first. Prefer protein groups or protein names? Switch under <strong>Feature names from</strong>.</li>
<li>Type a name in <strong>View › Feature</strong> to see it on the map. Tick <strong>Show log2 values</strong> if you want log2.</li>
</ol>
</div>
</aside></div>
</details>

<details class="roiprot-section">
<summary><h2 id="spatialdata">5. Or: a SpatialData file</h2><span class="roiprot-section-gist">Instead of the four files: a <code>.zarr</code> folder, zipped, with an image, ROI shapes and a table.</span></summary>
<div class="roiprot-row"><div class="roiprot-main">

If your data is a <a href="https://spatialdata.scverse.org" target="_blank" rel="noopener">SpatialData</a> object, the app can read it as it is. Above the upload fields, choose **SpatialData** and upload the `.zarr` folder, zipped (the whole folder, as one zip).

**It needs all three:**

- **an image** (any number of resolution levels);
- **ROI shapes**: polygons, or circles (a center and a radius);
- **a table with one row per ROI, linked to the shapes**: in SpatialData, the table's *region* is the shapes' name, and its *instance key* is the column with the ROI IDs. The values are the table's matrix, plus its other columns (numbers or categories).

**What the app reads:**

- **The sharpest image level** up to {{image_pixels_million}} million pixels; the other levels are not unzipped.
- **Grey or color images** (1 or 3 channels) as they are. Any other number of channels (e.g. fluorescence): the first channel, in grey.
- **Several images?** The first is shown; choose another under **Image in the SpatialData file**.
- **The image and the ROIs are lined up** by the file's transforms (scale and translation). Rotated images or shapes can't be shown yet.
- **The pixel size**, for the scale bar, when the coordinate system's unit is a length (e.g. micrometer). Otherwise, type it under **Type the pixel size**.
- **The values as they are.** **Show log2 values**, below your files, shows the matrix as log2(value + **Pseudo count**). The pseudo count is 1 at first, so a 0 stays 0 rather than missing; set it to suit your data. The table's other columns (e.g. an area) and your file are not changed.

**Too large?** The limit is {{spatialdata_mb}} MB. Keep only what the app needs, in Python:

```python
import spatialdata as sd
full = sd.read_zarr("my_data.zarr")
small = sd.SpatialData(
    images={"image": full.images["my_image"]},
    shapes={"rois": full.shapes["my_rois"]},
    tables={"table": full.tables["my_table"]},
)
small.write("small.zarr")
```

Whole-slide images with very large levels may still be too big: save the image with smaller levels, or save a downsampled copy of it.

</div><aside class="roiprot-aside">
<div class="roiprot-box">
<div class="roiprot-box-label">Checklist</div>
<h4>Before you upload a SpatialData file</h4>
<ul class="roiprot-check roiprot-check-tick">
<li><label><input type="checkbox" autocomplete="off">The whole <code>.zarr</code> folder, zipped, as one file</label></li>
<li><label><input type="checkbox" autocomplete="off">An image, ROI shapes and a table, all in it</label></li>
<li><label><input type="checkbox" autocomplete="off">The table linked to the shapes (its region and instance key)</label></li>
<li><label><input type="checkbox" autocomplete="off">Under {{spatialdata_mb}} MB (if not, trim it to those three: see <strong>Too large?</strong> in this section)</label></li>
<li><label><input type="checkbox" autocomplete="off">The pixel size at hand, if the coordinates have no length unit</label></li>
</ul>
<p class="roiprot-box-note">Ready? <a href="#" data-roiprot-upload="spatialdata">Go to upload</a></p>
</div>
<div class="roiprot-box">
<div class="roiprot-box-label">Example workflow</div>
<h4>From SpatialData to a figure</h4>
<ol class="roiprot-flow">
<li>Zip the whole <code>.zarr</code> folder.</li>
<li>Above the upload fields, choose <strong>SpatialData</strong> and upload the zip.</li>
<li>Check <strong>What the app found</strong>: the image level shown, the ROIs without a table row, the pixel size.</li>
<li>No scale bar? Type the pixel size of the full-size image.</li>
<li>Type a name in <strong>View › Feature</strong> to see it on the map. Tick <strong>Show log2 values</strong> if you want log2, and set the pseudo count.</li>
</ol>
</div>
</aside></div>
</details>

<details class="roiprot-section">
<summary><h2 id="feature-metadata">6. Optional: feature metadata</h2><span class="roiprot-section-gist">Results of your own analysis, one row per feature (e.g. p-values), to filter the features and export the significant ones.</span></summary>
<div class="roiprot-row"><div class="roiprot-main">

The feature metadata holds **the results of your own analysis**, one row per feature: e.g. a p-value, an adjusted p-value, a fold change or a pathway for each protein. Upload it under **Feature metadata**, below **Feature data**. The app computes nothing: it shows your values, and lets you sort and filter the features by them.

**The format:**

- **CSV or TSV**, **one row per feature**, any columns (numbers or text).
- **One column with the feature names**, the same as in your feature data. For a Spectronaut report, genes, protein groups or protein names all work, whatever **Feature names from** shows. The app finds this column itself and says which one under **What the app found**; change it with **Feature metadata column with the feature names**.
- Upper and lower case and extra spaces don't matter. Rows that match no feature are listed, so you can check them.
- **A peptide or precursor report?** One row per protein group is enough: each peptide or precursor gets the row of its protein group.

| Protein group | Gene | logFC | adj.P.Val | Pathway |
| --- | --- | --- | --- | --- |
| P20152 | Vim | 2.1 | 0.003 | Cytoskeleton |
| Q9Z0X1 | Aifm1 | -0.8 | 0.41 | Apoptosis |

**From limma?** The `topTable()` output works as it is. The example below is **two groups**, from a design made with `~ group`:

```r
results <- limma::topTable(fit, coef = 2, number = Inf)
write.csv(results, "limma_results.csv")
```

- **`coef = 2`** is the comparison: the second column of the design matrix, which for two groups (`~ group`) is the difference between them. **Another design?** With more groups, a paired or interaction design, or a contrast of your own (`makeContrasts()`, then `contrasts.fit()`), the coefficients are numbered differently: give the `coef` of the comparison you want, and see the <a href="https://bioconductor.org/packages/release/bioc/vignettes/limma/inst/doc/usersguide.pdf" target="_blank" rel="noopener">limma User&rsquo;s Guide</a> (PDF) for the design that matches yours.
- **`number = Inf`**: otherwise `topTable()` gives only the top 10 rows.
- **`write.csv()`** keeps the row names (your protein IDs) as the first column, and the app finds it. With `write.table()`, add `col.names = NA`: otherwise the column names shift by one.
- **Several comparisons?** Put them side by side in one file (e.g. `logFC_tumor`, `adj.P.Val_tumor`, `logFC_stroma`): one feature metadata file is used at a time.

**In the app:** **Filter features** opens on the right of the figure, with a table: one row per feature and your columns. Sort it, search it, and click a row to see that feature on the map. Under **Filter by**, keep the features below or above a value, or **further from 0 than** a value (e.g. a fold change further from 0 than 1: up and down at once), or with some values of a text column. **Add the filtered features to the batch export** makes one figure each in the zip, and **Download the filtered features** gives the rows as shown, with all your columns. The table and the filter are saved with your work.

</div><aside class="roiprot-aside">
<div class="roiprot-box">
<div class="roiprot-box-label">Example workflow</div>
<h4>From limma to figures of the significant proteins</h4>
<ol class="roiprot-flow">
<li>In R: <code>topTable(fit, coef = 2, number = Inf)</code>, then <code>write.csv()</code>.</li>
<li>Upload it under <strong>Feature metadata</strong>, with your other files.</li>
<li>Check <strong>What the app found</strong>: the column it matched, and how many features.</li>
<li>Under <strong>Filter features</strong>, keep <code>adj.P.Val</code> below 0.05, and <code>logFC</code> further from 0 than 1.</li>
<li><strong>Add the filtered features to the batch export</strong>, then <strong>Export › Download as zip</strong>.</li>
</ol>
</div>
<div class="roiprot-box">
<div class="roiprot-box-label">Visual example</div>
<h4>How a row finds its feature</h4>
<div class="roiprot-link-ids">
<div class="roiprot-link-ids-head">Feature metadata</div><div></div><div class="roiprot-link-ids-head">Feature</div>
<code>P20152</code><span class="roiprot-link-ids-arrow" aria-hidden="true">&rarr;</span><code>Vim</code>
<code>vim</code><span class="roiprot-link-ids-arrow" aria-hidden="true">&rarr;</span><code>Vim</code>
<code>Notaprotein</code><span aria-hidden="true"></span><span class="roiprot-link-ids-none">no feature: listed for you</span>
</div>
<p class="roiprot-box-note">By its name, or for a Spectronaut report also by its protein group, gene or protein name.</p>
</div>
</aside></div>
</details>

<details class="roiprot-section">
<summary><h2 id="second-feature">7. Global and phospho from the same ROIs</h2><span class="roiprot-section-gist">Proteins and phosphosites in one feature data file, with each site on its own or normalized to its protein, to show a protein and its site on one figure.</span></summary>
<div class="roiprot-row"><div class="roiprot-main">

Measured the same ROIs with global proteomics and phosphoproteomics? Put both in **one feature data file** (your own table, Option A in <a href="#" data-roiprot-section="feature-data">section 4</a>): one row per ROI, and **one column each**, with names that tell them apart:

- **the protein**, e.g. `Vim`;
- **the site**, e.g. `Vim_S72`;
- **the site normalized to its protein** (optional), e.g. `Vim_S72_norm`: how much the site changes beyond what its protein's amount explains. This is the usual way to put phospho and global data together.

| ROI | Vim | Vim_S72 | Vim_S72_norm |
| --- | --- | --- | --- |
| Middle_1 | 21.4 | 15.2 | -6.2 |
| Middle_2 | 20.9 | 15.9 | -5.0 |
| Edge_1 | 22.0 | | |

**The normalized column**, in R, from the values as measured:

```r
table$Vim_S72_norm <- log2(table$Vim_S72) - log2(table$Vim)
```

Already log2? Then it's `table$Vim_S72 - table$Vim`.

**Optional: center it on 0.** If the site and the protein come from separate runs, the normalized values have no fixed zero (they can all be below 0, as above): only the differences between ROIs matter. To put the middle ROI at 0, subtract the median:

```r
table$Vim_S72_norm <- table$Vim_S72_norm - median(table$Vim_S72_norm, na.rm = TRUE)
```

**Good to know:**

- **Leave sites that were not detected empty.** Don't fill them in (impute): an empty cell is "no value". Whether a site is detected also depends on how deeply each ROI was measured, so a missing site doesn't mean no phosphorylation.
- **Proteins and sites on the same scale**, e.g. all log2. **Show log2 values** works only for a Spectronaut report or a SpatialData file, so in your own table, put in the log2 values yourself. The normalized site is a log2 ratio already.
- **The ROI column has the QuPath ROI names.** The sample names of the two runs often differ from them (e.g. a run ending in `IF-M1` for the ROI `Middle_1`): rename the samples to the ROI names before you join the two tables.
- **Optional: the number of sites detected per ROI**, as a column of its own (e.g. `n_sites`). Color the ROIs by it to check how deeply each ROI was measured.
- **In the feature metadata** (<a href="#" data-roiprot-section="feature-metadata">section 6</a>), a `Type` column (protein or phosphosite) and a `Gene` column let you filter, e.g. only the sites, or only one gene.

**In the app:** color the ROIs by the protein under **View › Feature**, and show the site inside each ROI as a **second feature**, under **Style › Second feature**: the site itself, to see both levels, or the normalized site, to see what the protein's amount doesn't explain. It is colored by its value and shows only where the site has a value. By default the colors are viridis, or, when the values are on both sides of 0, blue below 0 and red above, with 0 in the middle. Hover over or click an ROI for both values. In a batch export, every figure has the same second feature.

</div><aside class="roiprot-aside">
<div class="roiprot-box">
<div class="roiprot-box-label">Example workflow</div>
<h4>From global and phospho to one figure</h4>
<ol class="roiprot-flow">
<li>Rename the samples of both tables to the QuPath ROI names.</li>
<li>Join the two tables by ROI, leaving sites empty where they were not detected.</li>
<li>Optional: add the normalized column: <code>log2(site) - log2(protein)</code>.</li>
<li>Upload the joined table under <strong>Feature data</strong>.</li>
<li>Pick the protein under <strong>View › Feature</strong>, and the site, or the normalized site, under <strong>Style › Second feature</strong>.</li>
</ol>
</div>
</aside></div>
</details>

<div class="roiprot-row"><div class="roiprot-main">

## What the app found

After you upload, **What the app found** (under the figure) tells you what it noticed, and what to do about it. For example:

- **The image doesn't fit the QuPath project:** it was probably cropped, only a selected region was exported, or it belongs to another image in the project. The ROIs are then not drawn, so they're never shown in the wrong place.
- **ROIs reach past the edge of the image:** the downsample factor may be wrong.
- **ROI IDs that match the feature data poorly, or only when upper and lower case are ignored.** If the name and the class match equally well, the app asks you to choose.
- **ROIs without a row in the feature data, rows without an ROI, or IDs used twice.** In a Spectronaut report, also samples that match two ROIs.
- **No pixel size in the project file:** no scale bar until you type it.
- **Files the app can't use** (e.g. a GeoJSON with only detections, or a table that isn't a Spectronaut report): the message says what to export instead.
- **A SpatialData file without an image, ROI shapes or a table linked to them**, or with transforms the app can't read: the message says what is missing.
- **Feature metadata:** the column it matched to your features, how many matched, and rows that match no feature.
- **Files that are too large** are stopped before they're sent.

</div><aside class="roiprot-aside">
<div class="roiprot-box">
<div class="roiprot-box-label">Checklist</div>
<h4>Before you upload QuPath files</h4>
<ul class="roiprot-check roiprot-check-tick">
<li><label><input type="checkbox" autocomplete="off">Annotations and detections hidden in the image</label></li>
<li><label><input type="checkbox" autocomplete="off">Nothing selected when exporting the image</label></li>
<li><label><input type="checkbox" autocomplete="off"><code>project.qpproj</code> at hand, or the downsample factor written down</label></li>
<li><label><input type="checkbox" autocomplete="off">GeoJSON: all or selected annotations, as a FeatureCollection</label></li>
<li><label><input type="checkbox" autocomplete="off">ROI names (or classes) match the IDs in the feature data</label></li>
</ul>
<p class="roiprot-box-note">Ready? <a href="#" data-roiprot-upload="image">Go to upload</a> · SpatialData? See its checklist in <a href="#" data-roiprot-section="spatialdata">section 5</a></p>
</div>
<div class="roiprot-box">
<div class="roiprot-box-label">Troubleshooting</div>
<h4>Something looks off?</h4>
<div class="roiprot-symptom"><strong>The ROIs are not drawn</strong>Export the image again with nothing selected, and nothing cropped.</div>
<div class="roiprot-symptom"><strong>The ROIs are too big, too small or shifted</strong>Check the downsample factor: it must be the one used in the export.</div>
<div class="roiprot-symptom"><strong>Many ROIs have no value</strong>Their IDs don't match the feature data. Check the ROI ID choice, and the names in QuPath.</div>
<div class="roiprot-symptom"><strong>No scale bar</strong>Upload the project file, or type the pixel size of the full-size image.</div>
</div>
</aside></div>

<div class="roiprot-row"><div class="roiprot-main">

## Size limits

| File | Limit |
| --- | --- |
| Image | {{image_pixels_million}} million pixels and {{image_mb}} MB |
| ROI file (GeoJSON) | {{geojson_mb}} MB |
| QuPath project file | {{qpproj_mb}} MB |
| Feature data | {{table_mb}} MB |
| Feature metadata | {{metadata_mb}} MB |
| SpatialData file (zip) | {{spatialdata_mb}} MB |
| Saved work with your files (zip) | {{saved_mb}} MB |
| Saved settings or style | {{settings_mb}} MB |

</div></div>
