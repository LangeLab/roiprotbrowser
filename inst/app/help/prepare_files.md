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
  Keep the blank lines around the Markdown text, and NO blank lines inside
  the boxes: a blank line there ends the HTML and the rest shows as text.

  SCREENSHOTS: PNGs in the folder inst/app/www/help/. There are four:
    - screenshot_1.png: QuPath's toolbar, the buttons that hide annotations
      and detections (in "1. The image", after the steps);
    - screenshot_2.png: File > Export images > Rendered RGB (with overlays)
      and the "Export image region" dialog, PNG and downsample factor (in
      "1. The image", before "Which downsample factor?");
    - screenshot_3.png: the "Export objects" (GeoJSON) dialog, with the
      Export choice and "Export as FeatureCollection" ticked (in "2. The
      ROI file", after the steps);
    - screenshot_4.png: a QuPath project folder with the file
      project.qpproj (end of "3. The QuPath project file").
  To replace one, save the new PNG under the same name. To add one, save
  it there and put one line like this where it goes, with a blank line
  before and after it:
       ![What the picture shows](www/help/screenshot_5.png)
  The screenshots show a real, unpublished image (file and ROI names).
  That is fine while v1 is for internal testing only; the data will be
  published by the time the app is hosted for others.
-->

<div class="roiprot-row"><div class="roiprot-main">

# Prepare your files

You need three or four files. Export them once per image, and you're set.

| File | What it is | Needed? |
| --- | --- | --- |
| Image | A smaller copy of the whole image, from QuPath (PNG is best) | Yes |
| ROI file | The ROI shapes, as GeoJSON, from QuPath | Yes |
| QuPath project file | `project.qpproj`, from your QuPath project folder | Recommended: it gives the app the image scale. Without it, you type the downsample factor yourself |
| Feature table | Your own table, or a Spectronaut protein report | Yes, unless the ROI file has QuPath measurements |

</div><aside class="roiprot-aside">
<div class="roiprot-box">
<div class="roiprot-box-label">At a glance</div>
<h4>Where each file comes from</h4>
<div class="roiprot-sources-head">From QuPath</div>
<div class="roiprot-file"><span>Image</span><code>.png</code></div>
<div class="roiprot-file"><span>ROI file</span><code>.geojson</code></div>
<div class="roiprot-file roiprot-file-optional"><span>Project file</span><code>project.qpproj</code></div>
<div class="roiprot-sources-head">From your analysis</div>
<div class="roiprot-file"><span>Feature table</span><code>.csv / .tsv</code></div>
<div class="roiprot-sources-arrow" aria-hidden="true">&darr;</div>
<div class="roiprot-sources-app">ROI Protein Browser</div>
<p class="roiprot-box-note" style="margin-top: 0.5rem;">Dashed: recommended, not needed.</p>
</div>
</aside></div>

<div class="roiprot-row"><div class="roiprot-main">

## 1. The image

In QuPath, open the image, then:

1. **Hide all annotations and detections.** The app draws the ROIs itself.
2. **Click on an empty part of the image**, so nothing is selected. Otherwise QuPath exports only the selection, and the ROIs won't line up.
3. **Set the channel colors and brightness** the way you want them in your figure.
4. **File › Export images… › Rendered RGB (with overlays)**, as **PNG** (TIFF works too; JPEG also works, but can look blurry). "Rendered RGB" keeps your channel colors. "With overlays" would also draw any annotations shown, which is why you hid them in step 1.
5. **Downsample factor:** see below.

![QuPath's toolbar: the buttons that show and hide annotations (A) and detections (D)](www/help/screenshot_1.png)

![QuPath's File › Export images… › Rendered RGB (with overlays), and the Export image region dialog with PNG and a downsample factor of 4](www/help/screenshot_2.png)

### Which downsample factor?

Take the longer side of the full-size image in pixels (QuPath's Image tab shows it), divide it by 10,000 and round up. For example, 38,700 px gives 4, and 9,000 px gives 1 (no downsampling).

The app takes images of up to {{image_pixels_million}} million pixels (e.g. 10,000 × 10,000). If yours is too big, the app tells you which factor to use. Not uploading the project file? Write the factor down, the app will ask for it.

</div><aside class="roiprot-aside">
<div class="roiprot-box">
<div class="roiprot-box-label">Examples</div>
<h4>Downsample factor, worked out</h4>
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
</div>
</aside></div>

<div class="roiprot-row"><div class="roiprot-main">

## 2. The ROI file (GeoJSON)

1. **File › Export objects as GeoJSON…**
2. Under **Export**, choose which annotations to export, and tick **Export as FeatureCollection**. Detections (e.g. cells) in the file are fine: the app uses only the annotations.
    - **All objects**: all the annotations.
    - **Selected objects**: only some of them. Select those annotations in QuPath first.
3. **Measurements:** keep them if you'd like to color the ROIs by them (e.g. area or cell counts). In the app, their names end in "(QuPath)".

![QuPath's Export objects dialog: Export set to All objects, Exclude measurements unticked, Export as FeatureCollection ticked](www/help/screenshot_3.png)

**The ROI ID:** each ROI's **name** or **class** in QuPath must match the IDs in your table. The app works out which one it is, and you can change it. Annotations without an ID (e.g. a tissue outline) can be hidden.

</div><aside class="roiprot-aside">
<div class="roiprot-box">
<div class="roiprot-box-label">Visual example</div>
<h4>How an ROI finds its row</h4>
<div class="roiprot-link-ids">
<div class="roiprot-link-ids-head">Name in QuPath</div><div></div><div class="roiprot-link-ids-head">ROI column of the table</div>
<code>tumor_1</code><span class="roiprot-link-ids-arrow" aria-hidden="true">&rarr;</span><code>tumor_1</code>
<code>tumor_2</code><span class="roiprot-link-ids-arrow" aria-hidden="true">&rarr;</span><code>tumor_2</code>
<code>stroma_1</code><span class="roiprot-link-ids-arrow" aria-hidden="true">&rarr;</span><code>stroma_1</code>
<span class="roiprot-link-ids-none">Tissue outline, no name</span><span aria-hidden="true"></span><span class="roiprot-link-ids-none">no row: can be hidden</span>
</div>
<p class="roiprot-box-note">The same idea works with the class instead of the name, if that's where your IDs are.</p>
</div>
</aside></div>

<div class="roiprot-row"><div class="roiprot-main">

## 3. The QuPath project file

Upload `project.qpproj` from your QuPath project folder, as it is. The app only reads the image sizes, the pixel size and the image names, to line up the ROIs and draw the scale bar. If the project has several images, pick yours from the list.

**No project file?** The GeoJSON has no image scale, so click **Type the downsample factor and pixel size**, under "QuPath project file", and type the factor you used. You can also type the pixel size of the full-size image (µm, from QuPath's Image tab) to get a scale bar.

![A QuPath project folder, with the file project.qpproj selected](www/help/screenshot_4.png)

</div><aside class="roiprot-aside">
<div class="roiprot-box">
<div class="roiprot-box-label">Visual example</div>
<h4>Which file in the project folder</h4>
<pre class="roiprot-tree">My QuPath project/
├── classifiers/
├── data/
├── thumbnails/
├── <mark>project.qpproj</mark>   ← this one
└── project.qpproj.backup
</pre>
<p class="roiprot-box-note">Not the <code>.backup</code> copy. The project file is small: the images stay where they are.</p>
</div>
</aside></div>

<div class="roiprot-row"><div class="roiprot-main">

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

**Normalization is up to you.** The app shows the values as they are in the report and does not normalize them, and depending on your Spectronaut settings they may not be normalized. The app offers the option to log2 convert only to address the scaling. If you want them normalized across runs, choose **cross-run normalization** in your Spectronaut analysis settings before you export the report. This also matters when you click an ROI: its list of proteins most above the other ROIs compares the ROIs' values as they are. Checking that the values suit your question is your responsibility.

</div><aside class="roiprot-aside">
<div class="roiprot-box">
<div class="roiprot-box-label">Examples</div>
<h4>Which sample goes with ROI <code>tumor_1</code>?</h4>
<div class="roiprot-match roiprot-yes"><code>run_tumor_1_slot3</code><span class="roiprot-match-why">contains <code>tumor_1</code> as a whole piece</span></div>
<div class="roiprot-match roiprot-yes"><code>tumor_1</code><span class="roiprot-match-why">the same name: the simplest</span></div>
<div class="roiprot-match roiprot-no"><code>run_tumor_10_slot3</code><span class="roiprot-match-why">that's <code>tumor_10</code>, not <code>tumor_1</code></span></div>
<div class="roiprot-match roiprot-no"><code>run_tumor_1_tumor_2</code><span class="roiprot-match-why">fits two ROIs, so it's listed for you to check</span></div>
</div>
<div class="roiprot-box">
<div class="roiprot-box-label">Example workflow</div>
<h4>From Spectronaut to a figure</h4>
<ol class="roiprot-flow">
<li>In Spectronaut, choose cross-run normalization if you want normalized values, then export the protein report as a <code>.tsv</code>.</li>
<li>Upload it as the feature table, as it is.</li>
<li>Check <strong>What the app found</strong>: any sample without an ROI is listed there.</li>
<li>Pick gene or protein names under <strong>Feature names from</strong>.</li>
<li>Tick <strong>Show log2 values</strong>, then type a gene name to see it on the map.</li>
</ol>
</div>
</aside></div>

<div class="roiprot-row"><div class="roiprot-main">

## What the app checks

After you upload, **What the app found** (under the figure) tells you what it noticed, and what to do about it. For example:

- **The image does not have the same shape as in the QuPath project:** it was probably cropped, or only a selected region was exported. The ROIs are then not drawn, so they're never shown in the wrong place.
- **ROIs reach past the edge of the image:** the downsample factor may be wrong.
- **ROIs without a table row, rows without an ROI, or IDs used twice.**
- **Files that are too large** are stopped before they're sent.

</div><aside class="roiprot-aside">
<div class="roiprot-box">
<div class="roiprot-box-label">Troubleshooting</div>
<h4>Something looks off?</h4>
<div class="roiprot-symptom"><strong>The ROIs are not drawn</strong>Export the image again with nothing selected, and nothing cropped.</div>
<div class="roiprot-symptom"><strong>The ROIs are too big, too small or shifted</strong>Check the downsample factor: it must be the one used in the export.</div>
<div class="roiprot-symptom"><strong>Many ROIs have no value</strong>Their IDs don't match the table. Check the ROI ID choice, and the names in QuPath.</div>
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
| Feature table | {{table_mb}} MB |
| Saved work with your files (zip) | {{saved_mb}} MB |
| Saved settings or style | {{settings_mb}} MB |

</div><aside class="roiprot-aside">
<div class="roiprot-box">
<div class="roiprot-box-label">Checklist</div>
<h4>Before you upload</h4>
<ul class="roiprot-check">
<li>Annotations and detections hidden in the image</li>
<li>Nothing selected when exporting the image</li>
<li>Downsample factor written down</li>
<li>GeoJSON: all or selected annotations, as a FeatureCollection</li>
<li>ROI names (or classes) match the IDs in the table</li>
<li><code>project.qpproj</code> at hand, if you have it</li>
</ul>
</div>
</aside></div>
