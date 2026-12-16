test_that("the help page has the QuPath export steps, the downsample rule and the checks", {
  page <- as.character(help_page())
  for (heading in c("Prepare your files", "1. The image", "Which downsample factor?", "2. The ROI file (GeoJSON)",
                    "3. The QuPath project file", "4. The feature data", "Option A: your own table",
                    "Option B: a Spectronaut report", "What the app found", "Size limits")) {
    expect_match(page, sprintf(">%s</h", heading), fixed = TRUE, label = heading)
  }
  for (step in c("Rendered RGB (with overlays)", "Hide all annotations and detections", "nothing is selected",
                 "divide it by 10,000 and round up", "Export objects as GeoJSON", "All objects",
                 "Selected objects", "FeatureCollection",
                 "JPEG also works", "fit the QuPath project:",
                 # where things are in the app
                 "Ctrl+click each one", "Feature</strong>, with", "Feature data column with the ROI ID",
                 "Image in the QuPath project", "only changes the scale; it does not normalize",
                 # the Spectronaut report: the columns it needs, and how samples find their ROI
                 "PG.ProteinGroups", "one <code>PG.Quantity</code> column per sample", "tab-separated",
                 "must include its ROI name (or class)", "Feature names from", "Show log2 values",
                 # a precursor report, and the choice of quantity (#33)
                 "one row per precursor and run", "<code>R.FileName</code>", "<strong>Quantity</strong>",
                 sprintf("the limit is %s MB", upload_limits()$table_mb),
                 # the values are not normalized by the app: that is chosen in Spectronaut
                 "does not normalize the values", "cross-run normalization", "is your responsibility")) {
    expect_match(page, step, fixed = TRUE, label = step)
  }
})

test_that("the seven numbered sections open and close, start closed, and say in a line what they are about", {
  page <- as.character(help_page())
  sections <- regmatches(page, gregexpr("<details class=\"roiprot-section\">\\s*<summary>.*?</summary>", page, perl = TRUE))[[1]]
  expect_length(sections, 7)
  headings <- sub(".*<h2[^>]*>(.*?)</h2>.*", "\\1", sections)
  expect_identical(headings, c("1. The image", "2. The ROI file (GeoJSON)", "3. The QuPath project file", "4. The feature data", "5. Or: a SpatialData file",
    "6. Optional: feature metadata", "7. Global and phospho from the same ROIs"))
  expect_true(all(grepl("<span class=\"roiprot-section-gist\">[^<]+", sections)))
  # none starts open; every section is closed again before the next one
  expect_no_match(page, "<details[^>]* open", perl = TRUE)
  expect_identical(lengths(regmatches(page, gregexpr("</details>", page, fixed = TRUE))), 7L)
  # the overview at the top, What the app found and Size limits are not in one
  for (heading in c("Prepare your files", "What the app found", "Size limits")) {
    before <- substr(page, 1, regexpr(sprintf(">%s</h", heading), page, fixed = TRUE))
    expect_identical(
      lengths(regmatches(before, gregexpr("<details", before, fixed = TRUE))),
      lengths(regmatches(before, gregexpr("</details>", before, fixed = TRUE))),
      label = heading
    )
  }
})

test_that("the help page gives the app's limits", {
  page <- as.character(help_page())
  expect_no_match(page, "{{", fixed = TRUE)
  expect_match(page, "up to 100 million pixels (e.g. 10,000", fixed = TRUE)
  expect_match(page, "<td>100 million pixels and 300 MB</td>", fixed = TRUE)
  expect_match(page, "<td>1,100 MB</td>", fixed = TRUE)
  expect_match(page, "<td>1,024 MB</td>", fixed = TRUE)
  expect_match(page, "The limit is 1,024 MB", fixed = TRUE)

  changed <- as.character(help_page(utils::modifyList(upload_limits(), list(image_pixels = 50e6, table_mb = 1000))))
  expect_match(changed, "up to 50 million pixels", fixed = TRUE)
  expect_match(changed, "<td>1,000 MB</td>", fixed = TRUE)
})

test_that("the page shows the four QuPath screenshots, linked from www/help, and not the note about them", {
  page <- expect_no_warning(as.character(help_page()))
  files <- unique(unlist(regmatches(page, gregexpr("www/help/screenshot_[0-9]+\\.png", page))))
  expect_length(files, 4)
  expect_true(all(file.exists(app_sys("app", files))))
  expect_no_match(page, "unpublished", fixed = TRUE)
  expect_no_match(page, "SCREENSHOTS:", fixed = TRUE)
})

test_that("the help pages' checklists link to the upload fields, and Before you upload can be ticked", {
  # "You'll need": one link per upload field, in the sidebar's order
  guide <- as.character(guide_page())
  links <- regmatches(guide, gregexpr("<li><a href=\"#\" data-roiprot-upload=\"[a-z]+\"", guide))[[1]]
  expect_identical(sub(".*=\"([a-z]+)\"$", "\\1", links), c("image", "rois", "project", "table", "spatialdata", "metadata"))
  # "Not exported yet?": a link to the other help tab, which the back link can undo
  expect_match(guide, "<a href=\"#\" data-roiprot-tab=\"help\">How to prepare your files</a>", fixed = TRUE)
  expect_no_match(guide, "onclick", fixed = TRUE)
  # "Coming back later": "Save your work" once, "Continue saved work" in each of the three cards
  expect_match(guide, "<a href=\"#\" data-roiprot-upload=\"save\" title=\"Go to Save your work\"><strong>Save your work</strong></a>", fixed = TRUE)
  saved <- "<a href=\"#\" data-roiprot-upload=\"saved\" title=\"Go to its upload field\"><strong>Continue saved work</strong></a>"
  expect_identical(lengths(regmatches(guide, gregexpr(saved, guide, fixed = TRUE))), 3L)
  # each card's "Save this way" chooses its own option of "What to save", in the cards' order
  ways <- regmatches(guide, gregexpr("data-roiprot-upload=\"save\" data-roiprot-save-type=\"[a-z]+\">Save this way", guide))[[1]]
  expect_identical(sub(".*type=\"([a-z]+)\".*", "\\1", ways), unname(save_type_choices()))
  # each link has its place in the sidebar
  expect_setequal(
    unique(unlist(regmatches(guide, gregexpr("(?<=data-roiprot-upload=\")[a-z]+", guide, perl = TRUE)))),
    names(sidebar_field_ids())
  )

  # "Before you upload": QuPath files (five checkboxes) and a SpatialData file (five, in
  # section 5), each in its label, and each list with a link to its upload field
  help <- as.character(help_page())
  expect_identical(lengths(regmatches(help, gregexpr("<li><label><input type=\"checkbox\" autocomplete=\"off\">", help, fixed = TRUE))), 10L)
  expect_identical(lengths(regmatches(help, gregexpr("<ul class=\"roiprot-check roiprot-check-tick\">", help, fixed = TRUE))), 2L)
  expect_match(help, ">Before you upload QuPath files</h4>", fixed = TRUE)
  expect_match(help, ">Before you upload a SpatialData file</h4>", fixed = TRUE)
  expect_match(help, "<a href=\"#\" data-roiprot-upload=\"image\">Go to upload</a>", fixed = TRUE)
  expect_match(help, "<a href=\"#\" data-roiprot-upload=\"spatialdata\">Go to upload</a>", fixed = TRUE)
})

test_that("the How to use page has the steps, the tips and the three ways to save", {
  page <- as.character(guide_page())
  for (heading in c("How to use the app in 2 min", "Your files", "View", "Style", "Export", "Save your work",
                    "Good to know", "Zooming is just for looking", "Click an ROI", "The screen is not the file",
                    "Coming back later", "Settings only", "Everything", "Style only")) {
    expect_match(page, sprintf(">%s</h", heading), fixed = TRUE, label = heading)
  }
  # the limit is filled in, and the editing note stays in the file
  expect_no_match(page, "{{", fixed = TRUE)
  expect_match(page, "up to 1,100 MB", fixed = TRUE)
  expect_no_match(page, "Edit the words freely", fixed = TRUE)
  # the names it uses are the ones on the screen
  expect_match(page, "Crop to this view", fixed = TRUE)
  expect_match(page, "Continue saved work", fixed = TRUE)
  expect_match(page, "Screen image size", fixed = TRUE)
  expect_match(page, "see its ID and value", fixed = TRUE)
})

test_that("the Home page says what the app does, has a link to start and the links to the help tabs", {
  page <- as.character(home_page())
  for (heading in c("ROI Protein Browser", "How it works", "Draw your ROIs in QuPath", "Measure them anywhere",
                    "Explore and make figures")) {
    expect_match(page, sprintf(">%s</h", heading), fixed = TRUE, label = heading)
  }
  expect_no_match(page, "{{", fixed = TRUE)
  expect_no_match(page, "Edit the words freely", fixed = TRUE)
  # "Start with your own files" goes to the image's upload field, which the sidebar has
  expect_match(page, "data-roiprot-upload=\"image\">Start with your own files</a>", fixed = TRUE)
  expect_true("image" %in% names(sidebar_field_ids()))
  # the two help tabs, by the names of their sidebar links
  expect_match(page, sprintf("data-roiprot-tab=\"guide\">%s</a>", text_guide_link()), fixed = TRUE)
  expect_match(page, sprintf("data-roiprot-tab=\"help\">%s</a>", text_help_link()), fixed = TRUE)
  # without demo data, no demo button (#32)
  expect_no_match(page, "demo", ignore.case = TRUE)
  # nothing is kept on the server
  expect_match(page, "Nothing is stored on the server", fixed = TRUE)
  # the citation, with all the authors and the preprint's DOI, opening in a new tab
  expect_match(page, "Citation:<br>", fixed = TRUE)
  expect_match(page, "Ribeiro de Souza B, Gomez-Cardona E, Nazri J, Aletaha M, Ghaffari-Nazari H, Ghavami M, Lim CJ, Reid GSD, Lange PF.", fixed = TRUE)
  expect_match(page, "<a href=\"https://doi.org/10.64898/2026.12.12.773555\" target=\"_blank\" rel=\"noopener\">", fixed = TRUE)
  # who made it, last, with a link to the lab in a new tab
  expect_match(page, "Developed by the <a href=\"https://langelab.med.ubc.ca/\" target=\"_blank\" rel=\"noopener\">Lange Lab</a> at the University of British Columbia.", fixed = TRUE)
})

test_that("with demo data, Home has the demo button, its note and See a finished figure", {
  demo <- list(saved = list(path = "x.zip", name = "x.zip"), note = "The values are <made up> & real.")
  page <- as.character(home_page(demo = demo))
  expect_no_match(page, "{{", fixed = TRUE)
  # next to "Start with your own files"
  expect_match(
    page,
    "Start with your own files</a>\\s*<a href=\"#\" class=\"btn roiprot-button roiprot-button-outline\" data-roiprot-demo=\"files\">Try it with demo data</a>\\s*</div>",
    perl = TRUE
  )
  # the note, as text, after "Demo data." (as next to the figure)
  expect_match(page, "<p class=\"roiprot-home-demo\">Demo data. The values are &lt;made up&gt; &amp; real. <a href=\"#\" data-roiprot-demo=\"saved\">See a finished figure</a></p>", fixed = TRUE)

  # no saved work: no link; no note either: no line
  page <- as.character(home_page(demo = list(note = "Made up.")))
  expect_match(page, "data-roiprot-demo=\"files\"", fixed = TRUE)
  expect_no_match(page, "data-roiprot-demo=\"saved\"", fixed = TRUE)
  page <- as.character(home_page(demo = list()))
  expect_match(page, "data-roiprot-demo=\"files\"", fixed = TRUE)
  expect_no_match(page, "roiprot-home-demo", fixed = TRUE)
})

test_that("the help pages explain global and phospho in one feature data file, and the marker (#39)", {
  help <- as.character(help_page())
  section <- regmatches(help, regexpr("(?s)<h2[^>]*>7\\. Global and phospho.*?</details>", help, perl = TRUE))
  expect_length(section, 1)
  for (text in c(
    # the three columns, and how the normalized one is made
    "<code>Vim</code>", "<code>Vim_S72</code>", "<code>Vim_S72_norm</code>",
    "log2(site) - log2(protein)",
    # the ROI names
    "Rename the samples of both tables to the QuPath ROI names",
    # the marker in the app
    "Second feature</strong>"
  )) {
    expect_match(section, text, fixed = TRUE, label = text)
  }
  expect_match(help, "Global and phospho data from the same ROIs? Use one feature data file for both (see <a href=\"#\" data-roiprot-section=\"second-feature\">section 7</a>).", fixed = TRUE)
  # How to use: the marker, in one line under Style, with the link to section 7
  guide <- as.character(guide_page())
  style <- regmatches(guide, regexpr("(?s)<h3>Style</h3>.*?</p>", guide, perl = TRUE))
  expect_match(style, "<strong>Second feature</strong>", fixed = TRUE)
  expect_match(style, "data-roiprot-tab=\"help\"", fixed = TRUE)
  expect_match(style, "section 7", fixed = TRUE)
})

test_that("How to use links to sections 6 and 7 of Prepare your files, each with the id of its heading", {
  guide <- as.character(guide_page())
  help <- as.character(help_page())
  links <- regmatches(guide, gregexpr("<a href=\"#\" data-roiprot-tab=\"help\" data-roiprot-section=\"[a-z-]+\">[^<]+</a>", guide))[[1]]
  expect_identical(sub(".*data-roiprot-section=\"([a-z-]+)\".*", "\\1", links), c("feature-metadata", "second-feature"))
  expect_identical(sub(".*>([^<]+)</a>$", "\\1", links),
                   c("section 6 of How to prepare your files", "section 7 of How to prepare your files"))
  # each id is on the heading of a numbered section, the one the link names
  expect_match(help, "<summary><h2 id=\"feature-metadata\">6. Optional: feature metadata</h2>", fixed = TRUE)
  expect_match(help, "<summary><h2 id=\"second-feature\">7. Global and phospho from the same ROIs</h2>", fixed = TRUE)
})

test_that("Prepare your files links its own sections 4 to 7 where it names them, and every such link has its section", {
  help <- as.character(help_page())
  guide <- as.character(guide_page())
  # on the page itself: "section N", with no tab
  links <- regmatches(help, gregexpr("<a href=\"#\" data-roiprot-section=\"[a-z-]+\">section [0-9]</a>", help))[[1]]
  expect_identical(sub(".*\">(section [0-9])</a>$", "\\1", links),
                   c("section 5", "section 6", "section 7", "section 4", "section 5"))
  expect_no_match(help, "data-roiprot-tab=\"help\"", fixed = TRUE)
  # no "section N" left as plain text, outside a link
  expect_no_match(gsub("<a [^>]*>section [0-9]</a>", "", help), "section [0-9]")
  # every link, on both pages, names a numbered section's heading, and the right one
  ids <- regmatches(help, gregexpr("<summary><h2 id=\"[a-z-]+\">[0-9]", help))[[1]]
  numbers <- stats::setNames(sub(".*>([0-9])$", "\\1", ids), sub(".*id=\"([a-z-]+)\".*", "\\1", ids))
  expect_identical(numbers, c("feature-data" = "4", spatialdata = "5", "feature-metadata" = "6", "second-feature" = "7"))
  every <- regmatches(paste(help, guide), gregexpr("data-roiprot-section=\"[a-z-]+\"[^>]*>[^<]*section [0-9]", paste(help, guide)))[[1]]
  expect_length(every, 7)
  expect_identical(unname(numbers[sub(".*section=\"([a-z-]+)\".*", "\\1", every)]), sub(".*section ([0-9])$", "\\1", every))
})

test_that("the help pages explain the feature metadata, with limma, and give its limit (#21)", {
  help <- as.character(help_page())
  expect_match(help, "number = Inf", fixed = TRUE)
  expect_match(help, "col.names = NA", fixed = TRUE)
  expect_match(help, "further from 0 than", fixed = TRUE)
  # the limma example is one comparison of two groups, and says so; another
  # design numbers its coefficients differently, so the guide is linked
  expect_match(help, "The example below is <strong>two groups</strong>", fixed = TRUE)
  expect_match(help, "topTable(fit, coef = 2, number = Inf)", fixed = TRUE)
  expect_match(help, "<strong>Another design?</strong>", fixed = TRUE)
  expect_match(help, "vignettes/limma/inst/doc/usersguide.pdf", fixed = TRUE)
  expect_match(help, sprintf("Feature metadata</td>
<td>%s MB", upload_limits()$metadata_mb), fixed = TRUE)
  expect_no_match(help, "{{", fixed = TRUE)
  guide <- as.character(guide_page())
  expect_match(guide, "data-roiprot-upload=\"metadata\"", fixed = TRUE)
  expect_match(guide, "Only the significant proteins", fixed = TRUE)
  # "You'll need" has an optional line for it, the last
  need <- regmatches(guide, regexpr("(?s)<ul class=\"roiprot-check\">.*?</ul>", guide, perl = TRUE))
  expect_length(need, 1)
  expect_match(need, "data-roiprot-upload=\"metadata\" title=\"Go to its upload field\">Optional: feature metadata", fixed = TRUE)
  # step 2 of 6 is "Filter features", in the steps, in the drawing and in the app
  steps <- regmatches(guide, gregexpr("(?<=<h3>)[^<]+", guide, perl = TRUE))[[1]][1:6]
  expect_identical(trimws(steps), c("Your files", "Filter features", "View", "Style", "Export", "Save your work"))
  expect_match(guide, "<span class=\"roiprot-guide-num\">2</span>Filter features", fixed = TRUE)
  expect_identical(text_feature_table_title(), "Filter features")
})

test_that("a link to another site on a help page opens in a new tab (no issue)", {
  # leaving the app's tab loses the session and its work (the browser even
  # warns, see unsaved_work.js), so a link out of the app opens beside it
  pages <- list(help = help_page(), guide = guide_page(), home = home_page())
  for (name in names(pages)) {
    html <- as.character(pages[[name]])
    out <- regmatches(html, gregexpr("<a [^>]*href=\"https?:[^>]*>", html, perl = TRUE))[[1]]
    for (link in out) expect_match(link, "target=\"_blank\"", fixed = TRUE, label = paste(name, link))
  }
  # the two links out of the app, both on "Prepare your files"
  help <- as.character(pages$help)
  expect_match(help, "<a href=\"https://spatialdata.scverse.org\" target=\"_blank\" rel=\"noopener\">", fixed = TRUE)
  expect_match(help, "usersguide.pdf\" target=\"_blank\" rel=\"noopener\">", fixed = TRUE)
})

test_that("How to use says where the legend's size is set (#44)", {
  guide <- as.character(guide_page())
  style <- regmatches(guide, regexpr("(?s)<h3>Style</h3>.*?</p>", guide, perl = TRUE))
  expect_match(style, "legend, scale bar, text", fixed = TRUE)
  expect_false(grepl("narrow column", style, fixed = TRUE))
  expect_false(grepl("Legend and scale bar", guide, fixed = TRUE))
})

test_that("the help pages use the app's words, and say exactly how a sample finds its ROI (no issue)", {
  help <- as.character(help_page())
  # how a Spectronaut sample finds its ROI: the rule of table_id_match(), and
  # its box beside Option B (not beside Option A, where IDs match exactly)
  for (text in c("with <code>_</code>, <code>-</code>, <code>.</code> or a space on each side", "upper and lower case don",
                 "Use one ROI name per sample", "Samples that match no ROI are listed",
                 "<code>[1] run_tumor_1_slot3.d.PG.Quantity</code> → <code>run_tumor_1_slot3</code>",
                 "no separator before it", "two ROI names: matches neither")) {
    expect_match(help, text, fixed = TRUE, label = text)
  }
  option_a <- regmatches(help, regexpr("(?s)>Option A: your own table</h3>.*?</div>", help, perl = TRUE))
  expect_no_match(option_a, "roiprot-aside", fixed = TRUE)
  option_b <- regmatches(help, regexpr("(?s)>Option B: a Spectronaut report</h3>.*?</aside>", help, perl = TRUE))
  expect_match(option_b, "ROI <code>tumor_1</code>: which samples match?", fixed = TRUE)
  # the QuPath checklist is beside "What the app found", not "Size limits"
  found <- regmatches(help, regexpr("(?s)>What the app found</h2>.*?</aside>", help, perl = TRUE))
  expect_match(found, ">Before you upload QuPath files</h4>", fixed = TRUE)
  # the button's name, and the image's
  expect_no_match(help, "batch list", fixed = TRUE)
  expect_match(text_no_scale_bar(), "pixel size of the full-size image", fixed = TRUE)
})
