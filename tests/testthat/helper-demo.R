# Helpers for the demo data tests (#32). Everything uses the made-up files.

# A demo folder in a temporary folder, removed when the calling test ends:
# the four made-up files, an "Everything" zip of them (unless `saved` is
# FALSE) and a demo.txt naming them, with `note` (none when NULL).
# `lines` replaces demo.txt's text.
local_demo_folder <- function(saved = TRUE, note = "The values are made up.", lines = NULL, env = parent.frame()) {
  folder <- withr::local_tempdir("roiprot-demo-", .local_envir = env)
  files <- c(image = "image.png", rois = "rois.geojson", project = "project.qpproj", table = "features.csv")
  file.copy(test_path("fixtures", files), folder)
  if (saved) {
    write_saved_work(
      fixture_saved_work("everything"), file.path(folder, "work-example.zip"),
      data_files = fixture_data_files(), image_format = "png"
    )
  }
  if (is.null(lines)) {
    lines <- c(
      "# made-up demo data", "",
      paste0(names(files), ": ", files),
      if (saved) "saved: work-example.zip",
      if (!is.null(note)) paste("note:", note)
    )
  }
  writeLines(lines, file.path(folder, "demo.txt"))
  folder
}
