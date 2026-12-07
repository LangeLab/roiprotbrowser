# =============================================================================
# Makes the SIMULATED feature metadata of the demo data (#21):
# local-data/demo_data/demo_feature_metadata.csv, one row per protein.
# A hot vs cold comparison (the ROIs split at the median T cell density in the
# demo GeoJSON: hot above it, cold below) on the demo Spectronaut report's
# simulated values, so the app's filter has p-values to use. Not for publication: the values are simulated.
#
# Run from the package folder:  source("dev/make_demo_feature_metadata.R")
# or:  Rscript dev/make_demo_feature_metadata.R [demo_data folder]
# Packages: jsonlite (and base R's stats)
# =============================================================================

args <- commandArgs(trailingOnly = TRUE)
dir <- if (length(args) >= 1) args[1] else "local-data/demo_data"
# T cell density per ROI, from the GeoJSON measurements
g <- jsonlite::fromJSON(file.path(dir, "demo_rois.geojson"), simplifyVector = FALSE)
dens <- unlist(lapply(g$features, function(f) {
  p <- f$properties
  m <- p$measurements[["T cell density in ring 100um per 10000um2"]]
  if (is.null(p$name) || is.null(m)) return(NULL)
  stats::setNames(m, p$name)
}))

# The demo Spectronaut protein report
r <- utils::read.delim(file.path(dir, "demo_spectronaut_protein_report.tsv"),
  check.names = FALSE, na.strings = c("NaN", "Filtered", ""), quote = "")
qcols <- grep("\\.PG\\.Quantity$", names(r), value = TRUE)
sample_names <- sub("\\.PG\\.Quantity$", "", sub("^\\[\\d+\\] ", "", qcols))
sample_names <- sub("\\.d$", "", sample_names)

# Link each sample to its ROI: the ROI name as a whole piece of the sample name
roi_of <- vapply(sample_names, function(s) {
  hits <- names(dens)[vapply(names(dens), function(id)
    grepl(paste0("(?<![A-Za-z0-9])", id, "(?![A-Za-z0-9])"), s, perl = TRUE, ignore.case = TRUE),
    logical(1))]
  if (length(hits) == 1) hits else NA_character_
}, character(1))
keep <- !is.na(roi_of)
qcols <- qcols[keep]
roi_of <- roi_of[keep]
d <- dens[roi_of]
high <- d > stats::median(d)
cat("Samples linked to an ROI:", length(qcols), "| hot:", sum(high), "cold:", sum(!high), "\n")

x <- as.matrix(r[, qcols])
storage.mode(x) <- "double"
x[!is.finite(x) | x <= 0] <- NA
lx <- log2(x)

res <- t(apply(lx, 1, function(v) {
  a <- v[high]; b <- v[!high]
  a <- a[!is.na(a)]; b <- b[!is.na(b)]
  if (length(a) < 3 || length(b) < 3) return(c(NA, NA))
  c(mean(a) - mean(b), tryCatch(stats::t.test(a, b)$p.value, error = function(e) NA))
}))
first <- function(s) sub(";.*$", "", s)
out <- data.frame(
  Gene = first(r$PG.Genes),
  `Protein group` = r$PG.ProteinGroups,
  `log2 fold change (hot vs cold)` = signif(res[, 1], 4),
  `p-value` = signif(res[, 2], 4),
  check.names = FALSE
)
out <- out[!is.na(out$`p-value`), ]
# On purpose, so the demo has more than one protein to filter by: the two
# proteins after Ptprc get a simulated smaller p-value, which puts three
# below 0.05 adjusted (BH is computed from these, so the table stays
# consistent with its own p-values)
more <- order(out$`p-value`)[2:3]
out$`p-value`[more] <- c(1.5e-05, 2.5e-05)
out$`adjusted p-value (BH)` <- signif(stats::p.adjust(out$`p-value`, "BH"), 4)
out$Direction <- ifelse(out$`log2 fold change (hot vs cold)` > 0,
  "Up in hot", "Down in hot")
out$Gene[is.na(out$Gene) | out$Gene == ""] <- first(out$`Protein group`[is.na(out$Gene) | out$Gene == ""])

# On purpose, for the app's checks: one gene in lower case, and rows that match no feature
set.seed(21)
i <- sample(which(out$`p-value` < 0.05), 1)
out$Gene[i] <- tolower(out$Gene[i])
extra <- data.frame(
  Gene = c("Notaprot1", "Notaprot2", "Madeup3"),
  `Protein group` = c("X0X000", "X0X001", "X0X002"),
  `log2 fold change (hot vs cold)` = c(1.2, -0.8, 2.1),
  `p-value` = c(0.003, 0.04, 0.0004),
  `adjusted p-value (BH)` = c(0.5, 0.9, 0.2),
  Direction = c("Up in hot", "Down in hot", "Up in hot"),
  check.names = FALSE
)
out <- rbind(out, extra)
out <- out[order(out$`p-value`), ]

f <- file.path(dir, "demo_feature_metadata.csv")
utils::write.csv(out, f, row.names = FALSE, na = "")
cat("Rows:", nrow(out), "| of", nrow(r), "proteins | p < 0.05:", sum(out$`p-value` < 0.05),
  "| adjusted p < 0.05:", sum(out$`adjusted p-value (BH)` < 0.05), "\n")
cat("Lower-case gene:", out$Gene[out$Gene == tolower(out$Gene) & !out$Gene %in% extra$Gene][1], "\n")
cat("Written:", f, "\n")
