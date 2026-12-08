# Installs the packages in Imports (and their dependencies) at the versions
# in renv.lock. The development packages in renv.lock (devtools, shinytest2,
# covr, ...) are not installed. Run by the Dockerfile.

imports <- read.dcf("DESCRIPTION", fields = "Imports")[[1]]
pkgs <- trimws(sub("\\(.*", "", strsplit(imports, ",")[[1]]))
pkgs <- pkgs[nzchar(pkgs)]
# grDevices, grid and tools come with R
pkgs <- setdiff(pkgs, rownames(installed.packages(priority = "base")))
# for Rarr (Bioconductor)
pkgs <- c(pkgs, "BiocManager")

install.packages("renv")
renv::restore(
  lockfile = "renv.lock",
  packages = pkgs,
  library = .libPaths()[1],
  prompt = FALSE
)

missing <- setdiff(pkgs, rownames(installed.packages()))
if (length(missing) > 0) {
  stop("Not installed: ", paste(missing, collapse = ", "))
}
