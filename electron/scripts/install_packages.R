# install_packages.R
# Shared cross-platform package installer using Posit Package Manager snapshots.
# Called by the build-electron-{linux,mac,windows} CI workflows and by the
# dev get_r_*.{sh,ps1} scripts.
#
# Usage:  Rscript install_packages.R [library_path]
#   library_path  -- where to install packages (defaults to R's default .libPaths()[1])
#
# ShinyGO is not an R package (no DESCRIPTION), so the packages are listed
# below. Keep the list in sync with the library() calls in global.R and the
# pkg:: calls in R/. Dependencies are resolved automatically.

# ==================== Configuration ====================
# CRAN and Bioconductor have separate snapshot calendars on PPM.
# Bioc 3.21 (for R 4.5.x) last available snapshot: 2025-10-17.
# CRAN snapshots are available through the current date.
CRAN_SNAPSHOT_DATE <- "2026-03-31"
BIOC_SNAPSHOT_DATE <- "2025-10-17"
BIOC_VERSION <- "3.21" # Bioconductor version for R 4.5.x

# ==================== Library path ====================
args <- commandArgs(trailingOnly = TRUE)
if (length(args) >= 1 && nzchar(args[1])) {
  lib <- args[1]
  if (!dir.exists(lib)) dir.create(lib, recursive = TRUE)
  .libPaths(c(lib, .libPaths()))
  cat("Installing to library:", lib, "\n")
} else {
  lib <- .libPaths()[1]
  cat("Installing to default library:", lib, "\n")
}

# ==================== Set up PPM repos ====================
cran_url <- paste0("https://packagemanager.posit.co/cran/", CRAN_SNAPSHOT_DATE)

# On Linux, use the __linux__ URL variant for prebuilt binaries
if (.Platform$OS.type == "unix" && Sys.info()["sysname"] == "Linux") {
  codename <- tryCatch(
    trimws(system("lsb_release -cs", intern = TRUE)),
    error = function(e) "noble"
  )
  cran_url <- paste0(
    "https://packagemanager.posit.co/cran/__linux__/", codename, "/",
    CRAN_SNAPSHOT_DATE
  )
}

bioc_url <- paste0(
  "https://packagemanager.posit.co/bioconductor/", BIOC_SNAPSHOT_DATE
)

options(
  repos = c(CRAN = cran_url),
  BioC_mirror = bioc_url,
  BIOCONDUCTOR_CONFIG_FILE = paste0(bioc_url, "/config.yaml"),
  timeout = 300,
  warn = 1
)
Sys.setenv("R_BIOC_VERSION" = BIOC_VERSION)

cat("CRAN repo :", cran_url, "\n")
cat("BioC mirror:", bioc_url, "\n")
cat("BioC version:", BIOC_VERSION, "\n\n")

# ==================== Install bootstrapping packages ====================
if (!requireNamespace("BiocManager", quietly = TRUE)) {
  install.packages("BiocManager", lib = lib)
}
if (!requireNamespace("pak", quietly = TRUE)) {
  install.packages("pak", lib = lib)
}

# ==================== Install ShinyGO's packages ====================
# Deliberately not installed: pathview and Rgraphviz (R/utils_kegg_pathview.R
# carries its own copy of the pathview code), org.*.eg.db annotation packages
# (optional: KEGG node labels fall back to Entrez IDs), and reactable/reshape2
# (listed in the web server's install_packages.R but unused).
shinygo_pkgs <- c(
  # CRAN
  "shiny", "shinyBS", "shinybusy", "ggplot2", "plotly", "gridExtra", "ggpubr",
  "visNetwork", "igraph", "dendextend", "dplyr", "DT", "RSQLite", "DBI", "png",
  "tippy",
  # used only by the desktop's species download (ensure_species_db() in
  # R/app_data.R): disk-space check and unpacking. curl comes in as a dependency.
  "ps", "R.utils",
  # desktop login only: checks the token from the app (R/auth_helpers.R)
  "jose",
  # Bioconductor
  "KEGGREST", "KEGGgraph", "AnnotationDbi", "STRINGdb"
)
# Windows: Posit Package Manager has no Windows builds of Bioconductor
# packages, so pak would compile every one from source. STRINGdb's compile
# fails silently on Windows ("lazy loading failed", no message), and the
# compiled ones (Biostrings, IRanges, S4Vectors, XVector) need Rtools.
# Bioconductor's own Windows builds have the same versions: 3.21 is a closed
# release, so they stay pinned. Installing them first means pak skips them.
# type = "both" lets GenomeInfoDbData, a data-only package with nothing to
# compile, install from source. CRAN dependencies still come from the
# pinned Posit snapshot. See docs/DESKTOP_APP.md, "Windows: Bioconductor
# packages".
if (.Platform$OS.type == "windows") {
  bioc_win <- "https://bioconductor.org/packages/3.21"
  cat("Windows: installing Bioconductor packages as binaries from", bioc_win, "...\n\n")
  install.packages(
    c("KEGGREST", "KEGGgraph", "AnnotationDbi", "STRINGdb"),
    lib = lib, type = "both",
    repos = c(paste0(bioc_win, c("/bioc", "/data/annotation")), CRAN = cran_url)
  )
}

cat("Installing ShinyGO packages ...\n\n")
pak::pkg_install(shinygo_pkgs, lib = lib, upgrade = FALSE)

# ==================== Summary ====================
installed <- list.dirs(lib, recursive = FALSE, full.names = FALSE)
cat("\n", length(installed), "packages installed in", lib, "\n")
