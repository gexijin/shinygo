# bootstrap.R — Electron bootstrap for the ShinyGO Shiny app
#
# Launched by main.js via: Rscript --vanilla bootstrap.R
# All configuration is passed via environment variables set by main.js.
# This file is shipped read-only inside the app package.

data_dir <- Sys.getenv("IDEP_DATA_DIR", unset = getwd())
app_dir  <- Sys.getenv("IDEP_APP_DIR",  unset = ".")
lib_dir  <- Sys.getenv("R_LIBS_USER",   unset = file.path(Sys.getenv("R_HOME", "."), "library"))
host     <- Sys.getenv("IDEP_HOST", unset = "127.0.0.1")
port     <- as.integer(Sys.getenv("IDEP_PORT", unset = "7777"))
# Which demo/species database this build uses. Set once as DATA_VERSION in
# main.js and passed in as IDEP_DATA_VER; change it THERE, not here. The
# fallback below only applies when this script is run by hand outside Electron.
demo_ver <- Sys.getenv("IDEP_DATA_VER", unset = "data115")

# Phase 2d/2e: HMAC secret for the Electron → Shiny handshake.
# Empty when launched outside Electron OR in dev mode (IDEP_APP=dev).
# Stored as an R option for the token check in R/auth_helpers.R, which only
# runs when it is set (login on). See docs/DESKTOP_APP.md.
shiny_hmac_secret <- Sys.getenv("SHINY_HMAC_SECRET", unset = "")
options(idep.shiny_hmac_secret = shiny_hmac_secret)
if (nzchar(shiny_hmac_secret)) {
  message("[bootstrap] SHINY_HMAC_SECRET received; auth handshake enabled.")
} else {
  message("[bootstrap] SHINY_HMAC_SECRET not set; running without auth (dev mode).")
}

# Tells ShinyGO it runs on the desktop, which turns on downloading each
# species' database on first use (ensure_species_db() in R/app_data.R).
Sys.setenv(SHINYGO_DESKTOP = "1")

.libPaths(unique(c(normalizePath(lib_dir, winslash = "/", mustWork = FALSE), .libPaths())))
options(shiny.launch.browser = FALSE)

# ------------------------------------------------------------------------------
# Database: make sure <data_dir>/<demo_ver>/demo/orgInfo.db exists before the
# app starts. ShinyGO looks for it under IDEP_DATABASE (= data_dir). If it is
# missing, ShinyGO's own fallback downloads it into the working directory,
# which runApp() sets to the app folder, read-only once installed. So it is
# downloaded here instead, once, on first launch (about 38 MB).
# ------------------------------------------------------------------------------
org_info_db <- file.path(data_dir, demo_ver, "demo", "orgInfo.db")
if (!file.exists(org_info_db)) {
  demo_url <- paste0(
    "http://bioinformatics.sdstate.edu/data/", demo_ver, "/", demo_ver, ".tar.gz"
  )
  tar_file <- file.path(data_dir, paste0(demo_ver, ".tar.gz"))
  message("[bootstrap] First launch: downloading ", demo_url)
  options(timeout = 600)
  status <- try(utils::download.file(demo_url, tar_file, mode = "wb", quiet = TRUE))
  if (identical(status, 0L)) {
    utils::untar(tar_file, exdir = data_dir)
  }
  unlink(tar_file)
  if (!file.exists(org_info_db)) {
    # ShinyGO will then try its own download and show the error in the app.
    message("[bootstrap] Database download failed; see the lines above.")
  }
} else {
  message("[bootstrap] Database found: ", org_info_db)
}

# log
logfile <- file.path(data_dir, "electron_r.log")
try({
  zz <- file(logfile, open = "a+", encoding = "UTF-8")
  sink(zz, type = "output", split = TRUE)
  sink(zz, type = "message", split = TRUE)
}, silent = TRUE)

# inform Electron about port
writeLines(as.character(port), file.path(data_dir, "idep_port.txt"))

setwd(data_dir)
ok <- TRUE
startup_t0 <- Sys.time()

# ShinyGO is a plain app folder (global.R, ui.R, server.R, R/), not a
# package: scripts/stage_app.js copies it to IDEP_APP_DIR. runApp() on the
# folder works like the web server: global.R first, then R/, ui.R, server.R.
# The working directory stays data_dir, so R/app_data.R finds (or downloads)
# the database there through IDEP_DATABASE.
tryCatch({
  if (!file.exists(file.path(app_dir, "ui.R"))) {
    stop("ShinyGO app not found in IDEP_APP_DIR: ", normalizePath(app_dir, mustWork = FALSE))
  }
  message("[bootstrap] App dir: ", normalizePath(app_dir))

  shiny_t0 <- Sys.time()
  shiny::runApp(app_dir, host = host, port = port, launch.browser = FALSE)
  shiny_t1 <- Sys.time()
  message("[bootstrap] shiny::runApp() returned after ",
          round(as.numeric(difftime(shiny_t1, shiny_t0, units = "secs")), 2), " s")
}, error = function(e) {
  ok <<- FALSE
  cat("FATAL:", conditionMessage(e), "\n")
}, finally = {
  startup_t1 <- Sys.time()
  message("[bootstrap] Total R-side startup time: ",
          round(as.numeric(difftime(startup_t1, startup_t0, units = "secs")), 2), " s")
  try({ sink(type = "message"); sink(type = "output") }, silent = TRUE)
})

quit(status = if (ok) 0L else 1L, save = "no")
