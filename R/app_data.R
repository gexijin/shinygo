# App startup data
#
# Find the database folder, open the species table, and load the data every
# session shares. It is loaded once, by the first session, and kept in .app.
#
#   load_app_data()           fill .app; call first thing in the server
#   connect_convert_db()      open orgInfo.db (download the demo data if missing)
#   connect_convert_db_org()  open one species' database
#   ensure_species_db()       desktop only: download a species' database on first use
#   db_file_ok(), db_download_bytes(), sqlite_bytes()   helpers for it
#
# What .app holds:
#   datapath, org_info_file, db_ver, db_url   where the database lives
#   convert        open connection to orgInfo.db
#   orgInfo        the species table, common species first, STRING-db last
#   speciesChoice  species menu: "Best matching species", then common species
#   gmtFiles       path of each species' database file
#   keggSpeciesID  Ensembl dataset -> KEGG species code
#   quotes         quotes shown in the progress messages
# ----------------------------------------------------------------------------


# Shared by every session and treated as read-only once filled.
.app <- new.env()


# Fill .app. Does nothing if it is already filled, so every session can call
# it and only the first one queries the database.
load_app_data <- function() {
  if (!is.null(.app$orgInfo)) {
    return(invisible(.app))
  }

  # Database location: IDEP_DATABASE if set, otherwise two folders up, and as a
  # last resort ./data115/ (where connect_convert_db() downloads the demo data).
  .app$db_ver <- "data115"
  .app$db_url <- "http://bioinformatics.sdstate.edu/data/"

  datapath <- Sys.getenv("IDEP_DATABASE")[1]
  if (nchar(datapath) == 0) {
    datapath <- paste0("../../data/")
  }
  datapath <- paste0(datapath, "/", .app$db_ver, "/")
  org_info_file <- paste0(datapath, "demo/orgInfo.db")
  if (!file.exists(org_info_file)) {
    datapath <- paste0("./", .app$db_ver, "/")
    org_info_file <- paste0(datapath, "demo/orgInfo.db")
  }
  .app$datapath <- datapath
  .app$org_info_file <- org_info_file

  .app$convert <- connect_convert_db()

  # Species table: alphabetical, then the common species first, with STRING-db
  # genomes last.
  orgInfo <- dbGetQuery(.app$convert, paste("select distinct * from orgInfo "))
  orgInfo <- orgInfo[order(orgInfo$name), ]

  top_choices <- c(
    "Human",
    "Mouse",
    "Drosophila melanogaster",
    "Zebrafish",
    "Caenorhabditis elegans",
    "Arabidopsis thaliana",
    "Saccharomyces cerevisiae",
    "Escherichia coli",
    "Rat",
    "Cow",
    "Pig",
    "Chicken",
    "Macaque",
    "Dog",
    "Zea mays",
    "Glycine max",
    "Oryza sativa Indica Group",
    "Oryza sativa Japonica Group",
    "Vitis vinifera"
  )

  ix <- match(orgInfo$name2, top_choices)
  orgInfo <- orgInfo[order(ix), ]
  orgInfo <- orgInfo[order(orgInfo$group == paste0("STRINGv", STRING_DB_VERSION)), ]
  .app$orgInfo <- orgInfo

  # Species menu: "Best matching species" first, then the common species in a
  # fixed order. move2() moves element i to second place, so the species
  # below end up in reverse order: Human, Mouse, Rat, ...
  speciesChoice <- setNames(as.list(orgInfo$id), orgInfo$name2)
  speciesChoice <- append(setNames("BestMatch", "Best matching species"), speciesChoice)
  move2 <- function(i) c(speciesChoice[1], speciesChoice[i], speciesChoice[-c(1, i)])
  i <- which(names(speciesChoice) == "Vitis vinifera")
  speciesChoice <- move2(i)
  i <- which(names(speciesChoice) == "Oryza sativa Japonica Group")
  speciesChoice <- move2(i)
  i <- which(names(speciesChoice) == "Oryza sativa Indica Group")
  speciesChoice <- move2(i)
  i <- which(names(speciesChoice) == "Glycine max")
  speciesChoice <- move2(i)
  i <- which(names(speciesChoice) == "Zea mays")
  speciesChoice <- move2(i)
  i <- which(names(speciesChoice) == "Arabidopsis thaliana")
  speciesChoice <- move2(i)
  i <- which(names(speciesChoice) == "Saccharomyces cerevisiae")
  speciesChoice <- move2(i)
  i <- which(names(speciesChoice) == "Caenorhabditis elegans")
  speciesChoice <- move2(i)
  i <- which(names(speciesChoice) == "Drosophila melanogaster")
  speciesChoice <- move2(i)
  i <- which(names(speciesChoice) == "Dog")
  speciesChoice <- move2(i)
  i <- which(names(speciesChoice) == "Macaque")
  speciesChoice <- move2(i)
  i <- which(names(speciesChoice) == "Chicken")
  speciesChoice <- move2(i)
  i <- which(names(speciesChoice) == "Pig")
  speciesChoice <- move2(i)
  i <- which(names(speciesChoice) == "Zebrafish")
  speciesChoice <- move2(i)
  i <- which(names(speciesChoice) == "Cow")
  speciesChoice <- move2(i)
  i <- which(names(speciesChoice) == "Rat")
  speciesChoice <- move2(i)
  i <- which(names(speciesChoice) == "Mouse")
  speciesChoice <- move2(i)
  i <- which(names(speciesChoice) == "Human")
  speciesChoice <- move2(i)
  .app$speciesChoice <- speciesChoice

  quotes <- dbGetQuery(.app$convert, " select * from quotes")
  quotes$quotes <- gsub("\\\"", "", quotes$quotes) # remove the quotes \"
  .app$quotes <- paste0(quotes$quotes, " -- ", quotes$author)

  keggSpeciesID <- orgInfo[, c("ensembl_dataset", "name", "KEGG")]
  colnames(keggSpeciesID)[3] <- "kegg"
  .app$keggSpeciesID <- keggSpeciesID

  .app$gmtFiles <- paste(datapath, "/db/", orgInfo$file, sep = "")

  invisible(.app)
}


# Open orgInfo.db, the database with the species table, ID mapping across all
# species, and the quotes. If it isn't there, download and unpack the demo
# data (data115.tar.gz) into the current folder first.
connect_convert_db <- function(datapath = .app$datapath) {
  if (!file.exists(.app$org_info_file)) {
    withProgress(message = "Download demo data and species database", {
      incProgress(0.2)
      file_name <- paste0(.app$db_ver, ".tar.gz")
      options(timeout = 300)
      download.file(
        url = paste0(.app$db_url, .app$db_ver, "/", file_name),
        destfile = file_name,
        mode = "wb",
        quiet = FALSE
      )
      untar(file_name)
      file.remove(file_name) # delete the tar file to save storage
    })
  }

  return(DBI::dbConnect(
    drv = RSQLite::dbDriver("SQLite"),
    dbname = .app$org_info_file,
    flags = RSQLite::SQLITE_RO
  ))
}


# Open one species' database (gene info, ID mapping, pathways), read-only.
# Returns the connection, or a "try-error" if the file can't be opened.
connect_convert_db_org <- function(datapath = .app$datapath, select_org) {
  ix <- which(.app$orgInfo$id == select_org)
  ensure_species_db(ix) # desktop only; on failure the dbConnect below errors as before
  db_file <- .app$orgInfo[ix, "file"]
  return(try(
    DBI::dbConnect(
      drv = RSQLite::dbDriver("SQLite"),
      dbname = paste0(datapath, "db/", db_file),
      flags = RSQLite::SQLITE_RO
    )
  ))
}


# On-demand species databases (desktop app) ------------------------------------
#
# The desktop app ships only the demo data (orgInfo.db), whose db/ folder is
# empty, so each species' database is downloaded from db_url the first time
# it is used. Ported from iDEP Desktop (idep-enterprise: R/fct_database.R and
# the species-download observer in R/mod_01_load_data.R), safeguards and all.
#
# Only active when SHINYGO_DESKTOP is set (by electron/bootstrap.R). On the
# web server it returns at once, so an existing database file is never
# checked, deleted or replaced there.

# Make sure the database of species row ix (in .app$orgInfo, the same order as
# .app$gmtFiles) is present and complete, downloading it if not. Returns TRUE
# if the file is usable. Shows a spinner while downloading and a pop-up if
# there is not enough disk space or the download fails.
ensure_species_db <- function(ix) {
  if (!nzchar(Sys.getenv("SHINYGO_DESKTOP")) || length(ix) == 0) {
    return(TRUE)
  }
  ix <- ix[1]
  db_file <- .app$orgInfo[ix, "file"]
  if (is.na(db_file) || !nzchar(db_file)) {
    return(FALSE)
  }
  dbname <- file.path(.app$datapath, "db", db_file)
  if (db_file_ok(dbname)) {
    return(TRUE)
  }

  # A truncated .db left by an earlier cut-short download would otherwise be
  # reused forever; treat it as missing.
  unlink(dbname)
  dir.create(dirname(dbname), recursive = TRUE, showWarnings = FALSE)
  gz_file <- paste0(dbname, ".gz")
  gz_url <- paste0(.app$db_url, .app$db_ver, "/db/", db_file, ".gz")
  species_name <- .app$orgInfo[ix, "name2"]

  # Make sure the download and the unpacked file will both fit; running out
  # mid-unpack leaves a truncated, unusable database.
  need <- db_download_bytes(gz_url) + 500e6
  free <- tryCatch(
    as.numeric(ps::ps_disk_usage(dirname(dbname))$available),
    error = function(e) NA_real_
  )
  if (isTRUE(free < need)) { # either unknown -> allow the download
    showModal(modalDialog(
      title = "Not enough disk space",
      p(sprintf(
        paste(
          "The %s database needs %.1f GB of free disk space to",
          "download, but only %.1f GB is available."
        ),
        species_name, need / 1e9, free / 1e9
      )),
      p("Free up space, then restart ShinyGO and try again."),
      easyClose = TRUE
    ))
    return(FALSE)
  }

  shinybusy::show_modal_spinner(
    spin = "orbit",
    text = paste("Downloading database for", species_name, "(~5 minutes)"),
    color = "#000000"
  )
  on.exit(shinybusy::remove_modal_spinner(), add = TRUE)

  old_timeout <- options(timeout = 3000)
  on.exit(options(old_timeout), add = TRUE)
  # gunzip does not notice a truncated .gz, so check the result too.
  download_ok <- tryCatch({
    utils::download.file(url = gz_url, destfile = gz_file, mode = "wb", quiet = FALSE)
    R.utils::gunzip(gz_file, overwrite = TRUE, remove = TRUE)
    db_file_ok(dbname)
  }, error = function(e) FALSE)

  # Remove the spinner before showing the error: remove_modal_spinner()
  # closes whatever modal is open.
  shinybusy::remove_modal_spinner()

  if (!download_ok) {
    unlink(c(dbname, gz_file))
    showModal(modalDialog(
      title = "Species database download incomplete",
      tags$p(
        "The gene database for ", species_name,
        " did not download completely. The incomplete file was removed."
      ),
      tags$p("To try again:"),
      tags$ul(
        tags$li("Check your internet connection."),
        tags$li("Restart ShinyGO, or select another species and then this one again.")
      ),
      size = "m",
      easyClose = FALSE,
      footer = modalButton("OK")
    ))
  }
  download_ok
}


# Check that a SQLite database file is present and complete. A download that
# is cut short still gunzips "successfully" into a truncated .db, which then
# fails every query with "database disk image is malformed". Reads only the
# header, so it is cheap. TRUE if the file exists and is not truncated.
db_file_ok <- function(path) {
  tryCatch({
    if (!file.exists(path)) {
      return(FALSE)
    }
    header <- readBin(path, what = "raw", n = 100)
    if (length(header) < 100 ||
        !identical(rawToChar(header[1:15]), "SQLite format 3")) {
      return(FALSE)
    }
    be_int <- function(bytes) sum(as.numeric(bytes) * 256^(rev(seq_along(bytes)) - 1))
    page_size <- be_int(header[17:18])
    if (page_size == 1) {
      page_size <- 65536
    }
    page_count <- be_int(header[29:32])
    # The header page count is only trustworthy when the change counter
    # matches the version-valid-for number (SQLite file format, section 1.3.7).
    header_count_valid <- page_count > 0 &&
      identical(header[25:28], header[93:96])
    size <- file.size(path)
    if (header_count_valid) {
      size >= page_size * page_count
    } else {
      size > 0 && size %% page_size == 0
    }
  }, error = function(e) FALSE)
}


# Disk bytes needed to download and unpack a remote .db.gz. Fetches only the
# first 16 KB: Content-Range gives the .gz size, and the unpacked SQLite header
# gives the .db size. Both files are on disk at once while unpacking, so the
# two are added. NA if either size could not be read.
db_download_bytes <- function(gz_url, timeout = 15) {
  resp <- tryCatch(
    curl::curl_fetch_memory(
      gz_url,
      handle = curl::new_handle(range = "0-16383", timeout = timeout)
    ),
    error = function(e) NULL
  )
  if (is.null(resp) || resp$status_code != 206) {
    return(NA_real_)
  }
  # Content-Range looks like bytes 0-16383/TOTAL; keep TOTAL
  range <- curl::parse_headers_list(resp$headers)[["content-range"]]
  if (is.null(range)) {
    return(NA_real_)
  }
  suppressWarnings(as.numeric(sub(".*/", "", range))) +
    sqlite_bytes(resp$content)
}


# Unpacked SQLite size (page size x page count), read from the first 16 KB of
# its .gz (a raw vector). NA if it is not a readable header. For a .db already
# on disk, use db_file_ok() instead.
sqlite_bytes <- function(head) {
  con <- gzcon(rawConnection(head))
  on.exit(close(con))
  hdr <- tryCatch(readBin(con, "raw", 100), error = function(e) raw(0))
  if (length(hdr) < 100 ||
        !identical(hdr[1:15], charToRaw("SQLite format 3"))) {
    return(NA_real_)
  }
  # Bytes 16-17: page size, big-endian (1 means 65536)
  page_size <- as.numeric(hdr[17]) * 256 + as.numeric(hdr[18])
  if (page_size == 1) {
    page_size <- 65536
  }
  # Bytes 28-31: page count, big-endian. SQLite only trusts it when the
  # change counter (24-27) equals version-valid-for (92-95); else unknown.
  n_pages <- sum(as.numeric(hdr[29:32]) * 256^(3:0))
  valid <- identical(hdr[25:28], hdr[93:96]) && n_pages > 0
  if (valid) page_size * n_pages else NA_real_
}
