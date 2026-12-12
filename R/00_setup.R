required_pkgs <- c("tidytransit", "sf", "dplyr", "tidyr", "readr", "readxl", "hms", "Matrix")
missing_pkgs  <- required_pkgs[!vapply(required_pkgs, requireNamespace,
                                       logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop("Please install these packages first, then run again:\n  install.packages(c(",
       paste0('"', missing_pkgs, '"', collapse = ", "), "))", call. = FALSE)
}
if (utils::packageVersion("dplyr") < "1.1.0") {
  stop("Your dplyr is too old. Run install.packages(\"dplyr\") and restart R.",
       call. = FALSE)
}

suppressPackageStartupMessages({
  library(tidytransit)
  library(sf)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(readxl)
})

RAW_DIR       <- file.path("data", "raw")
INTERIM_DIR   <- file.path("data", "interim")
PROCESSED_DIR <- file.path("data", "processed")

if (!dir.exists(RAW_DIR)) {
  stop("Cannot find the folder data/raw.\n",
       "Open after-the-peak.Rproj in RStudio (so the working directory is the ",
       "project folder) and make sure your downloads are in data/raw.",
       call. = FALSE)
}
dir.create(INTERIM_DIR,   showWarnings = FALSE, recursive = TRUE)
dir.create(PROCESSED_DIR, showWarnings = FALSE, recursive = TRUE)

PREFERRED_DATES <- c(Weekday  = "2026-11-18",
                     Saturday = "2026-11-21",
                     Sunday   = "2026-11-22")
ANALYSIS_MONTH  <- "2026-11"
DAY_TYPES       <- c("Weekday", "Saturday", "Sunday")

HOURS           <- 5:23
FREQ_THRESHOLD  <- 4
RAIL_BUFFER_M   <- 800
OTHER_BUFFER_M  <- 400
MAJORITY_SHARE  <- 0.5

SCHOOL_BUS      <- 712
REPLACEMENT_BUS <- 714
GSYD_CODE       <- "1GSYD"
CRS_METRES      <- 7856

to_seconds <- function(x) {
  if (inherits(x, c("hms", "difftime"))) return(as.numeric(x, units = "secs"))
  if (is.numeric(x)) return(as.numeric(x))
  x <- as.character(x)
  parts <- strsplit(x, ":", fixed = TRUE)
  vapply(parts, function(p) {
    if (length(p) != 3 || any(is.na(p))) return(NA_real_)
    sum(as.numeric(p) * c(3600, 60, 1))
  }, numeric(1))
}

mode_label <- function(route_type) {
  rt <- as.integer(route_type)
  dplyr::case_when(
    rt %in% c(1L, 2L) | (rt >= 100L & rt <= 199L) ~ "Train",
    rt >= 400L & rt <= 499L                        ~ "Metro",
    rt %in% c(0L, 5L) | (rt >= 900L & rt <= 999L)  ~ "Light rail",
    rt == 4L | (rt >= 1000L & rt <= 1299L)         ~ "Ferry",
    rt == 3L | (rt >= 700L & rt <= 799L)           ~ "Bus",
    rt >= 200L & rt <= 299L                        ~ "Coach",
    TRUE                                           ~ "Other"
  )
}

is_rail_mode <- function(mode) mode %in% c("Train", "Metro")

MODE_GROUPS <- c("Train", "Metro", "Light rail", "Bus", "Ferry")
mode_group_of <- function(mode) ifelse(mode %in% MODE_GROUPS, mode, "Bus")
mode_set_key <- function(modes) as.integer(sum(2^(match(modes, MODE_GROUPS) - 1)))
modes_of_key <- function(key) MODE_GROUPS[bitwAnd(as.integer(key), 2L^(seq_along(MODE_GROUPS) - 1L)) > 0]

find_raw_file <- function(patterns, description, exclude = NULL, dir = RAW_DIR) {
  files <- list.files(dir, recursive = TRUE, full.names = TRUE)
  keep  <- rep(TRUE, length(files))
  for (p in patterns) keep <- keep & grepl(p, basename(files), ignore.case = TRUE)
  if (!is.null(exclude)) {
    for (p in exclude) keep <- keep & !grepl(p, basename(files), ignore.case = TRUE)
  }
  hits <- files[keep]
  if (length(hits) == 0) {
    stop("Could not find the ", description, " in data/raw.\nFiles I can see:\n  ",
         paste(basename(files), collapse = "\n  "), call. = FALSE)
  }
  if (length(hits) > 1) {
    zips <- hits[grepl("\\.zip$", hits, ignore.case = TRUE)]
    if (length(zips) == 1) return(zips)
    stop("Found more than one possible ", description, ":\n  ",
         paste(basename(hits), collapse = "\n  "),
         "\nPlease keep only one of them in data/raw.", call. = FALSE)
  }
  hits
}

unzip_once <- function(zip_path) {
  target <- file.path(INTERIM_DIR, tools::file_path_sans_ext(basename(zip_path)))
  if (!dir.exists(target) || length(list.files(target, recursive = TRUE)) == 0) {
    dir.create(target, showWarnings = FALSE, recursive = TRUE)
    utils::unzip(zip_path, exdir = target)
  }
  target
}

read_boundaries <- function(path) {
  folder <- if (grepl("\\.zip$", path, ignore.case = TRUE)) unzip_once(path) else dirname(path)
  layer_file <- list.files(folder, pattern = "\\.(shp|gpkg)$", recursive = TRUE,
                           full.names = TRUE, ignore.case = TRUE)
  if (!grepl("\\.zip$", path, ignore.case = TRUE)) layer_file <- path
  if (length(layer_file) != 1) {
    stop("Expected one .shp or .gpkg inside ", basename(path), " but found ",
         length(layer_file), ".", call. = FALSE)
  }
  x <- sf::st_read(layer_file, quiet = TRUE)
  geom <- attr(x, "sf_column")
  nm   <- names(x)
  names(x)[nm != geom] <- toupper(nm[nm != geom])
  x
}

check_that <- function(ok, message) {
  if (!isTRUE(all(ok))) stop("CHECK FAILED: ", message, call. = FALSE)
  invisible(TRUE)
}

save_rds <- function(x, name, dir = PROCESSED_DIR) {
  path <- file.path(dir, paste0(name, ".rds"))
  saveRDS(x, path, compress = "xz")
  message(sprintf("  saved %-28s %8.1f KB", basename(path), file.size(path) / 1024))
  invisible(path)
}

message("Setup complete. Working directory: ", normalizePath(getwd()))
