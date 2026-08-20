# compile_zcta_isochrones_excluding_failed.R
#
# Reads existing ZCTA isochrone batch RDS files, excludes failed zcta_geoid20s,
# and writes one sf RDS file per threshold.
#
# This script does NOT call OSRM. It only compiles already-created batch files.

library(sf)

sf::sf_use_s2(FALSE)

# -----------------------------
# Settings
# -----------------------------

scratch_dir <- Sys.getenv("SCRATCH_DIR")

if (scratch_dir == "") {
  stop("SCRATCH_DIR is not set.")
}

centroid_file <- file.path(
  scratch_dir,
  "Data", "Geo", "USA",
  "zcta_2020_enviroatlas_centroids",
  "zcta_2020_centroids_enviroatlas.rds"
)

iso_dir <- file.path(
  scratch_dir,
  "Data", "Geo", "USA",
  "zcta_2020_osrm_isochrones_driving_outer"
)

iso_minutes <- c(5, 10, 15, 20, 25, 30, 60)

# Keep suffix unless you intentionally want these to overwrite the complete-national names.
output_suffix <- "_excluding_failed"

delete_batch_rds_after_success <- FALSE

compile_log <- file.path(iso_dir, "zcta_isochrones_compile_excluding_failed.log")

# -----------------------------
# Helpers
# -----------------------------

log_msg <- function(...) {
  txt <- paste0(..., collapse = "")
  message(txt)

  cat(
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    " | ",
    txt,
    "\n",
    file = compile_log,
    append = TRUE
  )
}

normalize_geoid <- function(x) {
  x <- as.character(x)
  x <- trimws(x)
  x <- sub("\\.0+$", "", x)

  is_digits <- grepl("^[0-9]+$", x)

  x[is_digits] <- ifelse(
    nchar(x[is_digits]) < 5,
    paste0(strrep("0", 5 - nchar(x[is_digits])), x[is_digits]),
    x[is_digits]
  )

  x
}

read_batch_result <- function(f) {
  x <- readRDS(f)

  # Handles older batch format: list(result = ...)
  if (is.list(x) && !inherits(x, "sf") && "result" %in% names(x)) {
    x <- x$result
  }

  if (is.null(x) || nrow(x) == 0) {
    return(NULL)
  }

  if (!inherits(x, "sf")) {
    stop("Batch file did not contain an sf object: ", f)
  }

  if (!all(c("zcta_geoid20", "minutes", "geometry") %in% names(x))) {
    stop("Batch file missing zcta_geoid20, minutes, or geometry column: ", f)
  }

  x$zcta_geoid20 <- normalize_geoid(x$zcta_geoid20)
  x
}

read_failure_file <- function(f) {
  x <- read.csv(
    f,
    stringsAsFactors = FALSE,
    colClasses = c(zcta_geoid20 = "character")
  )

  if (!"zcta_geoid20" %in% names(x)) {
    stop("Failure file missing zcta_geoid20 column: ", f)
  }

  x$zcta_geoid20 <- normalize_geoid(x$zcta_geoid20)

  if (!"error" %in% names(x)) {
    x$error <- NA_character_
  }

  x[, c("zcta_geoid20", "error")]
}

# -----------------------------
# Start
# -----------------------------

log_msg("Starting isochrone compilation excluding failed ZCTAs.")

if (!file.exists(centroid_file)) {
  stop("Centroid file not found: ", centroid_file)
}

if (!dir.exists(iso_dir)) {
  stop("Isochrone directory not found: ", iso_dir)
}

# Remove stale prior outputs from this compilation script
old_outputs <- list.files(
  iso_dir,
  pattern = paste0(
    "^zcta_isochrones_driving_outer_.*min",
    output_suffix,
    "\\.rds$"
  ),
  full.names = TRUE
)

unlink(old_outputs)

# -----------------------------
# Expected zcta_geoid20s
# -----------------------------

log_msg("Loading expected zcta_geoid20 order from centroid file.")

zcta_centroids.sf <- readRDS(centroid_file)

if (!"zcta_geoid20" %in% names(zcta_centroids.sf)) {
  stop("Expected zcta_geoid20 column not found in centroid file.")
}

expected_geoids <- normalize_geoid(zcta_centroids.sf$zcta_geoid20)
expected_geoids <- as.character(expected_geoids)

if (anyDuplicated(expected_geoids) > 0) {
  stop("Duplicate zcta_geoid20s found in centroid file.")
}

n_total <- length(expected_geoids)

log_msg("Expected ZCTA count: ", n_total)

rm(zcta_centroids.sf)
gc()

# -----------------------------
# Batch files
# -----------------------------

batch_files <- list.files(
  iso_dir,
  pattern = "^zcta_isochrones_outer_batch_.*\\.rds$",
  full.names = TRUE
)

batch_files <- sort(batch_files)

if (length(batch_files) == 0) {
  stop("No batch RDS files found in: ", iso_dir)
}

log_msg("Batch RDS files found: ", length(batch_files))

# -----------------------------
# Failed zcta_geoid20s
# -----------------------------

failure_files <- list.files(
  iso_dir,
  pattern = "^zcta_isochrones_failures_batch_.*\\.csv$|^zcta_isochrones_failures_all\\.csv$",
  full.names = TRUE
)

failure_files <- sort(failure_files)

if (length(failure_files) == 0) {
  log_msg("No failure CSV files found. Proceeding with no explicit exclusions.")
  failures_all <- data.frame(
    zcta_geoid20 = character(),
    error = character(),
    stringsAsFactors = FALSE
  )
} else {
  log_msg("Failure CSV files found: ", length(failure_files))

  failures_all <- do.call(
    rbind,
    lapply(failure_files, read_failure_file)
  )

  failures_all <- unique(failures_all)
}

failed_geoids <- unique(failures_all$zcta_geoid20)
failed_geoids <- failed_geoids[!is.na(failed_geoids) & failed_geoids != ""]

log_msg("Failed zcta_geoid20s from failure files: ", length(failed_geoids))

# Save a clean failed-zcta_geoid20 file with preserved leading zeros
failed_clean_file <- file.path(
  iso_dir,
  "zcta_isochrones_failed_geoids_excluded_clean.csv"
)

write.csv(
  failures_all[failures_all$zcta_geoid20 %in% failed_geoids, ],
  failed_clean_file,
  row.names = FALSE
)

log_msg("Clean failed-zcta_geoid20 file written: ", failed_clean_file)

# -----------------------------
# Infer any additional missing zcta_geoid20s from first threshold
# -----------------------------
# This protects against failure CSVs that were written with stripped leading zeros
# or any batch that silently omitted a ZCTA.

log_msg("Inferring available zcta_geoid20s from ", iso_minutes[1], "-minute batch outputs.")

first_minute <- iso_minutes[1]

available_first <- character(0)

for (f in batch_files) {
  x <- read_batch_result(f)

  if (is.null(x)) {
    next
  }

  available_first <- c(
    available_first,
    as.character(x$zcta_geoid20[x$minutes == first_minute])
  )

  rm(x)
}

available_first <- unique(available_first)

inferred_missing <- setdiff(expected_geoids, available_first)

if (length(inferred_missing) > 0) {
  log_msg("Additional missing zcta_geoid20s inferred from batch outputs: ", length(inferred_missing))
  failed_geoids <- unique(c(failed_geoids, inferred_missing))
} else {
  log_msg("No additional missing zcta_geoid20s inferred from batch outputs.")
}

failed_geoids <- unique(failed_geoids)
failed_geoids <- failed_geoids[failed_geoids %in% expected_geoids]

expected_geoids_keep <- setdiff(expected_geoids, failed_geoids)
n_keep <- length(expected_geoids_keep)

log_msg("Final excluded zcta_geoid20 count: ", length(failed_geoids))
log_msg("Final kept zcta_geoid20 count: ", n_keep, " of ", n_total)

excluded_file <- file.path(
  iso_dir,
  "zcta_isochrones_excluded_geoids_final.csv"
)

write.csv(
  data.frame(
    zcta_geoid20 = failed_geoids,
    stringsAsFactors = FALSE
  ),
  excluded_file,
  row.names = FALSE
)

log_msg("Final excluded-zcta_geoid20 list written: ", excluded_file)

# -----------------------------
# Export one file per threshold
# -----------------------------

for (m in iso_minutes) {
  log_msg("Exporting ", m, "-minute file.")

  minute_list <- lapply(batch_files, function(f) {
    x <- read_batch_result(f)

    if (is.null(x)) {
      return(NULL)
    }

    x <- x[x$minutes == m & x$zcta_geoid20 %in% expected_geoids_keep, ]

    if (nrow(x) == 0) {
      return(NULL)
    }

    x[, c("zcta_geoid20", "minutes", "geometry")]
  })

  minute_list <- Filter(Negate(is.null), minute_list)

  if (length(minute_list) == 0) {
    stop("No records found for ", m, " minutes.")
  }

  minute_sf <- do.call(rbind, minute_list)
  minute_sf <- minute_sf[, c("zcta_geoid20", "minutes", "geometry")]
  minute_sf$zcta_geoid20 <- normalize_geoid(minute_sf$zcta_geoid20)

  if (anyDuplicated(minute_sf$zcta_geoid20) > 0) {
    duplicated_ids <- unique(minute_sf$zcta_geoid20[duplicated(minute_sf$zcta_geoid20)])

    stop(
      "Duplicate zcta_geoid20s found in ",
      m,
      "-minute output. First few: ",
      paste(head(duplicated_ids, 20), collapse = ", ")
    )
  }

  missing_ids <- setdiff(expected_geoids_keep, minute_sf$zcta_geoid20)
  extra_ids <- setdiff(minute_sf$zcta_geoid20, expected_geoids_keep)

  if (length(missing_ids) > 0 || length(extra_ids) > 0) {
    stop(
      "Coverage mismatch in ",
      m,
      "-minute output. Missing: ",
      length(missing_ids),
      "; extra: ",
      length(extra_ids),
      ". First missing: ",
      paste(head(missing_ids, 20), collapse = ", ")
    )
  }

  if (nrow(minute_sf) != n_keep) {
    stop(
      "Row count mismatch in ",
      m,
      "-minute output. Got ",
      nrow(minute_sf),
      "; expected ",
      n_keep,
      "."
    )
  }

  minute_sf <- minute_sf[match(expected_geoids_keep, minute_sf$zcta_geoid20), ]

  out_file <- file.path(
    iso_dir,
    sprintf(
      "zcta_isochrones_driving_outer_%smin%s.rds",
      m,
      output_suffix
    )
  )

  saveRDS(minute_sf, out_file)

  log_msg(
    "Saved ",
    m,
    "-minute file: ",
    out_file,
    " | rows: ",
    nrow(minute_sf),
    " | unique zcta_geoid20s: ",
    length(unique(minute_sf$zcta_geoid20)),
    " | empty geometries: ",
    sum(st_is_empty(minute_sf))
  )

  rm(minute_list, minute_sf)
  gc()
}

# -----------------------------
# Final validation
# -----------------------------

log_msg("Validating final threshold files.")

for (m in iso_minutes) {
  f <- file.path(
    iso_dir,
    sprintf(
      "zcta_isochrones_driving_outer_%smin%s.rds",
      m,
      output_suffix
    )
  )

  if (!file.exists(f)) {
    stop("Final file missing: ", f)
  }

  x <- readRDS(f)
  x$zcta_geoid20 <- normalize_geoid(x$zcta_geoid20)

  if (
    nrow(x) != n_keep ||
    length(unique(x$zcta_geoid20)) != n_keep ||
    !setequal(x$zcta_geoid20, expected_geoids_keep)
  ) {
    stop("Final validation failed for ", m, "-minute file.")
  }

  rm(x)
  gc()
}

log_msg("Final validation passed.")

# -----------------------------
# Optional cleanup
# -----------------------------

if (delete_batch_rds_after_success) {
  log_msg("Deleting intermediate batch RDS files.")

  unlink(batch_files)

  log_msg("Deleted intermediate batch RDS files: ", length(batch_files))
}

log_msg("Compilation finished.")
log_msg("Kept ZCTAs: ", n_keep)
log_msg("Excluded ZCTAs: ", length(failed_geoids))
log_msg("Output suffix: ", output_suffix)
