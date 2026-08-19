# compile_tract_isochrones_excluding_failed.R
#
# Reads existing tract isochrone batch RDS files, excludes failed GEOIDs,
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
  "tract_2020_enviroatlas_centroids",
  "tract_2020_centroids_enviroatlas.rds"
)

iso_dir <- file.path(
  scratch_dir,
  "Data", "Geo", "USA",
  "tract_2020_osrm_isochrones_driving_outer"
)

iso_minutes <- c(5, 10, 15, 20, 25, 30, 60)

# Keep suffix unless you intentionally want these to overwrite the complete-national names.
output_suffix <- "_excluding_failed"

delete_batch_rds_after_success <- FALSE

compile_log <- file.path(iso_dir, "tract_isochrones_compile_excluding_failed.log")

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
    nchar(x[is_digits]) < 11,
    paste0(strrep("0", 11 - nchar(x[is_digits])), x[is_digits]),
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

  if (!all(c("GEOID", "minutes", "geometry") %in% names(x))) {
    stop("Batch file missing GEOID, minutes, or geometry column: ", f)
  }

  x$GEOID <- normalize_geoid(x$GEOID)
  x
}

read_failure_file <- function(f) {
  x <- read.csv(
    f,
    stringsAsFactors = FALSE,
    colClasses = c(GEOID = "character")
  )

  if (!"GEOID" %in% names(x)) {
    stop("Failure file missing GEOID column: ", f)
  }

  x$GEOID <- normalize_geoid(x$GEOID)

  if (!"error" %in% names(x)) {
    x$error <- NA_character_
  }

  x[, c("GEOID", "error")]
}

# -----------------------------
# Start
# -----------------------------

log_msg("Starting isochrone compilation excluding failed tracts.")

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
    "^tract_isochrones_driving_outer_.*min",
    output_suffix,
    "\\.rds$"
  ),
  full.names = TRUE
)

unlink(old_outputs)

# -----------------------------
# Expected GEOIDs
# -----------------------------

log_msg("Loading expected GEOID order from centroid file.")

tract_centroids.sf <- readRDS(centroid_file)

if (!"GEOID" %in% names(tract_centroids.sf)) {
  stop("Expected GEOID column not found in centroid file.")
}

expected_geoids <- normalize_geoid(tract_centroids.sf$GEOID)
expected_geoids <- as.character(expected_geoids)

if (anyDuplicated(expected_geoids) > 0) {
  stop("Duplicate GEOIDs found in centroid file.")
}

n_total <- length(expected_geoids)

log_msg("Expected tract count: ", n_total)

rm(tract_centroids.sf)
gc()

# -----------------------------
# Batch files
# -----------------------------

batch_files <- list.files(
  iso_dir,
  pattern = "^tract_isochrones_outer_batch_.*\\.rds$",
  full.names = TRUE
)

batch_files <- sort(batch_files)

if (length(batch_files) == 0) {
  stop("No batch RDS files found in: ", iso_dir)
}

log_msg("Batch RDS files found: ", length(batch_files))

# -----------------------------
# Failed GEOIDs
# -----------------------------

failure_files <- list.files(
  iso_dir,
  pattern = "^tract_isochrones_failures_batch_.*\\.csv$|^tract_isochrones_failures_all\\.csv$",
  full.names = TRUE
)

failure_files <- sort(failure_files)

if (length(failure_files) == 0) {
  log_msg("No failure CSV files found. Proceeding with no explicit exclusions.")
  failures_all <- data.frame(
    GEOID = character(),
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

failed_geoids <- unique(failures_all$GEOID)
failed_geoids <- failed_geoids[!is.na(failed_geoids) & failed_geoids != ""]

log_msg("Failed GEOIDs from failure files: ", length(failed_geoids))

# Save a clean failed-GEOID file with preserved leading zeros
failed_clean_file <- file.path(
  iso_dir,
  "tract_isochrones_failed_geoids_excluded_clean.csv"
)

write.csv(
  failures_all[failures_all$GEOID %in% failed_geoids, ],
  failed_clean_file,
  row.names = FALSE
)

log_msg("Clean failed-GEOID file written: ", failed_clean_file)

# -----------------------------
# Infer any additional missing GEOIDs from first threshold
# -----------------------------
# This protects against failure CSVs that were written with stripped leading zeros
# or any batch that silently omitted a tract.

log_msg("Inferring available GEOIDs from ", iso_minutes[1], "-minute batch outputs.")

first_minute <- iso_minutes[1]

available_first <- character(0)

for (f in batch_files) {
  x <- read_batch_result(f)

  if (is.null(x)) {
    next
  }

  available_first <- c(
    available_first,
    as.character(x$GEOID[x$minutes == first_minute])
  )

  rm(x)
}

available_first <- unique(available_first)

inferred_missing <- setdiff(expected_geoids, available_first)

if (length(inferred_missing) > 0) {
  log_msg("Additional missing GEOIDs inferred from batch outputs: ", length(inferred_missing))
  failed_geoids <- unique(c(failed_geoids, inferred_missing))
} else {
  log_msg("No additional missing GEOIDs inferred from batch outputs.")
}

failed_geoids <- unique(failed_geoids)
failed_geoids <- failed_geoids[failed_geoids %in% expected_geoids]

expected_geoids_keep <- setdiff(expected_geoids, failed_geoids)
n_keep <- length(expected_geoids_keep)

log_msg("Final excluded GEOID count: ", length(failed_geoids))
log_msg("Final kept GEOID count: ", n_keep, " of ", n_total)

excluded_file <- file.path(
  iso_dir,
  "tract_isochrones_excluded_geoids_final.csv"
)

write.csv(
  data.frame(
    GEOID = failed_geoids,
    stringsAsFactors = FALSE
  ),
  excluded_file,
  row.names = FALSE
)

log_msg("Final excluded-GEOID list written: ", excluded_file)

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

    x <- x[x$minutes == m & x$GEOID %in% expected_geoids_keep, ]

    if (nrow(x) == 0) {
      return(NULL)
    }

    x[, c("GEOID", "minutes", "geometry")]
  })

  minute_list <- Filter(Negate(is.null), minute_list)

  if (length(minute_list) == 0) {
    stop("No records found for ", m, " minutes.")
  }

  minute_sf <- do.call(rbind, minute_list)
  minute_sf <- minute_sf[, c("GEOID", "minutes", "geometry")]
  minute_sf$GEOID <- normalize_geoid(minute_sf$GEOID)

  if (anyDuplicated(minute_sf$GEOID) > 0) {
    duplicated_ids <- unique(minute_sf$GEOID[duplicated(minute_sf$GEOID)])

    stop(
      "Duplicate GEOIDs found in ",
      m,
      "-minute output. First few: ",
      paste(head(duplicated_ids, 20), collapse = ", ")
    )
  }

  missing_ids <- setdiff(expected_geoids_keep, minute_sf$GEOID)
  extra_ids <- setdiff(minute_sf$GEOID, expected_geoids_keep)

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

  minute_sf <- minute_sf[match(expected_geoids_keep, minute_sf$GEOID), ]

  out_file <- file.path(
    iso_dir,
    sprintf(
      "tract_isochrones_driving_outer_%smin%s.rds",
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
    " | unique GEOIDs: ",
    length(unique(minute_sf$GEOID)),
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
      "tract_isochrones_driving_outer_%smin%s.rds",
      m,
      output_suffix
    )
  )

  if (!file.exists(f)) {
    stop("Final file missing: ", f)
  }

  x <- readRDS(f)
  x$GEOID <- normalize_geoid(x$GEOID)

  if (
    nrow(x) != n_keep ||
    length(unique(x$GEOID)) != n_keep ||
    !setequal(x$GEOID, expected_geoids_keep)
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
log_msg("Kept tracts: ", n_keep)
log_msg("Excluded tracts: ", length(failed_geoids))
log_msg("Output suffix: ", output_suffix)