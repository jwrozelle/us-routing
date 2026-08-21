# make_zcta_isochrones.R

library(osrm)
library(sf)
library(future)
library(future.apply)

sf::sf_use_s2(FALSE)

# -----------------------------
# Settings
# -----------------------------

options(
  osrm.server = "http://127.0.0.1:5000/",
  osrm.profile = "driving",
  timeout = 300
)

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

dir.create(iso_dir, recursive = TRUE, showWarnings = FALSE)

iso_breaks <- c(0, 5, 10, 15, 20, 25, 30, 60)
iso_minutes <- iso_breaks[iso_breaks > 0]

n_iso <- 2000
batch_size <- 250
n_workers <- 24
max_tries <- 2
max_failures_allowed <- 25

clean_start <- TRUE
delete_batch_rds_after_success <- TRUE

# -----------------------------
# Clean old outputs
# -----------------------------

if (clean_start) {
  old_files <- list.files(
    iso_dir,
    pattern = paste(
      c(
        "^zcta_isochrones_outer_batch_.*\\.rds$",
        "^zcta_isochrones_outer_batch_.*\\.log$",
        "^zcta_isochrones_driving_outer_.*min\\.rds$",
        "^zcta_isochrones_failures.*\\.(csv|rds)$",
        "^zcta_isochrones_excluded_geoids.*\\.(csv|rds)$",
        "^zcta_isochrones_off_network_geoids.*\\.(csv|rds)$",
        "^zcta_isochrones_main\\.log$"
      ),
      collapse = "|"
    ),
    full.names = TRUE
  )

  unlink(old_files)
}

# -----------------------------
# Logging
# -----------------------------

main_log <- file.path(iso_dir, "zcta_isochrones_main.log")

main_msg <- function(...) {
  txt <- paste0(..., collapse = "")
  message(txt)

  cat(
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    " | ",
    txt,
    "\n",
    file = main_log,
    append = TRUE
  )
}

batch_msg <- function(log_file, ...) {
  cat(
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    " | ",
    paste0(..., collapse = ""),
    "\n",
    file = log_file,
    append = TRUE
  )
}

# -----------------------------
# OSRM sanity check
# -----------------------------

main_msg("Checking OSRM server.")

test_url <- paste0(
  "http://127.0.0.1:5000/route/v1/driving/",
  "-118.2437,34.0522;-118.2500,34.0600",
  "?overview=false"
)

osrm_ok <- tryCatch(
  {
    x <- readLines(test_url, warn = FALSE)
    any(grepl('"code":"Ok"', x, fixed = TRUE))
  },
  error = function(e) FALSE
)

if (!osrm_ok) {
  stop("OSRM sanity check failed. Confirm osrm-routed is running on port 5000.")
}

main_msg("OSRM server is reachable.")

# -----------------------------
# Load centroids
# -----------------------------

main_msg("Loading ZCTA centroids.")

zcta_centroids.sf <- readRDS(centroid_file)

if (!inherits(zcta_centroids.sf, "sf")) {
  stop("Centroid file did not load as an sf object.")
}

required_centroid_columns <- c("zcta_geoid20", "batch_statefp")

if (!all(required_centroid_columns %in% names(zcta_centroids.sf))) {
  stop(
    "Centroid file is missing required columns: ",
    paste(setdiff(required_centroid_columns, names(zcta_centroids.sf)), collapse = ", ")
  )
}

zcta_centroids.sf <- st_transform(
  zcta_centroids.sf[, required_centroid_columns],
  4326
)

coords <- st_coordinates(zcta_centroids.sf)

zcta_centroids.dt <- data.frame(
  zcta_geoid20 = as.character(zcta_centroids.sf$zcta_geoid20),
  batch_statefp = as.character(zcta_centroids.sf$batch_statefp),
  lon = coords[, 1],
  lat = coords[, 2],
  stringsAsFactors = FALSE
)

rm(zcta_centroids.sf, coords)
gc()

if (anyDuplicated(zcta_centroids.dt$zcta_geoid20) > 0) {
  stop("Duplicate zcta_geoid20s found in ZCTA centroids.")
}

expected_geoids <- zcta_centroids.dt$zcta_geoid20
n_total <- nrow(zcta_centroids.dt)

main_msg("Number of ZCTA centroids: ", n_total)

# -----------------------------
# Geometry helpers
# -----------------------------

empty_multipolygon <- function() {
  st_sfc(st_multipolygon(), crs = 4326)
}

empty_isochrone <- function(zcta_id) {

  out <- st_sf(
    zcta_geoid20 = rep(as.character(zcta_id), length(iso_minutes)),
    minutes = iso_minutes,
    geometry = rep(empty_multipolygon(), length(iso_minutes))
  )

  attr(out, "off_network") <- TRUE

  out
}

repair_union_geom <- function(x, state_fips) {
  if (is.null(x) || nrow(x) == 0) {
    return(empty_multipolygon())
  }

  repair_crs <- if (state_fips == "02") {
    3338  # Alaska Albers
  } else if (state_fips == "15") {
    3759  # Hawaii Albers
  } else {
    5070  # CONUS Albers
  }

  make_clean <- function(g) {
    g <- suppressWarnings(st_make_valid(g))
    g <- suppressWarnings(st_buffer(g, 0))
    g <- suppressWarnings(st_union(g))
    g <- suppressWarnings(st_make_valid(g))
    g <- suppressWarnings(st_collection_extract(g, "POLYGON"))
    g <- suppressWarnings(st_cast(g, "MULTIPOLYGON", warn = FALSE))

    if (!inherits(g, "sfc") || length(g) == 0 || all(st_is_empty(g))) {
      stop("Geometry repair returned empty or non-sfc geometry.")
    }

    g
  }

  out <- tryCatch(
    {
      g <- suppressWarnings(st_transform(st_geometry(x), repair_crs))
      g <- make_clean(g)
      suppressWarnings(st_transform(g, 4326))
    },
    error = function(e1) {
      g <- st_geometry(x)
      make_clean(g)
    }
  )

  if (!inherits(out, "sfc")) {
    stop("Geometry repair returned non-sfc object.")
  }

  if (is.na(st_crs(out))) {
    st_crs(out) <- 4326
  }

  out
}

# -----------------------------
# Isochrone function
# -----------------------------

make_isochrone <- function(i) {
  zcta_id <- zcta_centroids.dt$zcta_geoid20[i]
  state_fips <- zcta_centroids.dt$batch_statefp[i]

  loc <- c(
    zcta_centroids.dt$lon[i],
    zcta_centroids.dt$lat[i]
  )

  iso_bands <- osrmIsochrone(
    loc = loc,
    breaks = iso_breaks,
    n = n_iso,
    smooth = FALSE
  )

  if (is.null(iso_bands) || nrow(iso_bands) == 0) {
    return(empty_isochrone(zcta_id))
  }

  if (!"isomax" %in% names(iso_bands)) {
    stop("osrmIsochrone output does not include isomax.")
  }

  isomax_num <- suppressWarnings(as.numeric(as.character(iso_bands$isomax)))

  out <- lapply(iso_minutes, function(t) {
    x <- iso_bands[!is.na(isomax_num) & isomax_num <= t, ]

    st_sf(
      zcta_geoid20 = zcta_id,
      minutes = t,
      geometry = repair_union_geom(x, state_fips)
    )
  })

  out <- do.call(rbind, out)
  out <- out[, c("zcta_geoid20", "minutes", "geometry")]
  out$zcta_geoid20 <- as.character(out$zcta_geoid20)

  if (nrow(out) != length(iso_minutes)) {
    stop("Unexpected row count for zcta_geoid20 ", zcta_id)
  }

  attr(out, "off_network") <- FALSE

  out
}

make_isochrone_retry <- function(i) {
  last_error <- NULL

  for (k in seq_len(max_tries)) {
    out <- tryCatch(
      make_isochrone(i),
      error = function(e) {
        last_error <<- conditionMessage(e)
        NULL
      }
    )

    if (!is.null(out)) {
      return(out)
    }

    if (k < max_tries) {
      Sys.sleep(k + runif(1))
    }
  }

  stop(last_error)
}

# -----------------------------
# Batch function
# -----------------------------

run_batch <- function(batch_id, idx) {
  out_file <- file.path(
    iso_dir,
    sprintf("zcta_isochrones_outer_batch_%05d.rds", batch_id)
  )

  log_file <- file.path(
    iso_dir,
    sprintf("zcta_isochrones_outer_batch_%05d.log", batch_id)
  )

  batch_msg(log_file, "Starting batch ", batch_id, " with ", length(idx), " ZCTAs")

  failures <- data.frame(
    zcta_geoid20 = character(),
    error = character(),
    stringsAsFactors = FALSE
  )

  off_network_geoids <- character()

  iso_list <- lapply(seq_along(idx), function(j) {
    i <- idx[j]
    g <- zcta_centroids.dt$zcta_geoid20[i]

    if (j == 1 || j %% 10 == 0 || j == length(idx)) {
      batch_msg(
        log_file,
        "Batch ",
        batch_id,
        ": ZCTA ",
        j,
        " of ",
        length(idx),
        " | zcta_geoid20 ",
        g
      )
    }

    tryCatch(
      {
        x <- make_isochrone_retry(i)

        if (isTRUE(attr(x, "off_network"))) {
          off_network_geoids <<- c(
            off_network_geoids,
            as.character(g)
          )

          batch_msg(
            log_file,
            "Off-network zcta_geoid20 ",
            g,
            " | retained with empty geometries"
          )
        }

        x
      },
      error = function(e) {
        failures <<- rbind(
          failures,
          data.frame(
            zcta_geoid20 = as.character(g),
            error = conditionMessage(e),
            stringsAsFactors = FALSE
          )
        )

        batch_msg(log_file, "Failed zcta_geoid20 ", g, ": ", conditionMessage(e))
        NULL
      }
    )
  })

  iso_list <- Filter(Negate(is.null), iso_list)

  if (length(iso_list) > 0) {
    iso_batch <- do.call(rbind, iso_list)
    iso_batch <- iso_batch[, c("zcta_geoid20", "minutes", "geometry")]
    iso_batch$zcta_geoid20 <- as.character(iso_batch$zcta_geoid20)
  } else {
    iso_batch <- st_sf(
      zcta_geoid20 = character(),
      minutes = numeric(),
      geometry = st_sfc(crs = 4326)
    )
  }

  failures$zcta_geoid20 <- as.character(failures$zcta_geoid20)

  saveRDS(
    list(
      result = iso_batch,
      failures = failures,
      off_network_geoids = unique(off_network_geoids)
    ),
    out_file
  )

  if (nrow(failures) > 0) {
    write.csv(
      failures,
      file.path(
        iso_dir,
        sprintf("zcta_isochrones_failures_batch_%05d.csv", batch_id)
      ),
      row.names = FALSE,
      quote = TRUE
    )
  }

  batch_msg(
    log_file,
    "Finished batch ",
    batch_id,
    " | successes: ",
    length(iso_list),
    " | off-network: ",
    length(unique(off_network_geoids)),
    " | failures: ",
    nrow(failures)
  )

  out_file
}

# -----------------------------
# Run batches
# -----------------------------

idx_all <- seq_len(n_total)

batches <- split(
  idx_all,
  ceiling(seq_along(idx_all) / batch_size)
)

main_msg("Number of batches: ", length(batches))
main_msg("Batch size: ", batch_size)
main_msg("Workers: ", n_workers)
main_msg("Isochrone points: ", n_iso)
main_msg("Starting batch processing.")

plan(multicore, workers = n_workers)

batch_files <- future_lapply(
  seq_along(batches),
  function(b) run_batch(b, batches[[b]]),
  future.seed = TRUE
)

plan(sequential)

batch_files <- unlist(batch_files)

main_msg("Finished batch processing.")

# -----------------------------
# Gather failures from batch RDS files
# -----------------------------

batch_objs <- lapply(batch_files, readRDS)

off_network_geoids <- unique(
  unlist(
    lapply(
      batch_objs,
      function(x) x$off_network_geoids
    ),
    use.names = FALSE
  )
)

off_network_geoids <- as.character(off_network_geoids)

saveRDS(
  off_network_geoids,
  file.path(
    iso_dir,
    "zcta_isochrones_off_network_geoids.rds"
  )
)

write.csv(
  data.frame(
    zcta_geoid20 = off_network_geoids,
    stringsAsFactors = FALSE
  ),
  file.path(
    iso_dir,
    "zcta_isochrones_off_network_geoids.csv"
  ),
  row.names = FALSE,
  quote = TRUE
)

main_msg(
  "Off-network ZCTAs retained with empty geometries: ",
  length(off_network_geoids)
)

failures_list <- lapply(batch_objs, function(x) x$failures)
failures_list <- Filter(function(x) !is.null(x) && nrow(x) > 0, failures_list)

if (length(failures_list) > 0) {
  failures_all <- do.call(rbind, failures_list)
  failures_all$zcta_geoid20 <- as.character(failures_all$zcta_geoid20)
} else {
  failures_all <- data.frame(
    zcta_geoid20 = character(),
    error = character(),
    stringsAsFactors = FALSE
  )
}

failed_geoids <- unique(as.character(failures_all$zcta_geoid20))
expected_geoids_keep <- setdiff(expected_geoids, failed_geoids)
n_keep <- length(expected_geoids_keep)

saveRDS(
  failures_all,
  file.path(iso_dir, "zcta_isochrones_failures_all.rds")
)

write.csv(
  failures_all,
  file.path(iso_dir, "zcta_isochrones_failures_all.csv"),
  row.names = FALSE,
  quote = TRUE
)

write.csv(
  data.frame(zcta_geoid20 = failed_geoids, stringsAsFactors = FALSE),
  file.path(iso_dir, "zcta_isochrones_excluded_geoids.csv"),
  row.names = FALSE,
  quote = TRUE
)

main_msg("Failures found: ", length(failed_geoids))

if (length(failed_geoids) > 0) {
  main_msg("Excluded failed zcta_geoid20s: ", paste(failed_geoids, collapse = ", "))
  print(sort(table(failures_all$error), decreasing = TRUE))
}

if (length(failed_geoids) > max_failures_allowed) {
  stop(
    "Stopping before final export because ",
    length(failed_geoids),
    " ZCTAs failed, which exceeds max_failures_allowed = ",
    max_failures_allowed,
    "."
  )
}

main_msg("Proceeding to final export with ", n_keep, " ZCTAs.")

# -----------------------------
# Save final threshold files
# -----------------------------

for (m in iso_minutes) {
  main_msg("Saving ", m, "-minute file.")

  minute_list <- lapply(batch_objs, function(obj) {
    x <- obj$result

    if (is.null(x) || nrow(x) == 0) {
      return(NULL)
    }

    x$zcta_geoid20 <- as.character(x$zcta_geoid20)
    x <- x[x$minutes == m & x$zcta_geoid20 %in% expected_geoids_keep, ]

    if (nrow(x) == 0) {
      return(NULL)
    }

    x[, c("zcta_geoid20", "minutes", "geometry")]
  })

  minute_list <- Filter(Negate(is.null), minute_list)

  if (length(minute_list) == 0) {
    stop("No records found for ", m, "-minute output.")
  }

  minute_sf <- do.call(rbind, minute_list)
  minute_sf <- minute_sf[, c("zcta_geoid20", "minutes", "geometry")]
  minute_sf$zcta_geoid20 <- as.character(minute_sf$zcta_geoid20)

  if (anyDuplicated(minute_sf$zcta_geoid20) > 0) {
    duplicated_ids <- unique(minute_sf$zcta_geoid20[duplicated(minute_sf$zcta_geoid20)])

    stop(
      "Duplicate zcta_geoid20s found in ",
      m,
      "-minute file. First few: ",
      paste(head(duplicated_ids, 20), collapse = ", ")
    )
  }

  missing_ids <- setdiff(expected_geoids_keep, minute_sf$zcta_geoid20)

  if (length(missing_ids) > 0) {
    stop(
      m,
      "-minute file is missing ",
      length(missing_ids),
      " zcta_geoid20s. First few: ",
      paste(head(missing_ids, 20), collapse = ", ")
    )
  }

  minute_sf <- minute_sf[match(expected_geoids_keep, minute_sf$zcta_geoid20), ]

  saveRDS(
    minute_sf,
    file.path(
      iso_dir,
      sprintf("zcta_isochrones_driving_outer_%smin.rds", m)
    )
  )

  main_msg(
    "Saved ",
    m,
    "-minute file | rows: ",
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
# Validate final outputs
# -----------------------------

main_msg("Validating final files.")

for (m in iso_minutes) {
  f <- file.path(
    iso_dir,
    sprintf("zcta_isochrones_driving_outer_%smin.rds", m)
  )

  x <- readRDS(f)
  x$zcta_geoid20 <- as.character(x$zcta_geoid20)

  off_network_x <- x[
    x$zcta_geoid20 %in% off_network_geoids,
  ]

  if (
    nrow(off_network_x) != length(off_network_geoids) ||
    !all(st_is_empty(off_network_x))
  ) {
    stop(
      "Off-network ZCTA validation failed for ",
      m,
      "-minute file."
    )
  }  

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

main_msg("Final validation passed.")

# -----------------------------
# Delete intermediate batch RDS files
# -----------------------------

if (delete_batch_rds_after_success) {
  main_msg("Deleting intermediate batch RDS files.")

  unlink(batch_files)

  main_msg("Deleted intermediate batch RDS files: ", length(batch_files))
}

main_msg("Script finished.")
main_msg("Final ZCTA count per file: ", n_keep)
main_msg("Excluded failed ZCTAs: ", length(failed_geoids))
