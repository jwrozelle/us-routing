# =============================================================================
# Find pharmacies accessible from each 2020 census-tract centroid by driving
#
# For each tract:
#   1. route every pharmacy inside its 60-minute driving isochrone;
#   2. retain every pharmacy with a confirmed OSRM time <= 60 minutes;
#   3. if fewer than 20 are found, search within a 500-mile straight-line
#      buffer and retain the nearest 20 by driving distance.
#
# Memory approach:
#   - process only a small batch of tracts at a time;
#   - use parallel::mclapply(), which uses forked workers on Ubuntu and does not
#     serialize a national candidate table to each worker;
#   - save final results in RDS partitions and append them to one CSV, avoiding
#     one very large result object while the OSRM server is running.
#
# Final persisted output contains only:
#   - GEOID
#   - AddressKey
#   - distance_driving_meters
#   - time_driving_min
#
# Pharmacies tied at the twentieth-place cutoff are retained.
# =============================================================================


# Set environment ####

library(data.table)
library(openxlsx)
library(sf)
library(osrm)

sf::sf_use_s2(TRUE)

options(
  osrm.server = "http://127.0.0.1:5000/",
  osrm.profile = "driving"
)

scratch_dir <- Sys.getenv("SCRATCH_DIR")
geo_dir <- file.path(scratch_dir, "Data", "Geo", "USA")

iso_file <- file.path(
  geo_dir,
  "tract_2020_osrm_isochrones_driving_outer",
  "tract_isochrones_driving_outer_60min_excluding_failed.rds"
)

out_dir <- file.path(
  geo_dir,
  "network_distances",
  "tract_pharmacies_within60_or_nearest20_driving"
)

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# Primary results must be staged until we know which tracts have at least 20
# pharmacies within 60 minutes. Final RDS files are written as partitions.
primary_temp_dir <- file.path(out_dir, "primary_temp")
final_rds_dir <- file.path(out_dir, "rds_parts")

unlink(primary_temp_dir, recursive = TRUE, force = TRUE)
unlink(final_rds_dir, recursive = TRUE, force = TRUE)

dir.create(primary_temp_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(final_rds_dir, recursive = TRUE, showWarnings = FALSE)

nearest_n <- 20L
max_minutes <- 60
fallback_miles <- 500
join_crs <- 9311

# Reduce tract_batch_size if the parent R process still uses too much memory.
# A batch of 100 tracts should be much smaller than the former national table.
tract_batch_size <- 100L

# Maximum number of unique destinations in an individual OSRM table request.
max_destinations <- 50L

# OSRM already occupies much of the 64-GB machine. Three concurrent R workers
# are deliberately conservative; increasing this is unlikely to be worth the
# additional RAM pressure.
workers <- 3L


# Helper functions ####

empty_routes <- function() {
  data.table(
    GEOID = character(),
    AddressKey = character(),
    distance_driving_meters = numeric(),
    time_driving_min = numeric()
  )
}

# Divide row numbers into fixed-size batches.
make_batches <- function(n_rows, batch_size) {
  if (n_rows == 0L) return(list())
  split(seq_len(n_rows), ceiling(seq_len(n_rows) / batch_size))
}

# Convert st_intersects() output into unique tract-pharmacy pairs.
make_candidates <- function(origin_sf, pharmacy_sf) {
  hits <- sf::st_intersects(origin_sf, pharmacy_sf)
  n_hits <- lengths(hits)

  if (sum(n_hits) == 0L) {
    return(data.table(GEOID = character(), AddressKey = character()))
  }

  unique(data.table(
    GEOID = rep(as.character(origin_sf$GEOID), n_hits),
    AddressKey = as.character(pharmacy_sf$AddressKey[unlist(hits)])
  ))
}

# Query one tract centroid against one chunk of unique destination coordinates.
# Shared pharmacy coordinates are sent to OSRM once, then joined back to every
# AddressKey located at that coordinate.
query_osrm_chunk <- function(src_dt, dst_dt) {
  dst_map <- unique(dst_dt[, .(AddressKey, route_coord)])
  dst_unique <- unique(dst_map[, .(route_coord)])

  dst_unique[, c("dst_lon", "dst_lat") := tstrsplit(
    route_coord, ",", fixed = TRUE
  )]
  dst_unique[, `:=`(
    dst_lon = as.numeric(dst_lon),
    dst_lat = as.numeric(dst_lat),
    route_id = paste0("d", seq_len(.N))
  )]

  src_sf <- sf::st_as_sf(
    src_dt,
    coords = c("src_lon", "src_lat"),
    crs = 4326
  )
  dst_sf <- sf::st_as_sf(
    dst_unique,
    coords = c("dst_lon", "dst_lat"),
    crs = 4326
  )

  src_sf$id <- src_dt$GEOID
  dst_sf$id <- dst_unique$route_id

  tab <- tryCatch(
    suppressWarnings(osrm::osrmTable(
      src = src_sf,
      dst = dst_sf,
      measure = c("duration", "distance")
    )),
    error = function(e) NULL
  )

  if (is.null(tab) || is.null(tab$durations) || is.null(tab$distances)) {
    return(empty_routes())
  }

  durations <- as.numeric(tab$durations[1, ])
  distances <- as.numeric(tab$distances[1, ])

  if (length(durations) != nrow(dst_unique) ||
      length(distances) != nrow(dst_unique)) {
    return(empty_routes())
  }

  routed_unique <- data.table(
    route_coord = dst_unique$route_coord,
    distance_driving_meters = distances,
    time_driving_min = durations
  )

  merge(dst_map, routed_unique, by = "route_coord", sort = FALSE)[
    !is.na(distance_driving_meters) & !is.na(time_driving_min),
    .(
      GEOID = src_dt$GEOID[1],
      AddressKey,
      distance_driving_meters,
      time_driving_min
    )
  ]
}

# Route all candidate pharmacies for one tract.
route_one_tract <- function(tract_input, max_destinations) {
  tryCatch({
    src_dt <- unique(tract_input[, .(GEOID, src_lon, src_lat)])
    unique_coords <- unique(tract_input$route_coord)

    coord_chunks <- split(
      unique_coords,
      ceiling(seq_along(unique_coords) / max_destinations)
    )

    tract_routes <- lapply(coord_chunks, function(coords) {
      dst_dt <- tract_input[
        route_coord %in% coords,
        .(AddressKey, route_coord)
      ]
      query_osrm_chunk(src_dt, dst_dt)
    })

    unique(
      rbindlist(tract_routes, use.names = TRUE, fill = TRUE),
      by = c("GEOID", "AddressKey")
    )
  }, error = function(e) {
    empty_routes()
  })
}

# Route one small batch of tract-pharmacy candidates.
#
# route_input contains only the current tract batch, and mclapply() forks rather than serializing it.
route_candidate_batch <- function(
  candidate_dt,
  tract_xy,
  pharmacy_xy,
  max_destinations,
  workers
) {
  if (nrow(candidate_dt) == 0L) return(empty_routes())

  route_input <- merge(
    unique(candidate_dt[, .(GEOID, AddressKey)]),
    tract_xy,
    by = "GEOID",
    all.x = TRUE,
    sort = FALSE
  )
  route_input <- merge(
    route_input,
    pharmacy_xy[, .(AddressKey, route_coord)],
    by = "AddressKey",
    all.x = TRUE,
    sort = FALSE
  )
  route_input <- route_input[
    !is.na(src_lon) & !is.na(src_lat) & !is.na(route_coord)
  ]

  if (nrow(route_input) == 0L) return(empty_routes())

  tract_jobs <- split(
    route_input,
    by = "GEOID",
    keep.by = TRUE,
    sorted = FALSE
  )

  routed <- parallel::mclapply(
    tract_jobs,
    FUN = route_one_tract,
    max_destinations = max_destinations,
    mc.cores = workers,
    mc.preschedule = TRUE,
    mc.set.seed = FALSE
  )

  rbindlist(routed, use.names = TRUE, fill = TRUE)
}

# Retain the nearest n pharmacies by driving distance, using time as the
# secondary ordering criterion. Ties at the cutoff are retained.
keep_nearest <- function(routes, n = nearest_n) {
  if (nrow(routes) == 0L) return(empty_routes())

  routes <- copy(routes)
  routes[, route_rank := frankv(
    .SD,
    cols = c("distance_driving_meters", "time_driving_min"),
    ties.method = "min"
  ), by = GEOID]

  routes[route_rank <= n][, route_rank := NULL]
}

# Write one final RDS partition and append it to the combined CSV.
#
# Only the four routing fields below are persisted. No classification or
# indicator columns are added to either the RDS partitions or the CSV.
write_final_part <- function(
  part,
  output_csv,
  final_rds_dir,
  part_number,
  csv_started
) {
  if (nrow(part) == 0L) {
    return(list(
      part_number = part_number,
      csv_started = csv_started,
      file = NA_character_,
      n_rows = 0L,
      geoids = character()
    ))
  }

  part <- unique(
    part[
      ,
      .(
        GEOID,
        AddressKey,
        distance_driving_meters,
        time_driving_min
      )
    ],
    by = c("GEOID", "AddressKey")
  )

  setorder(
    part,
    GEOID,
    distance_driving_meters,
    time_driving_min,
    AddressKey
  )

  part_number <- part_number + 1L
  part_file <- file.path(
    final_rds_dir,
    sprintf("part_%05d.rds", part_number)
  )

  saveRDS(
    part,
    part_file,
    compress = FALSE
  )

  fwrite(
    part,
    output_csv,
    append = csv_started,
    col.names = !csv_started
  )

  list(
    part_number = part_number,
    csv_started = TRUE,
    file = part_file,
    n_rows = nrow(part),
    geoids = unique(part$GEOID)
  )
}


# Load tract centroids ####

tract_pts <- readRDS(file.path(
  geo_dir,
  "tract_2020_enviroatlas_centroids",
  "tract_2020_centroids_enviroatlas.rds"
))
tract_pts <- sf::st_transform(tract_pts, 4326)
tract_pts$GEOID <- as.character(tract_pts$GEOID)

tract_xy <- as.data.table(sf::st_coordinates(tract_pts))
tract_xy[, GEOID := tract_pts$GEOID]
setnames(tract_xy, c("X", "Y"), c("src_lon", "src_lat"))
tract_xy <- unique(
  tract_xy[!is.na(GEOID), .(GEOID, src_lon, src_lat)],
  by = "GEOID"
)

# Projected tract points are used for the 500-mile fallback buffers.
tract_join <- sf::st_transform(tract_pts[, "GEOID"], join_crs)


# Load pharmacy locations ####

pharmacy_locations <- openxlsx::read.xlsx(file.path(
  geo_dir,
  "Pharmacies",
  "PharmacyLocation",
  "Addresses_With_Lat_Long.xlsx"
)) |>
  as.data.table()

pharmacy_locations[, `:=`(
  AddressKey = as.character(AddressKey),
  latitude = as.numeric(latitude),
  longitude = as.numeric(longitude)
)]
pharmacy_locations <- unique(
  pharmacy_locations[
    !is.na(AddressKey) & !is.na(latitude) & !is.na(longitude)
  ],
  by = "AddressKey"
)

pharmacy_xy <- pharmacy_locations[, .(
  AddressKey,
  dst_lon = longitude,
  dst_lat = latitude
)]
pharmacy_xy[, route_coord := sprintf("%.6f,%.6f", dst_lon, dst_lat)]

pharmacy_pts <- sf::st_as_sf(
  pharmacy_xy,
  coords = c("dst_lon", "dst_lat"),
  crs = 4326,
  remove = FALSE
)
pharmacy_join <- sf::st_transform(pharmacy_pts, join_crs)


# Load 60-minute isochrones ####

iso60 <- readRDS(iso_file)
iso60$GEOID <- as.character(iso60$GEOID)
iso60 <- iso60[iso60$GEOID %in% tract_xy$GEOID, "GEOID"]
iso60 <- sf::st_transform(sf::st_make_valid(iso60), join_crs)


# Primary pass: all pharmacies within 60 minutes ####

message("Routing pharmacies inside the 60-minute isochrones")
primary_batches <- make_batches(nrow(iso60), tract_batch_size)
primary_files <- character(length(primary_batches))
primary_counts <- vector("list", length(primary_batches))

for (i in seq_along(primary_batches)) {
  message("  Primary batch ", i, " of ", length(primary_batches))

  origin_batch <- iso60[primary_batches[[i]], ]
  candidates <- make_candidates(origin_batch, pharmacy_join)
  message("    Candidate pairs: ", format(nrow(candidates), big.mark = ","))

  routes <- route_candidate_batch(
    candidates,
    tract_xy,
    pharmacy_xy,
    max_destinations,
    workers
  )
  within60 <- routes[time_driving_min <= max_minutes]

  primary_counts[[i]] <- within60[
    , .(n_within_60 = uniqueN(AddressKey)),
    by = GEOID
  ]

  primary_files[i] <- file.path(
    primary_temp_dir,
    sprintf("within60_%05d.rds", i)
  )
  saveRDS(within60, primary_files[i], compress = FALSE)

  rm(origin_batch, candidates, routes, within60)
  gc(verbose = FALSE)
}

within60_counts <- rbindlist(primary_counts, use.names = TRUE, fill = TRUE)
tract_counts <- merge(
  tract_xy[, .(GEOID)],
  within60_counts,
  by = "GEOID",
  all.x = TRUE,
  sort = FALSE
)
tract_counts[is.na(n_within_60), n_within_60 := 0L]

complete_geoids <- tract_counts[n_within_60 >= nearest_n, GEOID]
fallback_geoids <- tract_counts[n_within_60 < nearest_n, GEOID]

message(
  "  Tracts with at least ", nearest_n,
  " pharmacies within 60 minutes: ",
  format(length(complete_geoids), big.mark = ",")
)
message(
  "  Tracts requiring fallback: ",
  format(length(fallback_geoids), big.mark = ",")
)

rm(primary_counts, within60_counts)
gc(verbose = FALSE)


# Initialize disk-backed final output ####

output_name <- "tract_pharmacies_within60_or_nearest20_driving"
output_csv <- file.path(out_dir, paste0(output_name, ".csv"))
manifest_file <- file.path(out_dir, paste0(output_name, "_manifest.rds"))
unlink(output_csv, force = TRUE)

part_number <- 0L
csv_started <- FALSE
final_part_files <- character()
output_rows <- 0L
output_geoids <- character()

# Keep all <=60-minute routes only for tracts with at least 20 such pharmacies.
for (primary_file in primary_files) {
  part <- as.data.table(readRDS(primary_file))
  part <- part[GEOID %in% complete_geoids]

  written <- write_final_part(
    part = part,
    output_csv = output_csv,
    final_rds_dir = final_rds_dir,
    part_number = part_number,
    csv_started = csv_started
  )

  part_number <- written$part_number
  csv_started <- written$csv_started
  if (!is.na(written$file)) final_part_files <- c(final_part_files, written$file)
  output_rows <- output_rows + written$n_rows
  output_geoids <- c(output_geoids, written$geoids)

  rm(part, written)
  gc(verbose = FALSE)
}

# Primary temporary files are no longer needed.
unlink(primary_temp_dir, recursive = TRUE, force = TRUE)


# Fallback pass: nearest 20 within 500 miles ####

fallback_points <- tract_join[tract_join$GEOID %in% fallback_geoids, ]
fallback_batches <- make_batches(nrow(fallback_points), tract_batch_size)
fallback_counts <- vector("list", length(fallback_batches))

if (length(fallback_batches) > 0L) {
  message("Routing pharmacies inside the 500-mile fallback buffers")
}

for (i in seq_along(fallback_batches)) {
  message("  Fallback batch ", i, " of ", length(fallback_batches))

  # Construct only the current batch of very large 500-mile polygons.
  fallback_buffers <- sf::st_buffer(
    fallback_points[fallback_batches[[i]], ],
    dist = fallback_miles * 1609.344
  )

  candidates <- make_candidates(fallback_buffers, pharmacy_join)
  message("    Candidate pairs: ", format(nrow(candidates), big.mark = ","))

  routes <- route_candidate_batch(
    candidates,
    tract_xy,
    pharmacy_xy,
    max_destinations,
    workers
  )
  nearest20 <- keep_nearest(routes, nearest_n)
  fallback_counts[[i]] <- nearest20[, .N, by = GEOID]

  written <- write_final_part(
    part = nearest20,
    output_csv = output_csv,
    final_rds_dir = final_rds_dir,
    part_number = part_number,
    csv_started = csv_started
  )

  part_number <- written$part_number
  csv_started <- written$csv_started
  if (!is.na(written$file)) final_part_files <- c(final_part_files, written$file)
  output_rows <- output_rows + written$n_rows
  output_geoids <- c(output_geoids, written$geoids)

  rm(fallback_buffers, candidates, routes, nearest20, written)
  gc(verbose = FALSE)
}

fallback_counts <- rbindlist(fallback_counts, use.names = TRUE, fill = TRUE)
output_geoids <- unique(output_geoids)

# Save a lightweight manifest rather than loading all RDS partitions into RAM.
manifest <- list(
  created = Sys.time(),
  csv_file = output_csv,
  rds_part_directory = final_rds_dir,
  rds_part_files = final_part_files,
  complete_geoids = complete_geoids,
  fallback_geoids = fallback_geoids,
  parameters = list(
    max_minutes = max_minutes,
    nearest_n = nearest_n,
    fallback_miles = fallback_miles,
    tract_batch_size = tract_batch_size,
    max_destinations = max_destinations,
    workers = workers
  )
)
saveRDS(manifest, manifest_file)


# Report completion statistics ####

n_short_fallback <- if (nrow(fallback_counts) == 0L) {
  0L
} else {
  fallback_counts[N < nearest_n, .N]
}

message("Finished")
message("  Output rows: ", format(output_rows, big.mark = ","))
message("  Output tracts: ", format(length(output_geoids), big.mark = ","))
message(
  "  Tracts using all pharmacies within 60 minutes: ",
  format(length(complete_geoids), big.mark = ",")
)
message(
  "  Tracts assigned to the nearest-20 fallback: ",
  format(length(fallback_geoids), big.mark = ",")
)
message(
  "  Fallback tracts with fewer than ", nearest_n,
  " successfully routed pharmacies: ",
  format(n_short_fallback, big.mark = ",")
)
message(
  "  Tracts with no routed pharmacies: ",
  format(length(setdiff(tract_xy$GEOID, output_geoids)), big.mark = ",")
)
message("  Combined CSV: ", output_csv)
message("  Partitioned RDS directory: ", final_rds_dir)
message("  Manifest: ", manifest_file)

# To create one RDS later, preferably after stopping OSRM or on a machine with
# more free RAM:
#
# result <- rbindlist(lapply(manifest$rds_part_files, readRDS))
# saveRDS(
#   as.data.frame(result),
#   file.path(out_dir, paste0(output_name, ".rds"))
# )





# library(data.table)

# csv_file <- file.path(
#   Sys.getenv("SCRATCH_DIR"),
#   "Data", "Geo", "USA",
#   "network_distances",
#   "tract_pharmacies_within60_or_nearest20_driving",
#   "tract_pharmacies_within60_or_nearest20_driving.csv"
# )

# temp_file <- paste0(csv_file, ".tmp")

# # Read only the four fields that should be retained.
# routes <- fread(
#   csv_file,
#   select = c(
#     "GEOID",
#     "AddressKey",
#     "distance_driving_meters",
#     "time_driving_min"
#   ),
#   colClasses = list(
#     character = c("GEOID", "AddressKey"),
#     numeric = c(
#       "distance_driving_meters",
#       "time_driving_min"
#     )
#   )
# )

# # Write the reduced data to a temporary file first.
# fwrite(
#   routes,
#   temp_file
# )

# # Replace the original only after the new file has been written successfully.
# if (!file.remove(csv_file)) {
#   stop("Could not remove the original CSV.")
# }

# if (!file.rename(temp_file, csv_file)) {
#   stop("Could not rename the temporary CSV to the original filename.")
# }

# rm(routes)
# gc()

# message("Finished: ", csv_file)