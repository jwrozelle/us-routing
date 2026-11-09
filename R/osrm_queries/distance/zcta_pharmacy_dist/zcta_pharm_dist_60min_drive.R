# =============================================================================
# Find pharmacies accessible from each 2020 ZCTA centroid by driving
#
# For each ZCTA:
#   1. route every pharmacy inside its 60-minute driving isochrone;
#   2. retain every pharmacy with a confirmed OSRM time <= 60 minutes;
#   3. if fewer than 20 are found, search within a 500-mile straight-line
#      buffer and retain the nearest 20 by driving distance.
#
# Only ZCTAs present in the completed 60-minute isochrone file are processed.
# ZCTAs previously excluded during isochrone generation remain excluded.
#
# Memory approach:
#   - process only a small batch of ZCTAs at a time;
#   - use parallel::mclapply(), which uses forked workers on Ubuntu;
#   - save final results in RDS partitions and append them to one CSV.
#
# Final persisted output contains only:
#   - zcta_geoid20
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
  "zcta_2020_osrm_isochrones_driving_outer",
  "zcta_isochrones_driving_outer_60min.rds"
)

out_dir <- file.path(
  geo_dir,
  "network_distances",
  "zcta_pharmacies_within60_or_nearest20_driving"
)

if (!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
}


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

zcta_batch_size <- 100L
max_destinations <- 50L
workers <- 20L


# Helper functions ####

empty_routes <- function() {
  data.table(
    zcta_geoid20 = character(),
    AddressKey = character(),
    distance_driving_meters = numeric(),
    time_driving_min = numeric()
  )
}


make_batches <- function(n_rows, batch_size) {
  if (n_rows == 0L) return(list())

  split(
    seq_len(n_rows),
    ceiling(seq_len(n_rows) / batch_size)
  )
}


make_candidates <- function(origin_sf, pharmacy_sf) {
  hits <- sf::st_intersects(origin_sf, pharmacy_sf)
  n_hits <- lengths(hits)

  if (sum(n_hits) == 0L) {
    return(data.table(
      zcta_geoid20 = character(),
      AddressKey = character()
    ))
  }

  unique(data.table(
    zcta_geoid20 = rep(
      as.character(origin_sf$zcta_geoid20),
      n_hits
    ),
    AddressKey = as.character(
      pharmacy_sf$AddressKey[unlist(hits)]
    )
  ))
}


query_osrm_chunk <- function(src_dt, dst_dt) {
  dst_map <- unique(
    dst_dt[, .(AddressKey, route_coord)]
  )

  dst_unique <- unique(
    dst_map[, .(route_coord)]
  )

  dst_unique[, c("dst_lon", "dst_lat") := tstrsplit(
    route_coord,
    ",",
    fixed = TRUE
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

  src_sf$id <- src_dt$zcta_geoid20
  dst_sf$id <- dst_unique$route_id

  tab <- tryCatch(
    suppressWarnings(
      osrm::osrmTable(
        src = src_sf,
        dst = dst_sf,
        measure = c("duration", "distance")
      )
    ),
    error = function(e) NULL
  )

  if (
    is.null(tab) ||
    is.null(tab$durations) ||
    is.null(tab$distances)
  ) {
    return(empty_routes())
  }

  durations <- as.numeric(tab$durations[1, ])
  distances <- as.numeric(tab$distances[1, ])

  if (
    length(durations) != nrow(dst_unique) ||
    length(distances) != nrow(dst_unique)
  ) {
    return(empty_routes())
  }

  routed_unique <- data.table(
    route_coord = dst_unique$route_coord,
    distance_driving_meters = distances,
    time_driving_min = durations
  )

  merge(
    dst_map,
    routed_unique,
    by = "route_coord",
    sort = FALSE
  )[
    !is.na(distance_driving_meters) &
      !is.na(time_driving_min),
    .(
      zcta_geoid20 = src_dt$zcta_geoid20[1],
      AddressKey,
      distance_driving_meters,
      time_driving_min
    )
  ]
}


route_one_zcta <- function(zcta_input, max_destinations) {
  tryCatch({
    src_dt <- unique(
      zcta_input[, .(
        zcta_geoid20,
        src_lon,
        src_lat
      )]
    )

    unique_coords <- unique(zcta_input$route_coord)

    coord_chunks <- split(
      unique_coords,
      ceiling(seq_along(unique_coords) / max_destinations)
    )

    zcta_routes <- lapply(coord_chunks, function(coords) {
      dst_dt <- zcta_input[
        route_coord %in% coords,
        .(AddressKey, route_coord)
      ]

      query_osrm_chunk(
        src_dt,
        dst_dt
      )
    })

    unique(
      rbindlist(
        zcta_routes,
        use.names = TRUE,
        fill = TRUE
      ),
      by = c("zcta_geoid20", "AddressKey")
    )
  }, error = function(e) {
    empty_routes()
  })
}


route_candidate_batch <- function(
  candidate_dt,
  zcta_xy,
  pharmacy_xy,
  max_destinations,
  workers
) {
  if (nrow(candidate_dt) == 0L) {
    return(empty_routes())
  }

  route_input <- merge(
    unique(
      candidate_dt[, .(
        zcta_geoid20,
        AddressKey
      )]
    ),
    zcta_xy,
    by = "zcta_geoid20",
    all.x = TRUE,
    sort = FALSE
  )

  route_input <- merge(
    route_input,
    pharmacy_xy[, .(
      AddressKey,
      route_coord
    )],
    by = "AddressKey",
    all.x = TRUE,
    sort = FALSE
  )

  route_input <- route_input[
    !is.na(src_lon) &
      !is.na(src_lat) &
      !is.na(route_coord)
  ]

  if (nrow(route_input) == 0L) {
    return(empty_routes())
  }

  zcta_jobs <- split(
    route_input,
    by = "zcta_geoid20",
    keep.by = TRUE,
    sorted = FALSE
  )

  routed <- parallel::mclapply(
    zcta_jobs,
    FUN = route_one_zcta,
    max_destinations = max_destinations,
    mc.cores = workers,
    mc.preschedule = TRUE,
    mc.set.seed = FALSE
  )

  rbindlist(
    routed,
    use.names = TRUE,
    fill = TRUE
  )
}


keep_nearest <- function(routes, n = nearest_n) {
  if (nrow(routes) == 0L) {
    return(empty_routes())
  }

  routes <- copy(routes)

  routes[, route_rank := frankv(
    .SD,
    cols = c(
      "distance_driving_meters",
      "time_driving_min"
    ),
    ties.method = "min"
  ), by = zcta_geoid20]

  routes[
    route_rank <= n
  ][
    , route_rank := NULL
  ]
}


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
        zcta_geoid20,
        AddressKey,
        distance_driving_meters,
        time_driving_min
      )
    ],
    by = c(
      "zcta_geoid20",
      "AddressKey"
    )
  )

  setorder(
    part,
    zcta_geoid20,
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
    geoids = unique(part$zcta_geoid20)
  )
}


# Load ZCTA centroids ####

zcta_pts <- readRDS(
  file.path(
    geo_dir,
    "zcta_2020_enviroatlas_centroids",
    "zcta_2020_centroids_enviroatlas.rds"
  )
)

zcta_pts <- sf::st_transform(
  zcta_pts,
  4326
)

zcta_pts$zcta_geoid20 <- as.character(
  zcta_pts$zcta_geoid20
)

zcta_xy <- as.data.table(
  sf::st_coordinates(zcta_pts)
)

zcta_xy[, zcta_geoid20 := zcta_pts$zcta_geoid20]

setnames(
  zcta_xy,
  c("X", "Y"),
  c("src_lon", "src_lat")
)

zcta_xy <- unique(
  zcta_xy[
    !is.na(zcta_geoid20),
    .(
      zcta_geoid20,
      src_lon,
      src_lat
    )
  ],
  by = "zcta_geoid20"
)

zcta_join <- sf::st_transform(
  zcta_pts[, "zcta_geoid20"],
  join_crs
)


# Load pharmacy locations ####

pharmacy_locations <- openxlsx::read.xlsx(
  file.path(
    geo_dir,
    "Pharmacies",
    "PharmacyLocation",
    "Addresses_With_Lat_Long.xlsx"
  )
) |>
  as.data.table()


pharmacy_locations[, `:=`(
  AddressKey = as.character(AddressKey),
  latitude = as.numeric(latitude),
  longitude = as.numeric(longitude)
)]

pharmacy_locations <- unique(
  pharmacy_locations[
    !is.na(AddressKey) &
      !is.na(latitude) &
      !is.na(longitude)
  ],
  by = "AddressKey"
)

pharmacy_xy <- pharmacy_locations[, .(
  AddressKey,
  dst_lon = longitude,
  dst_lat = latitude
)]

pharmacy_xy[, route_coord := sprintf(
  "%.6f,%.6f",
  dst_lon,
  dst_lat
)]

pharmacy_pts <- sf::st_as_sf(
  pharmacy_xy,
  coords = c("dst_lon", "dst_lat"),
  crs = 4326,
  remove = FALSE
)

pharmacy_join <- sf::st_transform(
  pharmacy_pts,
  join_crs
)


# Load 60-minute ZCTA isochrones ####

iso60 <- readRDS(iso_file)

iso60$zcta_geoid20 <- as.character(
  iso60$zcta_geoid20
)

iso60 <- iso60[
  iso60$zcta_geoid20 %in% zcta_xy$zcta_geoid20,
  "zcta_geoid20"
]

iso60 <- sf::st_transform(
  sf::st_make_valid(iso60),
  join_crs
)

eligible_geoids <- unique(
  iso60$zcta_geoid20
)

message(
  "Eligible ZCTAs with 60-minute isochrones: ",
  format(length(eligible_geoids), big.mark = ",")
)

# Restrict all subsequent processing to ZCTAs for which the
# 60-minute isochrone was successfully generated.
zcta_xy <- zcta_xy[
  zcta_geoid20 %in% eligible_geoids
]

zcta_join <- zcta_join[
  zcta_join$zcta_geoid20 %in% eligible_geoids,
]


# Primary pass: all pharmacies within 60 minutes ####

message(
  "Routing pharmacies inside the 60-minute ZCTA isochrones"
)

primary_batches <- make_batches(
  nrow(iso60),
  zcta_batch_size
)

primary_files <- character(
  length(primary_batches)
)

primary_counts <- vector(
  "list",
  length(primary_batches)
)

for (i in seq_along(primary_batches)) {

  message(
    "  Primary batch ",
    i,
    " of ",
    length(primary_batches)
  )

  origin_batch <- iso60[
    primary_batches[[i]],
  ]

  candidates <- make_candidates(
    origin_batch,
    pharmacy_join
  )

  message(
    "    Candidate pairs: ",
    format(nrow(candidates), big.mark = ",")
  )

  routes <- route_candidate_batch(
    candidates,
    zcta_xy,
    pharmacy_xy,
    max_destinations,
    workers
  )

  within60 <- routes[
    time_driving_min <= max_minutes
  ]

  primary_counts[[i]] <- within60[
    ,
    .(
      n_within_60 = uniqueN(AddressKey)
    ),
    by = zcta_geoid20
  ]

  primary_files[i] <- file.path(
    primary_temp_dir,
    sprintf("within60_%05d.rds", i)
  )

  saveRDS(
    within60,
    primary_files[i],
    compress = FALSE
  )

  rm(
    origin_batch,
    candidates,
    routes,
    within60
  )

  gc(verbose = FALSE)
}

within60_counts <- rbindlist(
  primary_counts,
  use.names = TRUE,
  fill = TRUE
)

zcta_counts <- merge(
  zcta_xy[, .(zcta_geoid20)],
  within60_counts,
  by = "zcta_geoid20",
  all.x = TRUE,
  sort = FALSE
)

zcta_counts[
  is.na(n_within_60),
  n_within_60 := 0L
]

complete_geoids <- zcta_counts[
  n_within_60 >= nearest_n,
  zcta_geoid20
]

fallback_geoids <- zcta_counts[
  n_within_60 < nearest_n,
  zcta_geoid20
]

message(
  "  ZCTAs with at least ",
  nearest_n,
  " pharmacies within 60 minutes: ",
  format(length(complete_geoids), big.mark = ",")
)

message(
  "  ZCTAs requiring fallback: ",
  format(length(fallback_geoids), big.mark = ",")
)

rm(
  primary_counts,
  within60_counts
)

gc(verbose = FALSE)


# Initialize disk-backed final output ####

output_name <- "zcta_pharmacies_within60_or_nearest20_driving"

output_csv <- file.path(
  out_dir,
  paste0(output_name, ".csv")
)

manifest_file <- file.path(
  out_dir,
  paste0(output_name, "_manifest.rds")
)

unlink(
  output_csv,
  force = TRUE
)

part_number <- 0L
csv_started <- FALSE
final_part_files <- character()
output_rows <- 0L
output_geoids <- character()


# Write primary results ####

for (primary_file in primary_files) {

  part <- as.data.table(
    readRDS(primary_file)
  )

  part <- part[
    zcta_geoid20 %in% complete_geoids
  ]

  written <- write_final_part(
    part = part,
    output_csv = output_csv,
    final_rds_dir = final_rds_dir,
    part_number = part_number,
    csv_started = csv_started
  )

  part_number <- written$part_number
  csv_started <- written$csv_started

  if (!is.na(written$file)) {
    final_part_files <- c(
      final_part_files,
      written$file
    )
  }

  output_rows <- output_rows + written$n_rows

  output_geoids <- c(
    output_geoids,
    written$geoids
  )

  rm(
    part,
    written
  )

  gc(verbose = FALSE)
}

unlink(
  primary_temp_dir,
  recursive = TRUE,
  force = TRUE
)


# Fallback pass: nearest 20 within 500 miles ####

fallback_points <- zcta_join[
  zcta_join$zcta_geoid20 %in% fallback_geoids,
]

fallback_batches <- make_batches(
  nrow(fallback_points),
  zcta_batch_size
)

fallback_counts <- vector(
  "list",
  length(fallback_batches)
)

if (length(fallback_batches) > 0L) {
  message(
    "Routing pharmacies inside the 500-mile fallback buffers"
  )
}

for (i in seq_along(fallback_batches)) {

  message(
    "  Fallback batch ",
    i,
    " of ",
    length(fallback_batches)
  )

  fallback_buffers <- sf::st_buffer(
    fallback_points[
      fallback_batches[[i]],
    ],
    dist = fallback_miles * 1609.344
  )

  candidates <- make_candidates(
    fallback_buffers,
    pharmacy_join
  )

  message(
    "    Candidate pairs: ",
    format(nrow(candidates), big.mark = ",")
  )

  routes <- route_candidate_batch(
    candidates,
    zcta_xy,
    pharmacy_xy,
    max_destinations,
    workers
  )

  nearest20 <- keep_nearest(
    routes,
    nearest_n
  )

  fallback_counts[[i]] <- nearest20[
    ,
    .N,
    by = zcta_geoid20
  ]

  written <- write_final_part(
    part = nearest20,
    output_csv = output_csv,
    final_rds_dir = final_rds_dir,
    part_number = part_number,
    csv_started = csv_started
  )

  part_number <- written$part_number
  csv_started <- written$csv_started

  if (!is.na(written$file)) {
    final_part_files <- c(
      final_part_files,
      written$file
    )
  }

  output_rows <- output_rows + written$n_rows

  output_geoids <- c(
    output_geoids,
    written$geoids
  )

  rm(
    fallback_buffers,
    candidates,
    routes,
    nearest20,
    written
  )

  gc(verbose = FALSE)
}

fallback_counts <- rbindlist(
  fallback_counts,
  use.names = TRUE,
  fill = TRUE
)

output_geoids <- unique(
  output_geoids
)


# Save manifest ####

manifest <- list(
  created = Sys.time(),
  csv_file = output_csv,
  rds_part_directory = final_rds_dir,
  rds_part_files = final_part_files,
  eligible_geoids = eligible_geoids,
  complete_geoids = complete_geoids,
  fallback_geoids = fallback_geoids,
  parameters = list(
    max_minutes = max_minutes,
    nearest_n = nearest_n,
    fallback_miles = fallback_miles,
    zcta_batch_size = zcta_batch_size,
    max_destinations = max_destinations,
    workers = workers
  )
)

saveRDS(
  manifest,
  manifest_file
)


# Report completion statistics ####

n_short_fallback <- if (
  nrow(fallback_counts) == 0L
) {
  0L
} else {
  fallback_counts[
    N < nearest_n,
    .N
  ]
}

message("Finished")

message(
  "  Output rows: ",
  format(output_rows, big.mark = ",")
)

message(
  "  Output ZCTAs: ",
  format(length(output_geoids), big.mark = ",")
)

message(
  "  Eligible ZCTAs: ",
  format(length(eligible_geoids), big.mark = ",")
)

message(
  "  ZCTAs using all pharmacies within 60 minutes: ",
  format(length(complete_geoids), big.mark = ",")
)

message(
  "  ZCTAs assigned to the nearest-20 fallback: ",
  format(length(fallback_geoids), big.mark = ",")
)

message(
  "  Fallback ZCTAs with fewer than ",
  nearest_n,
  " successfully routed pharmacies: ",
  format(n_short_fallback, big.mark = ",")
)

message(
  "  Eligible ZCTAs with no routed pharmacies: ",
  format(
    length(
      setdiff(
        eligible_geoids,
        output_geoids
      )
    ),
    big.mark = ","
  )
)

message(
  "  Combined CSV: ",
  output_csv
)

message(
  "  Partitioned RDS directory: ",
  final_rds_dir
)

message(
  "  Manifest: ",
  manifest_file
)


# # Optional: combine RDS partitions later ####
# manifest <- readRDS(manifest_file)


# result <- rbindlist(
#   lapply(
#     manifest$rds_part_files,
#     readRDS
#   )
# )

# saveRDS(
#   as.data.frame(result),
#   file.path(
#     out_dir,
#     paste0(output_name, ".rds")
#   )
# )