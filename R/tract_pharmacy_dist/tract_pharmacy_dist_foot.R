# Set environment ####
library(data.table)
library(openxlsx)
library(sf)
library(osrm)
library(future)
library(future.apply)

sf::sf_use_s2(TRUE)

osrm_server <- "http://127.0.0.1:5001"
osrm_profile <- "foot"

options(
  osrm.server = paste0(osrm_server, "/"),
  osrm.profile = osrm_profile,
  future.globals.maxSize = 8 * 1024^3
)

scratch_dir <- Sys.getenv("SCRATCH_DIR")
geo_directory <- file.path(scratch_dir, "Data", "Geo", "USA")

# Use the existing driving isochrones only to identify candidate pharmacies.
# Final distance/time estimates are still routed with the foot OSRM profile.
iso_dir <- file.path(
  geo_directory,
  "tract_2020_osrm_isochrones_driving_outer"
)

out_dir <- file.path(
  geo_directory,
  "network_distances",
  "tract_nearest20_pharmacies_foot"
)

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

nearest_n <- 20
iso_minutes <- c(5, 10, 15, 20, 25, 30, 60)

join_crs <- 9311

future::plan(
  future::multicore,
  workers = max(1L, min(8L, parallel::detectCores() - 2L))
)

empty_route.dt <- data.table(
  GEOID = character(),
  AddressKey = character(),
  distance_walking_miles = numeric(),
  time_walking_min = numeric()
)

chunk_vec <- function(x, n) {
  split(x, ceiling(seq_along(x) / n))
}

nearest_keep_ties <- function(x, n = nearest_n) {
  if (nrow(x) == 0) {
    return(copy(empty_route.dt))
  }

  x <- copy(x)
  setorder(x, GEOID, distance_walking_miles, time_walking_min, AddressKey)

  x[
    ,
    {
      if (.N <= n) {
        .SD
      } else {
        cutoff_dist <- .SD[n, distance_walking_miles]
        cutoff_time <- .SD[n, time_walking_min]

        .SD[
          distance_walking_miles < cutoff_dist |
            (
              distance_walking_miles == cutoff_dist &
                time_walking_min <= cutoff_time
            )
        ]
      }
    },
    by = GEOID
  ]
}

query_osrm_table <- function(src.dt, dst.dt) {
  if (nrow(src.dt) == 0 || nrow(dst.dt) == 0) {
    return(copy(empty_route.dt))
  }

  dst.dt <- unique(dst.dt[, .(AddressKey, route_coord)])

  dst_unique.dt <- unique(dst.dt[, .(route_coord)])
  dst_unique.dt[, c("dst_lon", "dst_lat") := tstrsplit(route_coord, ",", fixed = TRUE)]
  dst_unique.dt[, dst_lon := as.numeric(dst_lon)]
  dst_unique.dt[, dst_lat := as.numeric(dst_lat)]
  dst_unique.dt[, route_id := paste0("d", seq_len(.N))]

  src.sf <- sf::st_as_sf(
    src.dt,
    coords = c("src_lon", "src_lat"),
    crs = 4326,
    remove = FALSE
  )

  dst.sf <- sf::st_as_sf(
    dst_unique.dt,
    coords = c("dst_lon", "dst_lat"),
    crs = 4326,
    remove = FALSE
  )

  src.sf$id <- src.sf$GEOID
  dst.sf$id <- dst.sf$route_id

  tab <- tryCatch(
    osrm::osrmTable(
      src = src.sf,
      dst = dst.sf,
      measure = c("duration", "distance")
    ),
    error = function(e) NULL
  )

  if (
    is.null(tab) ||
      is.null(tab$durations) ||
      is.null(tab$distances)
  ) {
    return(copy(empty_route.dt))
  }

  duration_vec <- as.numeric(tab$durations[1, ])
  distance_vec <- as.numeric(tab$distances[1, ])

  if (
    length(duration_vec) != nrow(dst_unique.dt) ||
      length(distance_vec) != nrow(dst_unique.dt)
  ) {
    return(copy(empty_route.dt))
  }

  routed_unique.dt <- data.table(
    route_coord = dst_unique.dt$route_coord,
    time_walking_min = duration_vec,
    distance_walking_miles = distance_vec * 0.621371
  )

  routed.dt <- merge(
    dst.dt,
    routed_unique.dt,
    by = "route_coord",
    all.x = TRUE
  )

  routed.dt <- routed.dt[
    !is.na(distance_walking_miles) &
      !is.na(time_walking_min)
  ]

  if (nrow(routed.dt) == 0) {
    return(copy(empty_route.dt))
  }

  routed.dt[, .(
    GEOID = src.dt$GEOID[1],
    AddressKey,
    distance_walking_miles,
    time_walking_min
  )]
}

route_candidates <- function(cand.dt, max_dst = 50) {
  cand.dt <- unique(cand.dt[, .(GEOID, AddressKey)])

  cand.dt <- merge(cand.dt, tract_xy.dt, by = "GEOID", all.x = TRUE)
  cand.dt <- merge(cand.dt, pharm_xy.dt, by = "AddressKey", all.x = TRUE)

  cand.dt <- cand.dt[
    !is.na(src_lon) & !is.na(src_lat) &
      !is.na(route_coord)
  ]

  if (nrow(cand.dt) == 0) {
    return(copy(empty_route.dt))
  }

  cand.dt <- cand.dt[, .(
    GEOID,
    AddressKey,
    src_lon,
    src_lat,
    route_coord
  )]

  geoid_vec <- unique(cand.dt$GEOID)

  routed.list <- future.apply::future_lapply(geoid_vec, function(g) {
    cand_i <- cand.dt[GEOID == g]

    src.dt <- unique(cand_i[, .(
      GEOID,
      src_lon,
      src_lat
    )])

    coord_chunks <- chunk_vec(unique(cand_i$route_coord), max_dst)

    tract_routes.list <- lapply(coord_chunks, function(coords_i) {
      dst.dt <- unique(cand_i[route_coord %in% coords_i, .(
        AddressKey,
        route_coord
      )])

      query_osrm_table(src.dt, dst.dt)
    })

    warnings()

    tract_routes.dt <- rbindlist(
      tract_routes.list,
      use.names = TRUE,
      fill = TRUE
    )

    tract_routes.dt <- tract_routes.dt[
      !is.na(distance_walking_miles) &
        !is.na(time_walking_min)
    ]

    nearest_keep_ties(tract_routes.dt, nearest_n)
  })

  rbindlist(routed.list, use.names = TRUE, fill = TRUE)
}

warnings()

# Load data ####
## Tract centroids ####
tract_pts.sf <- readRDS(file.path(
  geo_directory,
  "tract_2020_enviroatlas_centroids",
  "tract_2020_centroids_enviroatlas.rds"
))

tract_pts.sf <- sf::st_transform(tract_pts.sf, 4326)
tract_pts.sf$GEOID <- as.character(tract_pts.sf$GEOID)

tract_xy.dt <- as.data.table(sf::st_coordinates(tract_pts.sf))
tract_xy.dt[, GEOID := tract_pts.sf$GEOID]
setnames(tract_xy.dt, c("X", "Y"), c("src_lon", "src_lat"))
tract_xy.dt <- tract_xy.dt[, .(GEOID, src_lon, src_lat)]
tract_xy.dt <- tract_xy.dt[!is.na(GEOID)]

tract_join.sf <- sf::st_transform(tract_pts.sf[, "GEOID"], join_crs)

## Pharmacy locations ####
pharmacyLoc.dt <- openxlsx::read.xlsx(file.path(
  geo_directory,
  "Pharmacies",
  "PharmacyLocation",
  "Addresses_With_Lat_Long.xlsx"
)) |>
  as.data.table()

pharmacyLoc.dt[, AddressKey := as.character(AddressKey)]
pharmacyLoc.dt[, latitude := as.numeric(latitude)]
pharmacyLoc.dt[, longitude := as.numeric(longitude)]

pharmacyLoc.dt <- pharmacyLoc.dt[
  !is.na(AddressKey) &
    !is.na(latitude) &
    !is.na(longitude)
]

pharmacyLoc.dt <- pharmacyLoc.dt[!duplicated(AddressKey)]

pharm_xy.dt <- pharmacyLoc.dt[, .(
  AddressKey,
  dst_lon = longitude,
  dst_lat = latitude
)]

pharm_xy.dt[, route_coord := sprintf("%.6f,%.6f", dst_lon, dst_lat)]

pharm.sf <- sf::st_as_sf(
  pharm_xy.dt,
  coords = c("dst_lon", "dst_lat"),
  crs = 4326,
  remove = FALSE
)

pharm_join.sf <- sf::st_transform(pharm.sf, join_crs)

## Driving isochrones used as candidate filters ####
iso.list <- lapply(iso_minutes, function(m) {
  x <- readRDS(file.path(
    iso_dir,
    paste0("tract_isochrones_driving_outer_", m, "min_excluding_failed.rds")
  ))

  warnings()

  x$GEOID <- as.character(x$GEOID)
  x <- x[, "GEOID"]
  x <- sf::st_make_valid(x)
  x <- sf::st_transform(x, join_crs)

  x
})

warnings()

names(iso.list) <- as.character(iso_minutes)

# Identify candidate pharmacies using driving isochrones, then route by foot ####
remaining_tracts <- tract_xy.dt$GEOID
nearest20.list <- list()

for (m in iso_minutes) {
  message("Checking ", m, " minute driving isochrones as candidate filters")
  message("  Remaining tracts at start: ", format(length(remaining_tracts), big.mark = ","))

  iso.sf <- iso.list[[as.character(m)]]
  iso.sf <- iso.sf[iso.sf$GEOID %chin% remaining_tracts, ]

  if (nrow(iso.sf) == 0) {
    message("  No tracts left for this stage")
    next
  }

  hits <- sf::st_intersects(iso.sf, pharm_join.sf)
  n_hits <- lengths(hits)

  eligible_idx <- which(n_hits >= nearest_n)

  message("  Tracts with at least ", nearest_n, " candidate pharmacies: ", format(length(eligible_idx), big.mark = ","))

  if (length(eligible_idx) == 0) {
    next
  }

  cand.dt <- data.table(
    GEOID = rep(iso.sf$GEOID[eligible_idx], n_hits[eligible_idx]),
    pharm_index = unlist(hits[eligible_idx], use.names = FALSE)
  )

  cand.dt[, AddressKey := pharm_join.sf$AddressKey[pharm_index]]
  cand.dt[, pharm_index := NULL]

  routed.dt <- route_candidates(cand.dt)
  routed.dt <- nearest_keep_ties(routed.dt, nearest_n)
  routed.dt <- routed.dt[, if (.N >= nearest_n) .SD, by = GEOID]

  message("  Tracts completed after foot routing: ", format(uniqueN(routed.dt$GEOID), big.mark = ","))

  if (nrow(routed.dt) == 0) {
    next
  }

  nearest20.list[[paste0(m, "min_driving_iso_filter")]] <- routed.dt
  remaining_tracts <- setdiff(remaining_tracts, unique(routed.dt$GEOID))

  message("  Remaining tracts after stage: ", format(length(remaining_tracts), big.mark = ","))
}

# For remaining tracts, use straight-line buffers to identify candidate pharmacies ####
for (buffer_miles in c(50, 100, 500)) {
  message("Checking ", buffer_miles, " mile buffers")
  message("  Remaining tracts at start: ", format(length(remaining_tracts), big.mark = ","))

  if (length(remaining_tracts) == 0) {
    break
  }

  tract_buffer.sf <- tract_join.sf[tract_join.sf$GEOID %chin% remaining_tracts, ]

  if (nrow(tract_buffer.sf) == 0) {
    message("  No tracts left for this stage")
    next
  }

  tract_buffer.sf <- sf::st_buffer(
    tract_buffer.sf,
    dist = buffer_miles * 1609.344
  )

  hits <- sf::st_intersects(tract_buffer.sf, pharm_join.sf)
  n_hits <- lengths(hits)

  if (buffer_miles %in% c(50, 100)) {
    eligible_idx <- which(n_hits >= nearest_n)
  } else {
    eligible_idx <- which(n_hits > 0)
  }

  message("  Tracts with enough candidate pharmacies: ", format(length(eligible_idx), big.mark = ","))

  if (length(eligible_idx) == 0) {
    next
  }

  cand.dt <- data.table(
    GEOID = rep(tract_buffer.sf$GEOID[eligible_idx], n_hits[eligible_idx]),
    pharm_index = unlist(hits[eligible_idx], use.names = FALSE)
  )

  cand.dt[, AddressKey := pharm_join.sf$AddressKey[pharm_index]]
  cand.dt[, pharm_index := NULL]

  routed.dt <- route_candidates(cand.dt)
  routed.dt <- nearest_keep_ties(routed.dt, nearest_n)

  if (buffer_miles %in% c(50, 100)) {
    routed.dt <- routed.dt[, if (.N >= nearest_n) .SD, by = GEOID]
  } else {
    routed.dt <- routed.dt[, if (.N > 0) .SD, by = GEOID]
  }

  message("  Tracts completed after foot routing: ", format(uniqueN(routed.dt$GEOID), big.mark = ","))

  if (nrow(routed.dt) == 0) {
    next
  }

  nearest20.list[[paste0(buffer_miles, "mile")]] <- routed.dt
  remaining_tracts <- setdiff(remaining_tracts, unique(routed.dt$GEOID))

  message("  Remaining tracts after stage: ", format(length(remaining_tracts), big.mark = ","))
}

# Save output ####
if (length(nearest20.list) == 0) {
  nearest20.dt <- copy(empty_route.dt)
} else {
  nearest20.dt <- rbindlist(nearest20.list, use.names = TRUE, fill = TRUE)
}

nearest20.dt <- nearest20.dt[, .(
  GEOID,
  AddressKey,
  distance_walking_miles,
  time_walking_min
)]

setorder(nearest20.dt, GEOID, distance_walking_miles, time_walking_min, AddressKey)

nearest20.df <- as.data.frame(nearest20.dt)

saveRDS(
  nearest20.df,
  file.path(out_dir, "tract_nearest20_pharmacies_foot.rds")
)

fwrite(
  nearest20.dt,
  file.path(out_dir, "tract_nearest20_pharmacies_foot.csv")
)

message("Finished")
message("  Output rows: ", format(nrow(nearest20.dt), big.mark = ","))
message("  Output tracts: ", format(uniqueN(nearest20.dt$GEOID), big.mark = ","))
message("  Tracts with more than ", nearest_n, " rows: ",
        format(nearest20.dt[, .N, by = GEOID][N > nearest_n, .N], big.mark = ","))
message("  Dropped tracts with no routed pharmacies: ", format(length(remaining_tracts), big.mark = ","))




