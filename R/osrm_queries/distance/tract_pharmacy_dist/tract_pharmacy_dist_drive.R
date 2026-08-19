# =============================================================================
# Find the nearest 20 pharmacies to each 2020 census-tract centroid by driving
#
# The script uses progressively larger driving isochrones to identify candidate
# pharmacies. Only tracts with at least 20 unique pharmacy candidates are sent
# to OSRM at each isochrone stage.
#
# Tracts that cannot be completed from the isochrones are retried using
# straight-line buffers of 50, 100, and 500 miles.
#
# For each completed tract, the output retains the nearest 20 pharmacies by
# driving distance, including pharmacies tied at the twentieth-place cutoff.
#
# OSRM returns:
#   - distance in meters
#   - duration in minutes
# =============================================================================


# Set environment ####

library(data.table)
library(openxlsx)
library(sf)
library(osrm)
library(future)
library(future.apply)

sf::sf_use_s2(TRUE)

osrm_server <- "http://127.0.0.1:5000"
osrm_profile <- "driving"

options(
  osrm.server = paste0(osrm_server, "/"),
  osrm.profile = osrm_profile,
  future.globals.maxSize = 8 * 1024^3
)

scratch_dir <- Sys.getenv("SCRATCH_DIR")
geo_directory <- file.path(scratch_dir, "Data", "Geo", "USA")

iso_dir <- file.path(
  geo_directory,
  "tract_2020_osrm_isochrones_driving_outer"
)

out_dir <- file.path(
  geo_directory,
  "network_distances",
  "tract_nearest20_pharmacies_driving"
)

dir.create(
  out_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

nearest_n <- 20L
iso_minutes <- c(5, 10, 15, 20, 25, 30, 60)

# Projected CRS used for spatial intersections and meter-based buffers.
join_crs <- 9311

future::plan(
  future::multicore,
  workers = max(
    1L,
    min(8L, parallel::detectCores() - 2L)
  )
)


# Helper objects and functions ####

# Standard empty result returned when OSRM does not return usable routes.
empty_route.dt <- data.table(
  GEOID = character(),
  AddressKey = character(),
  distance_driving_meters = numeric(),
  time_driving_min = numeric()
)


# Divide destination coordinates into smaller OSRM requests.
chunk_vec <- function(x, n) {
  split(
    x,
    ceiling(seq_along(x) / n)
  )
}


# Convert st_intersects() output into one row per unique tract-pharmacy pair.
#
# Counting these unique pairs ensures that the 20-pharmacy eligibility rule is
# based on unique AddressKeys rather than raw spatial-intersection rows.
candidate_pairs_from_hits <- function(
  origin_geoids,
  hits,
  pharmacy_keys
) {
  n_hits <- lengths(hits)

  if (sum(n_hits) == 0) {
    return(data.table(
      GEOID = character(),
      AddressKey = character()
    ))
  }

  cand.dt <- data.table(
    GEOID = rep(
      as.character(origin_geoids),
      n_hits
    ),
    pharm_index = unlist(
      hits,
      use.names = FALSE
    )
  )

  cand.dt[
    ,
    AddressKey := as.character(
      pharmacy_keys[pharm_index]
    )
  ]

  unique(
    cand.dt[
      ,
      .(
        GEOID,
        AddressKey
      )
    ]
  )
}


# Retain the nearest n pharmacies for each tract.
#
# Pharmacies tied with the twentieth pharmacy on both distance and travel time
# are retained, so a tract may have more than 20 output rows.
nearest_keep_ties <- function(
  x,
  n = nearest_n
) {
  if (nrow(x) == 0) {
    return(copy(empty_route.dt))
  }

  x <- copy(x)

  setorder(
    x,
    GEOID,
    distance_driving_meters,
    time_driving_min,
    AddressKey
  )

  x[
    ,
    {
      if (.N <= n) {
        .SD
      } else {
        cutoff_dist <- .SD[
          n,
          distance_driving_meters
        ]

        cutoff_time <- .SD[
          n,
          time_driving_min
        ]

        .SD[
          distance_driving_meters < cutoff_dist |
            (
              distance_driving_meters == cutoff_dist &
                time_driving_min <= cutoff_time
            )
        ]
      }
    },
    by = GEOID
  ]
}


# Query one tract centroid against one chunk of pharmacy destinations.
#
# Pharmacies at identical coordinates are sent to OSRM once. The returned route
# is then attached to every AddressKey located at that coordinate.
query_osrm_table <- function(
  src.dt,
  dst.dt
) {
  if (
    nrow(src.dt) == 0 ||
      nrow(dst.dt) == 0
  ) {
    return(copy(empty_route.dt))
  }

  dst.dt <- unique(
    dst.dt[
      ,
      .(
        AddressKey,
        route_coord
      )
    ]
  )

  dst_unique.dt <- unique(
    dst.dt[
      ,
      .(
        route_coord
      )
    ]
  )

  dst_unique.dt[
    ,
    c("dst_lon", "dst_lat") := tstrsplit(
      route_coord,
      ",",
      fixed = TRUE
    )
  ]

  dst_unique.dt[
    ,
    dst_lon := as.numeric(dst_lon)
  ]

  dst_unique.dt[
    ,
    dst_lat := as.numeric(dst_lat)
  ]

  dst_unique.dt[
    ,
    route_id := paste0(
      "d",
      seq_len(.N)
    )
  ]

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
    suppressWarnings(
      osrm::osrmTable(
        src = src.sf,
        dst = dst.sf,
        measure = c(
          "duration",
          "distance"
        )
      )
    ),
    error = function(e) {
      NULL
    }
  )

  if (
    is.null(tab) ||
      is.null(tab$durations) ||
      is.null(tab$distances)
  ) {
    return(copy(empty_route.dt))
  }

  duration_vec <- as.numeric(
    tab$durations[1, ]
  )

  distance_vec <- as.numeric(
    tab$distances[1, ]
  )

  if (
    length(duration_vec) != nrow(dst_unique.dt) ||
      length(distance_vec) != nrow(dst_unique.dt)
  ) {
    return(copy(empty_route.dt))
  }

  # osrmTable() returns duration in minutes and distance in meters.
  routed_unique.dt <- data.table(
    route_coord = dst_unique.dt$route_coord,
    time_driving_min = duration_vec,
    distance_driving_meters = distance_vec
  )

  routed.dt <- merge(
    dst.dt,
    routed_unique.dt,
    by = "route_coord",
    all.x = TRUE
  )

  routed.dt <- routed.dt[
    !is.na(distance_driving_meters) &
      !is.na(time_driving_min)
  ]

  if (nrow(routed.dt) == 0) {
    return(copy(empty_route.dt))
  }

  routed.dt[
    ,
    .(
      GEOID = src.dt$GEOID[1],
      AddressKey,
      distance_driving_meters,
      time_driving_min
    )
  ]
}


# Route all candidate pharmacies for each eligible tract.
#
# Each tract is processed separately. Destination coordinates are divided into
# chunks of at most max_dst coordinates, but all chunks are combined before the
# nearest 20 pharmacies are selected.
route_candidates <- function(
  cand.dt,
  max_dst = 50L
) {
  cand.dt <- unique(
    cand.dt[
      ,
      .(
        GEOID,
        AddressKey
      )
    ]
  )

  cand.dt <- merge(
    cand.dt,
    tract_xy.dt,
    by = "GEOID",
    all.x = TRUE
  )

  cand.dt <- merge(
    cand.dt,
    pharm_xy.dt,
    by = "AddressKey",
    all.x = TRUE
  )

  cand.dt <- cand.dt[
    !is.na(src_lon) &
      !is.na(src_lat) &
      !is.na(route_coord)
  ]

  if (nrow(cand.dt) == 0) {
    return(copy(empty_route.dt))
  }

  cand.dt <- cand.dt[
    ,
    .(
      GEOID,
      AddressKey,
      src_lon,
      src_lat,
      route_coord
    )
  ]

  geoid_vec <- unique(
    cand.dt$GEOID
  )

  routed.list <- future.apply::future_lapply(
    geoid_vec,
    function(g) {
      cand_i <- cand.dt[
        GEOID == g
      ]

      src.dt <- unique(
        cand_i[
          ,
          .(
            GEOID,
            src_lon,
            src_lat
          )
        ]
      )

      coord_chunks <- chunk_vec(
        unique(cand_i$route_coord),
        max_dst
      )

      tract_routes.list <- lapply(
        coord_chunks,
        function(coords_i) {
          dst.dt <- unique(
            cand_i[
              route_coord %in% coords_i,
              .(
                AddressKey,
                route_coord
              )
            ]
          )

          query_osrm_table(
            src.dt,
            dst.dt
          )
        }
      )

      tract_routes.dt <- rbindlist(
        tract_routes.list,
        use.names = TRUE,
        fill = TRUE
      )

      tract_routes.dt <- tract_routes.dt[
        !is.na(distance_driving_meters) &
          !is.na(time_driving_min)
      ]

      nearest_keep_ties(
        tract_routes.dt,
        nearest_n
      )
    }
  )

  rbindlist(
    routed.list,
    use.names = TRUE,
    fill = TRUE
  )
}


# Load data ####

## Tract centroids ####

tract_pts.sf <- readRDS(
  file.path(
    geo_directory,
    "tract_2020_enviroatlas_centroids",
    "tract_2020_centroids_enviroatlas.rds"
  )
)

# OSRM requires longitude and latitude in WGS 84.
tract_pts.sf <- sf::st_transform(
  tract_pts.sf,
  4326
)

tract_pts.sf$GEOID <- as.character(
  tract_pts.sf$GEOID
)

tract_xy.dt <- as.data.table(
  sf::st_coordinates(tract_pts.sf)
)

tract_xy.dt[
  ,
  GEOID := tract_pts.sf$GEOID
]

setnames(
  tract_xy.dt,
  c("X", "Y"),
  c("src_lon", "src_lat")
)

tract_xy.dt <- tract_xy.dt[
  !is.na(GEOID),
  .(
    GEOID,
    src_lon,
    src_lat
  )
]

# A projected copy is used for the fallback buffer operations.
tract_join.sf <- sf::st_transform(
  tract_pts.sf[
    ,
    "GEOID"
  ],
  join_crs
)


## Pharmacy locations ####

pharmacyLoc.dt <- openxlsx::read.xlsx(
  file.path(
    geo_directory,
    "Pharmacies",
    "PharmacyLocation",
    "Addresses_With_Lat_Long.xlsx"
  )
) |>
  as.data.table()

pharmacyLoc.dt[
  ,
  AddressKey := as.character(AddressKey)
]

pharmacyLoc.dt[
  ,
  latitude := as.numeric(latitude)
]

pharmacyLoc.dt[
  ,
  longitude := as.numeric(longitude)
]

pharmacyLoc.dt <- pharmacyLoc.dt[
  !is.na(AddressKey) &
    !is.na(latitude) &
    !is.na(longitude)
]

# AddressKey is treated as the unique pharmacy-location identifier.
pharmacyLoc.dt <- pharmacyLoc.dt[
  !duplicated(AddressKey)
]

pharm_xy.dt <- pharmacyLoc.dt[
  ,
  .(
    AddressKey,
    dst_lon = longitude,
    dst_lat = latitude
  )
]

# The coordinate string is used to identify pharmacies sharing one location.
pharm_xy.dt[
  ,
  route_coord := sprintf(
    "%.6f,%.6f",
    dst_lon,
    dst_lat
  )
]

pharm.sf <- sf::st_as_sf(
  pharm_xy.dt,
  coords = c("dst_lon", "dst_lat"),
  crs = 4326,
  remove = FALSE
)

pharm_join.sf <- sf::st_transform(
  pharm.sf,
  join_crs
)


## Driving isochrones ####

# Load the existing driving isochrones used to screen pharmacy candidates.
iso.list <- lapply(
  iso_minutes,
  function(m) {
    x <- readRDS(
      file.path(
        iso_dir,
        paste0(
          "tract_isochrones_driving_outer_",
          m,
          "min_excluding_failed.rds"
        )
      )
    )

    x$GEOID <- as.character(
      x$GEOID
    )

    x <- x[
      ,
      "GEOID"
    ]

    x <- sf::st_make_valid(
      x
    )

    x <- sf::st_transform(
      x,
      join_crs
    )

    x
  }
)

names(iso.list) <- as.character(
  iso_minutes
)


# Identify nearest pharmacies using driving isochrones ####

# Tracts are removed from this vector only after at least 20 pharmacies have
# been successfully routed and retained.
remaining_tracts <- unique(
  tract_xy.dt$GEOID
)

nearest20.list <- list()


for (m in iso_minutes) {
  message(
    "Checking ",
    m,
    " minute isochrones"
  )

  message(
    "  Remaining tracts at start: ",
    format(
      length(remaining_tracts),
      big.mark = ","
    )
  )

  # Consider only tracts not completed during a smaller isochrone stage.
  iso.sf <- iso.list[
    [
      as.character(m)
    ]
  ]

  iso.sf <- iso.sf[
    iso.sf$GEOID %chin% remaining_tracts,
  ]

  if (nrow(iso.sf) == 0) {
    message(
      "  No tracts left for this stage"
    )

    next
  }

  # Find pharmacies inside each isochrone and create unique tract-pharmacy
  # candidate pairs.
  hits <- sf::st_intersects(
    iso.sf,
    pharm_join.sf
  )

  cand.dt <- candidate_pairs_from_hits(
    origin_geoids = iso.sf$GEOID,
    hits = hits,
    pharmacy_keys = pharm_join.sf$AddressKey
  )

  if (nrow(cand.dt) == 0) {
    message(
      "  No candidate pharmacies found"
    )

    next
  }

  candidate_counts.dt <- cand.dt[
    ,
    .(
      n_candidates = .N
    ),
    by = GEOID
  ]

  # Only tracts with at least 20 unique candidates are sent to OSRM.
  eligible_geoids <- candidate_counts.dt[
    n_candidates >= nearest_n,
    GEOID
  ]

  message(
    "  Tracts with at least ",
    nearest_n,
    " unique candidate pharmacies: ",
    format(
      length(eligible_geoids),
      big.mark = ","
    )
  )

  if (length(eligible_geoids) == 0) {
    next
  }

  cand.dt <- cand.dt[
    GEOID %chin% eligible_geoids
  ]

  message(
    "  Tracts submitted to OSRM: ",
    format(
      uniqueN(cand.dt$GEOID),
      big.mark = ","
    )
  )

  message(
    "  Candidate tract-pharmacy pairs submitted: ",
    format(
      nrow(cand.dt),
      big.mark = ","
    )
  )

  routed.dt <- route_candidates(
    cand.dt
  )

  # A tract is complete only if at least 20 routes were successful.
  routed.dt <- routed.dt[
    ,
    if (.N >= nearest_n) {
      .SD
    },
    by = GEOID
  ]

  message(
    "  Tracts completed after routing: ",
    format(
      uniqueN(routed.dt$GEOID),
      big.mark = ","
    )
  )

  if (nrow(routed.dt) == 0) {
    next
  }

  nearest20.list[
    [
      paste0(
        m,
        "min"
      )
    ]
  ] <- routed.dt

  # Completed tracts are excluded from all later stages.
  remaining_tracts <- setdiff(
    remaining_tracts,
    unique(routed.dt$GEOID)
  )

  message(
    "  Remaining tracts after stage: ",
    format(
      length(remaining_tracts),
      big.mark = ","
    )
  )
}


# For remaining tracts, use 50-, 100-, and 500-mile buffers ####

# The 50- and 100-mile stages require at least 20 unique candidates and at
# least 20 successful routes. The final 500-mile stage retains any successful
# routes, even when fewer than 20 pharmacies are available.
for (buffer_miles in c(50, 100, 500)) {
  message(
    "Checking ",
    buffer_miles,
    " mile buffers"
  )

  message(
    "  Remaining tracts at start: ",
    format(
      length(remaining_tracts),
      big.mark = ","
    )
  )

  if (length(remaining_tracts) == 0) {
    break
  }

  tract_buffer.sf <- tract_join.sf[
    tract_join.sf$GEOID %chin% remaining_tracts,
  ]

  if (nrow(tract_buffer.sf) == 0) {
    message(
      "  No tracts left for this stage"
    )

    next
  }

  # join_crs uses meters, so convert the requested buffer distance from miles.
  tract_buffer.sf <- sf::st_buffer(
    tract_buffer.sf,
    dist = buffer_miles * 1609.344
  )

  hits <- sf::st_intersects(
    tract_buffer.sf,
    pharm_join.sf
  )

  cand.dt <- candidate_pairs_from_hits(
    origin_geoids = tract_buffer.sf$GEOID,
    hits = hits,
    pharmacy_keys = pharm_join.sf$AddressKey
  )

  if (nrow(cand.dt) == 0) {
    message(
      "  No candidate pharmacies found"
    )

    next
  }

  candidate_counts.dt <- cand.dt[
    ,
    .(
      n_candidates = .N
    ),
    by = GEOID
  ]

  # The final fallback allows tracts with fewer than 20 available pharmacies.
  min_candidates <- if (
    buffer_miles %in% c(50, 100)
  ) {
    nearest_n
  } else {
    1L
  }

  eligible_geoids <- candidate_counts.dt[
    n_candidates >= min_candidates,
    GEOID
  ]

  message(
    "  Tracts with at least ",
    min_candidates,
    " unique candidate pharmacies: ",
    format(
      length(eligible_geoids),
      big.mark = ","
    )
  )

  if (length(eligible_geoids) == 0) {
    next
  }

  cand.dt <- cand.dt[
    GEOID %chin% eligible_geoids
  ]

  message(
    "  Tracts submitted to OSRM: ",
    format(
      uniqueN(cand.dt$GEOID),
      big.mark = ","
    )
  )

  message(
    "  Candidate tract-pharmacy pairs submitted: ",
    format(
      nrow(cand.dt),
      big.mark = ","
    )
  )

  routed.dt <- route_candidates(
    cand.dt
  )

  routed.dt <- routed.dt[
    ,
    if (.N >= min_candidates) {
      .SD
    },
    by = GEOID
  ]

  message(
    "  Tracts completed after routing: ",
    format(
      uniqueN(routed.dt$GEOID),
      big.mark = ","
    )
  )

  if (nrow(routed.dt) == 0) {
    next
  }

  nearest20.list[
    [
      paste0(
        buffer_miles,
        "mile"
      )
    ]
  ] <- routed.dt

  remaining_tracts <- setdiff(
    remaining_tracts,
    unique(routed.dt$GEOID)
  )

  message(
    "  Remaining tracts after stage: ",
    format(
      length(remaining_tracts),
      big.mark = ","
    )
  )
}


# Save output ####

if (length(nearest20.list) == 0) {
  nearest20.dt <- copy(
    empty_route.dt
  )
} else {
  nearest20.dt <- rbindlist(
    nearest20.list,
    use.names = TRUE,
    fill = TRUE
  )
}

nearest20.dt <- nearest20.dt[
  ,
  .(
    GEOID,
    AddressKey,
    distance_driving_meters,
    time_driving_min
  )
]

setorder(
  nearest20.dt,
  GEOID,
  distance_driving_meters,
  time_driving_min,
  AddressKey
)

nearest20.df <- as.data.frame(
  nearest20.dt
)

saveRDS(
  nearest20.df,
  file.path(
    out_dir,
    "tract_nearest20_pharmacies_driving.rds"
  )
)

fwrite(
  nearest20.dt,
  file.path(
    out_dir,
    "tract_nearest20_pharmacies_driving.csv"
  )
)

message("Finished")

message(
  "  Output rows: ",
  format(
    nrow(nearest20.dt),
    big.mark = ","
  )
)

message(
  "  Output tracts: ",
  format(
    uniqueN(nearest20.dt$GEOID),
    big.mark = ","
  )
)

message(
  "  Tracts with more than ",
  nearest_n,
  " rows: ",
  format(
    nearest20.dt[
      ,
      .N,
      by = GEOID
    ][
      N > nearest_n,
      .N
    ],
    big.mark = ","
  )
)

message(
  "  Dropped tracts with no routed pharmacies: ",
  format(
    length(remaining_tracts),
    big.mark = ","
  )
)

future::plan(
  future::sequential
)