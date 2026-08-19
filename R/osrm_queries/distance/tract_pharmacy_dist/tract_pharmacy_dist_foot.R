# =============================================================================
# Find the nearest 20 pharmacies to each 2020 census-tract centroid by walking
# =============================================================================
#
# Overview
# --------
# This script identifies up to 20 nearby pharmacy locations for every 2020
# census tract and calculates walking-network distance and travel time using
# the local foot-profile OSRM server.
#
# To avoid sending every tract-pharmacy combination to OSRM, the script uses
# progressively larger geographic candidate screens:
#
#   1. Existing 5-minute driving isochrones
#   2. Existing 10-minute driving isochrones
#   3. Existing 15-minute driving isochrones
#   4. Existing 20-minute driving isochrones
#   5. Existing 25-minute driving isochrones
#   6. Existing 30-minute driving isochrones
#   7. Existing 60-minute driving isochrones
#   8. A 50-mile straight-line buffer
#   9. A 100-mile straight-line buffer
#  10. A 500-mile straight-line buffer
#
# The driving isochrones are used only to identify candidate pharmacies.
# All final distances and travel times are calculated by the foot OSRM profile.
#
# At each stage:
#
#   - Only tracts not completed at an earlier stage are considered.
#   - Pharmacy candidates are deduplicated by GEOID and AddressKey.
#   - A tract is sent to OSRM only if it has at least 20 unique candidates.
#   - A tract is considered complete only if OSRM successfully routes at least
#     20 pharmacies.
#   - Completed tracts are removed from subsequent stages.
#
# At the final 500-mile fallback stage, any tract with at least one successfully
# routed pharmacy is retained, even if fewer than 20 pharmacies are available.
#
# Pharmacies sharing exactly the same routed distance and travel time at the
# twentieth-position cutoff are retained as ties. Consequently, some tracts
# may have more than 20 output rows.
# =============================================================================


# Set environment ####

library(data.table)
library(openxlsx)
library(sf)
library(osrm)
library(future)
library(future.apply)

sf::sf_use_s2(TRUE)


# OSRM server configuration
#
# Port 5001 is expected to be running the foot-profile OSRM server.
osrm_server <- "http://127.0.0.1:5001"
osrm_profile <- "foot"

options(
  osrm.server = paste0(osrm_server, "/"),
  osrm.profile = osrm_profile,

  # Permit large candidate tables to be available to future workers.
  future.globals.maxSize = 8 * 1024^3
)


# Directory configuration
scratch_dir <- Sys.getenv("SCRATCH_DIR")

if (!nzchar(scratch_dir)) {
  stop("The SCRATCH_DIR environment variable is not set.")
}

geo_directory <- file.path(
  scratch_dir,
  "Data",
  "Geo",
  "USA"
)


# Existing driving isochrones are used only as candidate filters.
iso_dir <- file.path(
  geo_directory,
  "tract_2020_osrm_isochrones_driving_outer"
)


# Final walking-distance output directory.
out_dir <- file.path(
  geo_directory,
  "network_distances",
  "tract_nearest20_pharmacies_foot"
)

dir.create(
  out_dir,
  recursive = TRUE,
  showWarnings = FALSE
)


# Analysis parameters
nearest_n <- 20L

iso_minutes <- c(
  5,
  10,
  15,
  20,
  25,
  30,
  60
)


# EPSG:9311 is a projected CRS with meter-based units. It is used for
# spatial intersection and straight-line buffer operations.
join_crs <- 9311


# Run tract-level OSRM queries in parallel.
#
# multicore is appropriate here because this script runs on Ubuntu.
future::plan(
  future::multicore,
  workers = max(
    1L,
    min(
      8L,
      parallel::detectCores() - 2L
    )
  )
)


# Define the expected schema for an empty routing result.
#
# Keeping a consistent empty schema makes it possible to combine successful
# and unsuccessful OSRM results with rbindlist().
empty_route.dt <- data.table(
  GEOID = character(),
  AddressKey = character(),
  distance_walking_meters = numeric(),
  time_walking_min = numeric()
)


# Helper functions ####

# Divide a vector into sequential chunks of at most n elements.
#
# OSRM table queries are split into destination chunks so that a tract with
# hundreds or thousands of candidate pharmacies does not generate one
# excessively large request.
chunk_vec <- function(x, n) {
  split(
    x,
    ceiling(seq_along(x) / n)
  )
}


# Retain the nearest n pharmacies for each tract, including exact cutoff ties.
#
# Results are ranked first by walking distance and then by walking time.
# AddressKey provides deterministic ordering when distance and time are equal.
#
# A pharmacy beyond the twentieth position is retained only when it has the
# same walking distance and a walking time no greater than the twentieth
# pharmacy. In practice, this retains pharmacies tied at the cutoff.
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
    distance_walking_meters,
    time_walking_min,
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
          distance_walking_meters
        ]

        cutoff_time <- .SD[
          n,
          time_walking_min
        ]

        .SD[
          distance_walking_meters < cutoff_dist |
            (
              distance_walking_meters == cutoff_dist &
                time_walking_min <= cutoff_time
            )
        ]
      }
    },
    by = GEOID
  ]
}


# Convert spatial-intersection results into unique tract-pharmacy pairs.
#
# st_intersects() returns a list in which each list element corresponds to one
# tract or tract buffer and contains the row indices of intersecting pharmacies.
#
# This helper converts that list to:
#
#   GEOID | AddressKey
#
# and removes duplicate tract-pharmacy combinations. Deduplication is important
# because an isochrone object could contain more than one geometry row for the
# same GEOID.
candidate_pairs_from_hits <- function(
  origin_geoids,
  hits,
  pharmacy_keys
) {
  n_hits <- lengths(hits)

  if (length(n_hits) == 0 || sum(n_hits) == 0) {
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
    AddressKey = as.character(
      pharmacy_keys[
        unlist(hits, use.names = FALSE)
      ]
    )
  )

  unique(
    cand.dt,
    by = c("GEOID", "AddressKey")
  )
}


# Submit one source tract and one chunk of destination coordinates to OSRM.
#
# Several AddressKeys may share the same coordinates. OSRM is queried once per
# unique coordinate and the returned route is then joined back to every
# AddressKey at that coordinate.
#
# osrmTable() returns:
#
#   - duration in minutes
#   - distance in meters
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


  # Retain one row per pharmacy-location combination.
  dst.dt <- unique(
    dst.dt[
      ,
      .(
        AddressKey,
        route_coord
      )
    ]
  )


  # Query each unique coordinate only once.
  dst_unique.dt <- unique(
    dst.dt[
      ,
      .(
        route_coord
      )
    ]
  )


  # Split the stored "longitude,latitude" string back into numeric columns.
  dst_unique.dt[
    ,
    c(
      "dst_lon",
      "dst_lat"
    ) := tstrsplit(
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


  # osrmTable() uses the id field to label source and destination matrices.
  dst_unique.dt[
    ,
    route_id := paste0(
      "d",
      seq_len(.N)
    )
  ]


  # Convert the single tract centroid to an sf point.
  src.sf <- sf::st_as_sf(
    src.dt,
    coords = c(
      "src_lon",
      "src_lat"
    ),
    crs = 4326,
    remove = FALSE
  )


  # Convert unique pharmacy coordinates to sf points.
  dst.sf <- sf::st_as_sf(
    dst_unique.dt,
    coords = c(
      "dst_lon",
      "dst_lat"
    ),
    crs = 4326,
    remove = FALSE
  )

  src.sf$id <- src.sf$GEOID
  dst.sf$id <- dst.sf$route_id


  # A failed OSRM request returns an empty result rather than stopping the
  # complete national processing run.
  tab <- tryCatch(
    osrm::osrmTable(
      src = src.sf,
      dst = dst.sf,
      measure = c(
        "duration",
        "distance"
      )
    ),
    error = function(e) {
      NULL
    }
  )


  # Confirm that OSRM returned both requested matrices.
  if (
    is.null(tab) ||
      is.null(tab$durations) ||
      is.null(tab$distances)
  ) {
    return(copy(empty_route.dt))
  }


  # There is one source tract, so the first matrix row contains all routes
  # from that tract centroid to the destination coordinates.
  duration_vec <- as.numeric(
    tab$durations[1, ]
  )

  distance_vec <- as.numeric(
    tab$distances[1, ]
  )


  # Reject incomplete or malformed OSRM responses.
  if (
    length(duration_vec) != nrow(dst_unique.dt) ||
      length(distance_vec) != nrow(dst_unique.dt)
  ) {
    return(copy(empty_route.dt))
  }


  # osrmTable() returns duration in minutes and distance in meters.
  routed_unique.dt <- data.table(
    route_coord = dst_unique.dt$route_coord,
    time_walking_min = duration_vec,
    distance_walking_meters = distance_vec
  )


  # Reattach the route result to every AddressKey at each coordinate.
  routed.dt <- merge(
    dst.dt,
    routed_unique.dt,
    by = "route_coord",
    all.x = TRUE
  )


  # Remove destinations for which OSRM did not return a valid route.
  routed.dt <- routed.dt[
    !is.na(distance_walking_meters) &
      !is.na(time_walking_min)
  ]

  if (nrow(routed.dt) == 0) {
    return(copy(empty_route.dt))
  }


  # Return the standard routing-result schema.
  routed.dt[
    ,
    .(
      GEOID = src.dt$GEOID[1],
      AddressKey,
      distance_walking_meters,
      time_walking_min
    )
  ]
}


# Route all candidate pharmacies for a set of tracts.
#
# Each tract is processed separately. Pharmacy destinations are divided into
# chunks of at most max_dst unique coordinates. Results from all chunks are
# combined before selecting the nearest 20 pharmacies, so chunk boundaries do
# not affect which pharmacies are retained.
route_candidates <- function(
  cand.dt,
  max_dst = 50L
) {
  # There should be only one row for each tract-pharmacy pair.
  cand.dt <- unique(
    cand.dt[
      ,
      .(
        GEOID,
        AddressKey
      )
    ]
  )


  # Attach source tract coordinates.
  cand.dt <- merge(
    cand.dt,
    tract_xy.dt,
    by = "GEOID",
    all.x = TRUE
  )


  # Attach destination pharmacy coordinates.
  cand.dt <- merge(
    cand.dt,
    pharm_xy.dt,
    by = "AddressKey",
    all.x = TRUE
  )


  # Remove candidate rows without valid source or destination coordinates.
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


  # Each future worker processes one tract at a time.
  geoid_vec <- unique(
    cand.dt$GEOID
  )


  routed.list <- future.apply::future_lapply(
    geoid_vec,
    function(g) {
      cand_i <- cand.dt[
        GEOID == g
      ]


      # One tract should have exactly one source coordinate.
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


      # Divide unique destination coordinates into manageable OSRM requests.
      coord_chunks <- chunk_vec(
        unique(cand_i$route_coord),
        max_dst
      )


      # Route the tract centroid to every candidate destination chunk.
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


      # Combine all route chunks for this tract.
      tract_routes.dt <- rbindlist(
        tract_routes.list,
        use.names = TRUE,
        fill = TRUE
      )


      # Retain only successful routes.
      tract_routes.dt <- tract_routes.dt[
        !is.na(distance_walking_meters) &
          !is.na(time_walking_min)
      ]


      # Rank all successfully routed candidates together and retain the
      # nearest 20, including cutoff ties.
      nearest_keep_ties(
        tract_routes.dt,
        nearest_n
      )
    }
  )


  # Combine tract-level results.
  rbindlist(
    routed.list,
    use.names = TRUE,
    fill = TRUE
  )
}


# Load data ####

## Tract centroids ####

# Load EnviroAtlas-based representative points for 2020 census tracts.
tract_pts.sf <- readRDS(
  file.path(
    geo_directory,
    "tract_2020_enviroatlas_centroids",
    "tract_2020_centroids_enviroatlas.rds"
  )
)


# OSRM requires WGS84 longitude and latitude.
tract_pts.sf <- sf::st_transform(
  tract_pts.sf,
  4326
)

tract_pts.sf$GEOID <- as.character(
  tract_pts.sf$GEOID
)


# Extract tract longitude and latitude into a data.table.
tract_xy.dt <- as.data.table(
  sf::st_coordinates(
    tract_pts.sf
  )
)

tract_xy.dt[
  ,
  GEOID := tract_pts.sf$GEOID
]

setnames(
  tract_xy.dt,
  c(
    "X",
    "Y"
  ),
  c(
    "src_lon",
    "src_lat"
  )
)

tract_xy.dt <- tract_xy.dt[
  !is.na(GEOID),
  .(
    GEOID,
    src_lon,
    src_lat
  )
]


# Each GEOID must correspond to exactly one tract source point.
if (anyDuplicated(tract_xy.dt$GEOID)) {
  stop(
    "The tract centroid data contain duplicated GEOIDs."
  )
}


# Create a projected copy for straight-line buffer operations.
tract_join.sf <- sf::st_transform(
  tract_pts.sf[
    ,
    "GEOID"
  ],
  join_crs
)


## Pharmacy locations ####

# Load the master table of pharmacy locations.
pharmacyLoc.dt <- openxlsx::read.xlsx(
  file.path(
    geo_directory,
    "Pharmacies",
    "PharmacyLocation",
    "Addresses_With_Lat_Long.xlsx"
  )
) |>
  as.data.table()


# Standardize key and coordinate types.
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


# Remove pharmacies without a usable identifier or coordinate.
pharmacyLoc.dt <- pharmacyLoc.dt[
  !is.na(AddressKey) &
    !is.na(latitude) &
    !is.na(longitude)
]


# AddressKey represents a unique pharmacy location. When duplicate AddressKeys
# occur, retain the first record, matching the behavior of the original script.
pharmacyLoc.dt <- pharmacyLoc.dt[
  !duplicated(AddressKey)
]


# Create the pharmacy-coordinate lookup table used by OSRM.
pharm_xy.dt <- pharmacyLoc.dt[
  ,
  .(
    AddressKey,
    dst_lon = longitude,
    dst_lat = latitude
  )
]


# Store a consistently rounded coordinate string.
#
# Locations sharing this string are sent to OSRM once and then joined back to
# all corresponding AddressKeys.
pharm_xy.dt[
  ,
  route_coord := sprintf(
    "%.6f,%.6f",
    dst_lon,
    dst_lat
  )
]


# Create WGS84 pharmacy points.
pharm.sf <- sf::st_as_sf(
  pharm_xy.dt,
  coords = c(
    "dst_lon",
    "dst_lat"
  ),
  crs = 4326,
  remove = FALSE
)


# Create a projected copy for spatial intersection and buffer operations.
pharm_join.sf <- sf::st_transform(
  pharm.sf,
  join_crs
)


## Driving isochrones used as candidate filters ####

# Load each existing driving isochrone layer.
#
# These geometries are not used to calculate walking distance. They only limit
# which pharmacies are submitted to the foot OSRM server.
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


# Identify candidate pharmacies using driving isochrones, then route by foot ####

# All tracts begin as incomplete.
#
# A tract is removed from this vector only after enough pharmacies have been
# successfully routed and saved at one of the stages below.
remaining_tracts <- unique(
  tract_xy.dt$GEOID
)


# Each completed stage is stored separately and combined at the end.
nearest20.list <- list()


for (m in iso_minutes) {
  message(
    "Checking ",
    m,
    " minute driving isochrones as candidate filters"
  )

  message(
    "  Remaining tracts at start: ",
    format(
      length(remaining_tracts),
      big.mark = ","
    )
  )


  # Restrict the current isochrone layer to tracts not completed earlier.
  iso.sf <- iso.list[[as.character(m)]]

  iso.sf <- iso.sf[
    iso.sf$GEOID %chin% remaining_tracts,
  ]

  if (nrow(iso.sf) == 0) {
    message(
      "  No tracts left for this stage"
    )

    next
  }


  # Identify pharmacies that fall inside each driving isochrone.
  hits <- sf::st_intersects(
    iso.sf,
    pharm_join.sf
  )


  # Convert the intersection list to one row per unique GEOID and AddressKey.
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


  # Count unique pharmacy candidates for each tract.
  #
  # cand.dt is already unique by GEOID and AddressKey, so .N is the number of
  # unique pharmacy locations available to the tract.
  candidate_counts.dt <- cand.dt[
    ,
    .(
      n_candidates = .N
    ),
    by = GEOID
  ]


  # Only tracts with at least 20 candidates are submitted to OSRM at this stage.
  #
  # Tracts with fewer candidates remain unresolved and move to a larger
  # candidate-screening stage.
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


  # Remove candidate rows belonging to ineligible tracts before querying OSRM.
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


  # Calculate walking-network distance and time for all candidates.
  #
  # route_candidates() also ranks the successful routes and retains the nearest
  # 20 pharmacies, including cutoff ties.
  routed.dt <- route_candidates(
    cand.dt
  )


  # A tract is complete only when at least 20 pharmacy AddressKeys were
  # successfully routed. A tract with failed or missing routes remains in
  # remaining_tracts and will be retried with a larger candidate area.
  if (nrow(routed.dt) > 0) {
    routed.dt <- routed.dt[
      ,
      if (.N >= nearest_n) {
        .SD
      },
      by = GEOID
    ]
  }

  message(
    "  Tracts completed after foot routing: ",
    format(
      uniqueN(routed.dt$GEOID),
      big.mark = ","
    )
  )

  if (nrow(routed.dt) == 0) {
    next
  }


  # Store completed tract results for this stage.
  nearest20.list[[paste0(
    m,
    "min_driving_iso_filter"
  )]] <- routed.dt


  # Completed tracts must not be processed again at later stages.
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


# Use straight-line buffer fallbacks for remaining tracts ####

# Tracts that were not completed using the driving isochrones are processed
# using progressively larger Euclidean buffers.
#
# The 50-mile and 100-mile stages still require at least 20 unique candidate
# pharmacies before OSRM routing.
#
# The final 500-mile stage accepts any number of candidates and retains any
# successfully routed pharmacies, even when fewer than 20 are available.
for (buffer_miles in c(
  50,
  100,
  500
)) {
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


  # Restrict the tract points to tracts that remain unresolved.
  tract_buffer.sf <- tract_join.sf[
    tract_join.sf$GEOID %chin% remaining_tracts,
  ]

  if (nrow(tract_buffer.sf) == 0) {
    message(
      "  No tracts left for this stage"
    )

    next
  }


  # EPSG:9311 uses meters, so convert buffer miles to meters.
  tract_buffer.sf <- sf::st_buffer(
    tract_buffer.sf,
    dist = buffer_miles * 1609.344
  )


  # Identify pharmacies located within each straight-line buffer.
  hits <- sf::st_intersects(
    tract_buffer.sf,
    pharm_join.sf
  )


  # Build one row per unique GEOID and AddressKey, using the same candidate
  # construction and deduplication applied in the isochrone stages.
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


  # Count unique candidate pharmacies for each tract.
  candidate_counts.dt <- cand.dt[
    ,
    .(
      n_candidates = .N
    ),
    by = GEOID
  ]


  # The 50- and 100-mile stages require at least 20 candidate pharmacies.
  #
  # The final 500-mile stage allows any tract with at least one candidate to
  # proceed so that isolated tracts can retain partial results.
  min_candidates <- if (
    buffer_miles %in% c(
      50,
      100
    )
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


  # Only eligible tracts and their candidates are submitted to OSRM.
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


  # Calculate walking routes and retain the nearest 20 successful results,
  # including cutoff ties.
  routed.dt <- route_candidates(
    cand.dt
  )


  # The required number of successful routes matches the eligibility rule:
  #
  #   - 20 routes at the 50- and 100-mile stages
  #   - at least 1 route at the final 500-mile stage
  if (nrow(routed.dt) > 0) {
    routed.dt <- routed.dt[
      ,
      if (.N >= min_candidates) {
        .SD
      },
      by = GEOID
    ]
  }

  message(
    "  Tracts completed after foot routing: ",
    format(
      uniqueN(routed.dt$GEOID),
      big.mark = ","
    )
  )

  if (nrow(routed.dt) == 0) {
    next
  }


  # Store completed results from this buffer stage.
  nearest20.list[[paste0(
    buffer_miles,
    "mile"
  )]] <- routed.dt


  # Remove completed tracts before the next, larger buffer stage.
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

# Combine all stage-level routing results.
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


# Retain only the intended output variables.
nearest20.dt <- nearest20.dt[
  ,
  .(
    GEOID,
    AddressKey,
    distance_walking_meters,
    time_walking_min
  )
]


# Remove any accidental duplicate tract-pharmacy rows before saving.
nearest20.dt <- unique(
  nearest20.dt,
  by = c(
    "GEOID",
    "AddressKey"
  )
)


# Sort each tract from nearest to farthest.
setorder(
  nearest20.dt,
  GEOID,
  distance_walking_meters,
  time_walking_min,
  AddressKey
)


# Save an ordinary data.frame RDS for compatibility with downstream code.
nearest20.df <- as.data.frame(
  nearest20.dt
)

saveRDS(
  nearest20.df,
  file.path(
    out_dir,
    "tract_nearest20_pharmacies_foot.rds"
  )
)


# Also save a CSV version for inspection or use outside R.
fwrite(
  nearest20.dt,
  file.path(
    out_dir,
    "tract_nearest20_pharmacies_foot.csv"
  )
)


# Report final output diagnostics.
tract_counts.dt <- nearest20.dt[
  ,
  .N,
  by = GEOID
]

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
  "  Tracts with exactly ",
  nearest_n,
  " rows: ",
  format(
    tract_counts.dt[
      N == nearest_n,
      .N
    ],
    big.mark = ","
  )
)

message(
  "  Tracts with more than ",
  nearest_n,
  " rows because of ties: ",
  format(
    tract_counts.dt[
      N > nearest_n,
      .N
    ],
    big.mark = ","
  )
)

message(
  "  Tracts with fewer than ",
  nearest_n,
  " rows after the final fallback: ",
  format(
    tract_counts.dt[
      N < nearest_n,
      .N
    ],
    big.mark = ","
  )
)

message(
  "  Tracts with no successfully routed pharmacies: ",
  format(
    length(remaining_tracts),
    big.mark = ","
  )
)


# Return future processing to sequential mode.
future::plan(
  future::sequential
)

