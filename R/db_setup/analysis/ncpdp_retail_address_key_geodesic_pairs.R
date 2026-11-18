# Retail pharmacy address-key geodesic pairs ####
#
# PURPOSE
# -------
# First step toward identifying critical access pharmacies.
#
# For every retail pharmacy address key (updt_address_key),
# pooled across all years, define its neighbor list:
#
#   Tier 1. ALL other address keys within 20 miles.
#
#   Tier 2. If fewer than 30 were found, the 30 nearest
#           within 50 miles.
#
#   Tier 3. If still fewer than 30, the 30 nearest within
#           500 miles.
#
# Address keys short of 30 within 500 miles keep every
# address key found. Address keys tied with the 30th
# nearest (same distance) are all kept.
#
# The output stores the union of all neighbor lists, with
# each unordered address-key pair recorded ONCE.
#
# METHOD
# ------
# 1. Download all address keys used by any retail
#    pharmacy-year, with coordinates.
# 2. Collapse identical coordinates to one coord_id.
#    Co-located address keys are 0 m apart and count
#    toward the 30.
# 3. Pass 1: find each coordinate's search radius (the
#    20-mile radius, or the distance reaching 30 other
#    address keys).
# 4. Pass 2: list coordinate pairs within each origin's
#    radius. A pair is written by exactly one origin, then
#    expanded to address-key pairs.
#
# Candidates come from a KD-tree on unit-sphere coordinates
# with a deliberately inflated radius. Distances are exact
# WGS84 geodesics (Karney's algorithm, geodist), always
# calculated from the lower to the higher coord_id so both
# directions give identical values.
#
# INPUTS
# ------
# stage.ncpdp_retail_pharmacy_year   (all years)
# stage.ncpdp_locations
#
# OUTPUTS
# -------
# analysis.ncpdp_retail_coords
#   One row per unique coordinate, with search summaries.
#   Summary counts are other address keys.
#
# analysis.ncpdp_retail_address_keys
#   One row per retail updt_address_key, with coord_id.
#
# analysis.ncpdp_retail_address_key_geodesic_pairs
#
#   updt_address_key_1   PK, FK
#   updt_address_key_2   PK, FK
#   coord_id_1
#   coord_id_2
#   distance_geodesic_m
#
#   Pair order: coord_id_1 < coord_id_2; co-located keys
#   (coord_id_1 = coord_id_2) are ordered by address key
#   in C collation.
#
# analysis.ncpdp_retail_address_key_geodesic_progress
#   Batch checkpoints. Completed batches are skipped when
#   resuming.
#
# NOTES
# -----
# No year or operating-status filter is applied.
# To recover one address key's neighbor list, select pairs
# where it is in either key column and the distance is no
# greater than its coordinate's search_radius_m.
#
# If the script stops early, run the "Clean up" section at
# the bottom to close the workers, connection, and tunnel.


## Load Environment ####

library(DBI)
library(RPostgres)
library(data.table)
library(parallel)

required_packages <- c("dbscan", "geodist", "digest")

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0L) {
  stop(
    "Install required packages: ",
    paste(missing_packages, collapse = ", ")
  )
}

source(file.path("R", "functions", "db_functions.R"))


## Settings ####

# Search radii for tiers 1, 2, and 3.
tier_radius_miles <- c(20, 50, 500)

radius_m <- tier_radius_miles * 1609.344

# Minimum number of other address keys sought.
nearest_n <- 30L

# Origin coordinates per batch. Each batch is one upload
# transaction and one checkpoint.
batch_size <- 1000L

# Local PSOCK workers. The 13900K has 24 cores / 32
# threads; 16 leaves headroom for the main R session,
# the SSH tunnel, and uploads.
n_workers <- 16L

# Mean Earth radius, used ONLY to size candidate searches.
earth_radius_m <- 6371008.8

# Conservative lower bound for WGS84 geodesic distance
# relative to mean-radius spherical distance.
#
# The true minimum ratio is about 0.994 (north-south near
# the equator), so 0.99 cannot exclude a qualifying point.
geodesic_lower_factor <- 0.99

# Session memory for the final index and key builds.
index_maintenance_work_mem <- "1GB"

# TRUE: drop previous results and begin again.
# FALSE: resume completed batches.
rebuild <- FALSE


### Validate settings ####

if (
  length(tier_radius_miles) != 3L ||
  any(!is.finite(tier_radius_miles)) ||
  is.unsorted(tier_radius_miles, strictly = TRUE) ||
  tier_radius_miles[1L] <= 0
) {
  stop("tier_radius_miles must be three increasing radii.")
}

if (nearest_n < 1L || batch_size < 1L || n_workers < 1L) {
  stop("nearest_n, batch_size, and n_workers must be positive.")
}


## Worker functions ####

# These run on the parallel workers, so they must be
# functions. They read the global inputs exported to each
# worker: coord_xyz, coord_lon, coord_lat, coord_n_keys,
# key_vec, key_start, and (pass 2) coord_radius and
# coord_tier.


### Unit-sphere coordinates ####

# Euclidean (chord) distance between these points orders
# pairs exactly as spherical great-circle distance does.
# They are used only to find candidates; reported
# distances are always WGS84 geodesic.

lonlat_xyz <- function(longitude, latitude) {

  lon <- longitude * pi / 180
  lat <- latitude * pi / 180

  cbind(
    x = cos(lat) * cos(lon),
    y = cos(lat) * sin(lon),
    z = sin(lat)
  )
}


### Candidate search radius ####

# Unit-sphere chord containing every point within a
# geodesic radius. geodesic >= 0.99 * spherical, so every
# point with geodesic distance <= radius_m has spherical
# distance <= radius_m / 0.99.

search_chord <- function(radius_m) {

  angle <- radius_m / geodesic_lower_factor / earth_radius_m

  2 * sin(min(angle, pi) / 2)
}


### Empty results ####

empty_coord_pairs <- function() {

  data.table(
    origin_coord_id = integer(),
    neighbor_coord_id = integer(),
    distance_geodesic_m = numeric()
  )
}


empty_key_pairs <- function() {

  data.table(
    updt_address_key_1 = character(),
    updt_address_key_2 = character(),
    coord_id_1 = integer(),
    coord_id_2 = integer(),
    distance_geodesic_m = numeric()
  )
}


### Count address keys by origin ####

# Address keys at neighbor coordinates, summed by origin,
# in origin_ids order (zeros included).

count_neighbor_keys <- function(pairs, origin_ids) {

  out <- integer(length(origin_ids))

  if (nrow(pairs) == 0L) {
    return(out)
  }

  totals <- pairs[
    ,
    .(n = sum(coord_n_keys[neighbor_coord_id])),
    by = origin_coord_id
  ]

  out[match(totals$origin_coord_id, origin_ids)] <- totals$n

  out
}


### Coordinate pairs within a geodesic radius ####

# Every (origin, neighbor) coordinate pair with WGS84
# geodesic distance <= radius_m, excluding self-pairs.
# coord_id equals the row position in coord_xyz.

pairs_within <- function(origin_ids, radius_m) {

  # Fixed-radius KD-tree search on the inflated chord.

  nn <- dbscan::frNN(
    x = coord_xyz,
    eps = search_chord(radius_m),
    query = coord_xyz[origin_ids, , drop = FALSE],
    sort = FALSE
  )

  origin <- rep.int(origin_ids, lengths(nn$id))
  neighbor <- as.integer(unlist(nn$id, use.names = FALSE))

  rm(nn)

  not_self <- neighbor != origin

  origin <- origin[not_self]
  neighbor <- neighbor[not_self]

  if (length(origin) == 0L) {
    return(empty_coord_pairs())
  }

  # Always measure from the lower to the higher coord_id,
  # so a pair's distance is bitwise identical no matter
  # which origin found it. Ownership rules depend on this.

  lo <- pmin(origin, neighbor)
  hi <- pmax(origin, neighbor)

  distance <- geodist::geodist_vec(
    x1 = coord_lon[lo],
    y1 = coord_lat[lo],
    x2 = coord_lon[hi],
    y2 = coord_lat[hi],
    paired = TRUE,
    measure = "geodesic",
    quiet = TRUE
  )

  if (
    length(distance) != length(origin) ||
    any(!is.finite(distance))
  ) {
    stop("Invalid geodesic distances.")
  }

  within <- distance <= radius_m

  data.table(
    origin_coord_id = origin[within],
    neighbor_coord_id = neighbor[within],
    distance_geodesic_m = distance[within]
  )
}


### Pass 1: search radius for one batch ####

# Counts are OTHER address keys, including co-located
# keys at distance 0.
#
# search_radius_m is:
#   tier 1  the first radius
#   tier 2+ the distance at which nearest_n other keys
#           are reached, or the tier radius if never reached
#
# Every address key within search_radius_m belongs to the
# origin's neighbor list, so ties are included.

search_radius_batch <- function(batch) {

  origin_ids <- batch$coord_ids
  n_origins <- length(origin_ids)

  n_colocated <- coord_n_keys[origin_ids] - 1L

  # Tier 1

  tier1 <- pairs_within(origin_ids, radius_m[1L])

  n_tier1 <- n_colocated +
    count_neighbor_keys(tier1, origin_ids)

  rm(tier1)

  n_neighbors <- n_tier1
  search_radius <- rep(radius_m[1L], n_origins)
  final_tier <- rep(1L, n_origins)

  # Tiers 2-3

  for (tier in 2:3) {

    need <- which(n_neighbors < nearest_n)

    if (length(need) == 0L) {
      break
    }

    final_tier[need] <- tier
    search_radius[need] <- radius_m[tier]

    candidates <- pairs_within(
      origin_ids[need],
      radius_m[tier]
    )

    if (nrow(candidates) == 0L) {
      n_neighbors[need] <- n_colocated[need]
      next
    }

    setorder(
      candidates,
      origin_coord_id,
      distance_geodesic_m
    )

    # Running count of other keys, starting with
    # co-located keys at distance 0.

    candidates[
      ,
      n_cumulative :=
        coord_n_keys[origin_coord_id] - 1L +
        cumsum(coord_n_keys[neighbor_coord_id]),
      by = origin_coord_id
    ]

    reached <- candidates[
      n_cumulative >= nearest_n,
      .(kth_distance_m = distance_geodesic_m[1L]),
      by = origin_coord_id
    ]

    search_radius[
      match(reached$origin_coord_id, origin_ids)
    ] <- reached$kth_distance_m

    in_list <- candidates[
      distance_geodesic_m <=
        search_radius[match(origin_coord_id, origin_ids)]
    ]

    n_neighbors[need] <- n_colocated[need] +
      count_neighbor_keys(in_list, origin_ids[need])
  }

  data.frame(
    coord_id = origin_ids,
    n_tier1_neighbors = n_tier1,
    n_neighbors = n_neighbors,
    final_search_tier = final_tier,
    search_radius_m = search_radius
  )
}


### Expand coordinate pairs to address keys ####

# Every combination of the address keys at coord_id_1 and
# coord_id_2 (coord_id_1 < coord_id_2). key_vec is sorted
# by coord_id, then address key (C collation); key_start
# gives each coordinate's first position.

expand_coord_pairs <- function(cp) {

  if (nrow(cp) == 0L) {
    return(empty_key_pairs())
  }

  n1 <- coord_n_keys[cp$coord_id_1]
  n2 <- coord_n_keys[cp$coord_id_2]

  n_out <- n1 * n2

  row <- rep.int(seq_len(nrow(cp)), n_out)
  offset <- sequence(n_out) - 1L

  key_1 <- key_start[cp$coord_id_1[row]] + offset %/% n2[row]
  key_2 <- key_start[cp$coord_id_2[row]] + offset %% n2[row]

  data.table(
    updt_address_key_1 = key_vec[key_1],
    updt_address_key_2 = key_vec[key_2],
    coord_id_1 = cp$coord_id_1[row],
    coord_id_2 = cp$coord_id_2[row],
    distance_geodesic_m = cp$distance_geodesic_m[row]
  )
}


### Pairs of address keys sharing a coordinate ####

colocated_pairs <- function(origin_ids) {

  multi <- origin_ids[coord_n_keys[origin_ids] > 1L]

  if (length(multi) == 0L) {
    return(empty_key_pairs())
  }

  rbindlist(lapply(multi, function(cid) {

    keys <- key_vec[
      key_start[cid] + seq_len(coord_n_keys[cid]) - 1L
    ]

    idx <- utils::combn(length(keys), 2L)

    data.table(
      updt_address_key_1 = keys[idx[1L, ]],
      updt_address_key_2 = keys[idx[2L, ]],
      coord_id_1 = cid,
      coord_id_2 = cid,
      distance_geodesic_m = 0
    )
  }))
}


### Pass 2: address-key pairs for one batch ####

pair_batch <- function(batch) {

  origin_ids <- batch$coord_ids

  # Coordinate pairs within each origin's radius. Search
  # by tier so dense origins never use the wide radii
  # needed by sparse origins.

  coord_pairs <- list()

  for (tier in 1:3) {

    ids <- origin_ids[coord_tier[origin_ids] == tier]

    if (length(ids) == 0L) {
      next
    }

    candidates <- pairs_within(ids, max(coord_radius[ids]))

    coord_pairs[[length(coord_pairs) + 1L]] <- candidates[
      distance_geodesic_m <= coord_radius[origin_coord_id]
    ]
  }

  cp <- rbindlist(coord_pairs, use.names = TRUE)

  # A pair belongs to the output if it is in either
  # coordinate's list. The lower coord_id writes it when
  # it is in both lists; otherwise the coordinate whose
  # list contains it writes it.

  cp <- cp[
    origin_coord_id < neighbor_coord_id |
      distance_geodesic_m > coord_radius[neighbor_coord_id]
  ]

  n_coord_pairs <- nrow(cp)

  cp <- cp[
    ,
    .(
      coord_id_1 = pmin(origin_coord_id, neighbor_coord_id),
      coord_id_2 = pmax(origin_coord_id, neighbor_coord_id),
      distance_geodesic_m
    )
  ]

  # Expand to address keys.

  colocated <- colocated_pairs(origin_ids)

  pairs <- rbindlist(
    list(expand_coord_pairs(cp), colocated),
    use.names = TRUE
  )

  setorder(pairs, updt_address_key_1, updt_address_key_2)

  # Validate batch.

  if (
    anyDuplicated(
      pairs,
      by = c("updt_address_key_1", "updt_address_key_2")
    ) ||
    anyDuplicated(cp, by = c("coord_id_1", "coord_id_2")) ||
    any(pairs$updt_address_key_1 == pairs$updt_address_key_2) ||
    any(pairs$coord_id_1 > pairs$coord_id_2) ||
    any(
      (pairs$coord_id_1 == pairs$coord_id_2) !=
        (pairs$distance_geodesic_m == 0)
    )
  ) {
    stop("Invalid pairs for batch ", batch$batch_id)
  }

  list(
    batch_id = batch$batch_id,
    coord_id_start = min(origin_ids),
    coord_id_end = max(origin_ids),
    n_origins = length(origin_ids),
    n_coord_pairs = n_coord_pairs,
    n_colocated_pairs = nrow(colocated),
    n_pairs = nrow(pairs),
    pairs = as.data.frame(pairs)
  )
}


## Connect ####

tunnel_pid <- start_ssh_tunnel()
con <- set_conn("pharmacy")


## Validate source tables ####

for (table_name in c(
  "stage.ncpdp_retail_pharmacy_year",
  "stage.ncpdp_locations"
)) {

  present <- DBI::dbGetQuery(
    con,
    sprintf(
      "SELECT to_regclass(%s) IS NOT NULL AS present;",
      as.character(DBI::dbQuoteString(con, table_name))
    )
  )$present[[1]]

  if (!present) {
    stop("Missing prerequisite table: ", table_name)
  }
}

year_range <- DBI::dbGetQuery(
  con,
  "
  SELECT
    MIN(data_year) AS first_year,
    MAX(data_year) AS last_year,
    COUNT(*) AS n_pharmacy_years

  FROM stage.ncpdp_retail_pharmacy_year;
  "
)

message(
  "Retail pharmacy-years: ",
  format(as.numeric(year_range$n_pharmacy_years), big.mark = ","),
  " (", year_range$first_year,
  "-", year_range$last_year, ")"
)


## Download address-key coordinates ####

# Every address key used by a retail pharmacy-year in any
# year. stage.ncpdp_locations is unique by address_key and
# already excludes invalid coordinates.

message("Downloading retail address-key coordinates...")

addr_dt <- as.data.table(DBI::dbGetQuery(
  con,
  "
  SELECT DISTINCT
    r.address_key AS updt_address_key,
    l.longitude,
    l.latitude

  FROM stage.ncpdp_retail_pharmacy_year AS r

  INNER JOIN stage.ncpdp_locations AS l
    ON r.address_key = l.address_key

  ORDER BY r.address_key;
  "
))

if (
  nrow(addr_dt) == 0L ||
  anyNA(addr_dt) ||
  anyDuplicated(addr_dt$updt_address_key) ||
  any(!nzchar(addr_dt$updt_address_key)) ||
  any(!is.finite(addr_dt$longitude)) ||
  any(!is.finite(addr_dt$latitude)) ||
  any(abs(addr_dt$longitude) > 180) ||
  any(abs(addr_dt$latitude) > 90)
) {
  stop("Invalid retail address-key coordinates.")
}

n_keys <- nrow(addr_dt)

if (n_keys <= nearest_n) {
  stop("Too few address keys for nearest_n.")
}


## Collapse identical coordinates ####

# coord_id follows longitude, then latitude, so IDs are
# reproducible. data.table sorts strings in C collation,
# matching the pair-order constraint below.

setorder(addr_dt, longitude, latitude, updt_address_key)

addr_dt[, coord_id := .GRP, by = .(longitude, latitude)]

coords_dt <- addr_dt[
  ,
  .(
    longitude = longitude[1L],
    latitude = latitude[1L],
    n_address_keys = .N
  ),
  by = coord_id
]

setorder(coords_dt, coord_id)

n_coords <- nrow(coords_dt)

if (
  !identical(coords_dt$coord_id, seq_len(n_coords)) ||
  anyDuplicated(coords_dt, by = c("longitude", "latitude"))
) {
  stop("Coordinate IDs are not sequential and unique.")
}

# The fingerprint detects any change in retail address
# keys or coordinates, even if counts are unchanged.

source_hash <- digest::digest(
  list(
    addr_dt$updt_address_key,
    addr_dt$longitude,
    addr_dt$latitude
  ),
  algo = "sha256"
)

message(
  "Retail address keys: ",
  format(n_keys, big.mark = ","),
  "; unique coordinates: ",
  format(n_coords, big.mark = ",")
)


### Prepare worker inputs ####

coord_xyz <- lonlat_xyz(coords_dt$longitude, coords_dt$latitude)

coord_lon <- coords_dt$longitude
coord_lat <- coords_dt$latitude
coord_n_keys <- coords_dt$n_address_keys

# addr_dt is ordered by coord_id, then address key.
key_vec <- addr_dt$updt_address_key
key_start <- match(seq_len(n_coords), addr_dt$coord_id)


### Define origin batches ####

batch_starts <- seq.int(1L, n_coords, by = batch_size)

batches <- lapply(
  seq_along(batch_starts),
  function(b) {
    list(
      batch_id = b,
      coord_ids = seq.int(
        batch_starts[b],
        min(batch_starts[b] + batch_size - 1L, n_coords)
      )
    )
  }
)


## Start local parallel workers ####

available_cores <- parallel::detectCores(logical = TRUE)

workers <- min(
  n_workers,
  length(batches),
  if (is.na(available_cores)) n_workers else available_cores
)

message("Starting ", workers, " local workers.")

cl <- parallel::makeCluster(workers, type = "PSOCK")

parallel::clusterEvalQ(
  cl,
  {
    library(data.table)

    # One thread per worker avoids oversubscription.
    data.table::setDTthreads(1L)

    NULL
  }
)

# Workers do not connect to PostgreSQL.

parallel::clusterExport(
  cl,
  varlist = c(
    # Inputs
    "coord_xyz",
    "coord_lon",
    "coord_lat",
    "coord_n_keys",
    "key_vec",
    "key_start",

    # Settings
    "radius_m",
    "nearest_n",
    "earth_radius_m",
    "geodesic_lower_factor",

    # Functions
    "search_chord",
    "empty_coord_pairs",
    "empty_key_pairs",
    "count_neighbor_keys",
    "pairs_within",
    "search_radius_batch",
    "expand_coord_pairs",
    "colocated_pairs",
    "pair_batch"
  ),
  envir = .GlobalEnv
)


## Pass 1: search radius per coordinate ####

# Always recalculated: pass 2 needs every coordinate's
# radius to decide which origin writes each pair.

message("Pass 1: calculating search radii...")

radius_dt <- rbindlist(
  parallel::parLapplyLB(cl, batches, search_radius_batch)
)

setorder(radius_dt, coord_id)

if (
  !identical(radius_dt$coord_id, seq_len(n_coords)) ||
  anyNA(radius_dt) ||
  any(radius_dt$search_radius_m > radius_m[3L]) ||
  any(
    radius_dt$final_search_tier == 1L &
      radius_dt$n_tier1_neighbors < nearest_n
  ) ||
  any(
    radius_dt$n_neighbors < nearest_n &
      radius_dt$final_search_tier != 3L
  )
) {
  stop("Invalid search radii.")
}

coord_radius <- radius_dt$search_radius_m
coord_tier <- radius_dt$final_search_tier

parallel::clusterExport(
  cl,
  varlist = c("coord_radius", "coord_tier"),
  envir = .GlobalEnv
)

coords_dt <- merge(coords_dt, radius_dt, by = "coord_id")

setorder(coords_dt, coord_id)

print(coords_dt[
  ,
  .(
    n_coords = .N,
    n_address_keys = sum(n_address_keys),
    n_below_nearest_n = sum(n_neighbors < nearest_n)
  ),
  keyby = final_search_tier
])


## Check existing progress ####

progress_present <- DBI::dbGetQuery(
  con,
  "
  SELECT to_regclass(
    'analysis.ncpdp_retail_address_key_geodesic_progress'
  ) IS NOT NULL AS present;
  "
)$present[[1]]

if (progress_present) {

  progress <- DBI::dbGetQuery(
    con,
    "
    SELECT *
    FROM analysis.ncpdp_retail_address_key_geodesic_progress
    ORDER BY batch_id;
    "
  )

} else {

  progress <- NULL
}

# Without completed batches nothing depends on the
# coordinate tables, so they are safely recreated.

initialize_outputs <- rebuild ||
  is.null(progress) ||
  nrow(progress) == 0L


## Initialize database outputs ####

if (initialize_outputs) {

  message("Initializing output tables...")

  DBI::dbWithTransaction(
    con,
    {

      DBI::dbExecute(con, "CREATE SCHEMA IF NOT EXISTS analysis;")


      ### Remove previous outputs ####

      # Dependency order. No CASCADE: protect any
      # downstream views. The ncpdp_retail_coord_* tables
      # come from the earlier coordinate-level version of
      # this script.

      for (old_table in c(
        "analysis.ncpdp_retail_address_key_geodesic_progress",
        "analysis.ncpdp_retail_address_key_geodesic_pairs",
        "analysis.ncpdp_retail_coord_geodesic_progress",
        "analysis.ncpdp_retail_coord_geodesic_pairs",
        "analysis.ncpdp_retail_coord_address_keys",
        "analysis.ncpdp_retail_address_keys",
        "analysis.ncpdp_retail_coords"
      )) {

        DBI::dbExecute(
          con,
          paste0("DROP TABLE IF EXISTS ", old_table, ";")
        )
      }


      ### Create coordinate table ####

      DBI::dbExecute(
        con,
        "
        CREATE TABLE analysis.ncpdp_retail_coords (

          coord_id INTEGER PRIMARY KEY,

          longitude DOUBLE PRECISION NOT NULL,
          latitude DOUBLE PRECISION NOT NULL,

          n_address_keys INTEGER NOT NULL,

          n_tier1_neighbors INTEGER NOT NULL,
          n_neighbors INTEGER NOT NULL,
          final_search_tier SMALLINT NOT NULL,
          search_radius_m DOUBLE PRECISION NOT NULL,

          geom geometry(Point, 4326) NOT NULL,

          CONSTRAINT ncpdp_retail_coords_tier_check
            CHECK (final_search_tier IN (1, 2, 3))
        );
        "
      )

      DBI::dbWriteTable(
        con,
        name = "tmp_retail_coords_upload",
        value = as.data.frame(coords_dt),
        temporary = TRUE,
        overwrite = TRUE,
        row.names = FALSE
      )

      n_inserted <- DBI::dbExecute(
        con,
        "
        INSERT INTO analysis.ncpdp_retail_coords (
          coord_id,
          longitude,
          latitude,
          n_address_keys,
          n_tier1_neighbors,
          n_neighbors,
          final_search_tier,
          search_radius_m,
          geom
        )

        SELECT
          coord_id,
          longitude,
          latitude,
          n_address_keys,
          n_tier1_neighbors,
          n_neighbors,
          final_search_tier::smallint,
          search_radius_m,

          ST_SetSRID(
            ST_MakePoint(longitude, latitude),
            4326
          )::geometry(Point, 4326)

        FROM pg_temp.tmp_retail_coords_upload;
        "
      )

      if (n_inserted != n_coords) {
        stop("Coordinate upload row count mismatch.")
      }

      DBI::dbExecute(
        con,
        "DROP TABLE pg_temp.tmp_retail_coords_upload;"
      )

      DBI::dbExecute(
        con,
        "
        CREATE INDEX ncpdp_retail_coords_geom_gix
        ON analysis.ncpdp_retail_coords
        USING GIST (geom);
        "
      )


      ### Create address-key table ####

      # The (updt_address_key, coord_id) unique key lets the
      # pair table check that each key's coord_id is right.

      DBI::dbExecute(
        con,
        "
        CREATE TABLE analysis.ncpdp_retail_address_keys (

          updt_address_key TEXT PRIMARY KEY,

          coord_id INTEGER NOT NULL
            REFERENCES analysis.ncpdp_retail_coords (coord_id),

          CONSTRAINT ncpdp_retail_address_keys_coord_ukey
            UNIQUE (updt_address_key, coord_id)
        );
        "
      )

      DBI::dbWriteTable(
        con,
        name = "tmp_retail_address_keys_upload",
        value = as.data.frame(addr_dt[, .(updt_address_key, coord_id)]),
        temporary = TRUE,
        overwrite = TRUE,
        row.names = FALSE
      )

      n_inserted <- DBI::dbExecute(
        con,
        "
        INSERT INTO analysis.ncpdp_retail_address_keys (
          updt_address_key,
          coord_id
        )

        SELECT
          updt_address_key,
          coord_id

        FROM pg_temp.tmp_retail_address_keys_upload;
        "
      )

      if (n_inserted != n_keys) {
        stop("Address-key upload row count mismatch.")
      }

      DBI::dbExecute(
        con,
        "DROP TABLE pg_temp.tmp_retail_address_keys_upload;"
      )

      DBI::dbExecute(
        con,
        "
        CREATE INDEX ncpdp_retail_address_keys_coord_idx
        ON analysis.ncpdp_retail_address_keys (coord_id);
        "
      )


      ### Create pair output ####

      # Primary and foreign keys are added after bulk
      # insertion, which is much faster than checking them
      # row by row.

      DBI::dbExecute(
        con,
        sprintf(
          "
          CREATE TABLE
          analysis.ncpdp_retail_address_key_geodesic_pairs (

            updt_address_key_1 TEXT NOT NULL,
            updt_address_key_2 TEXT NOT NULL,

            coord_id_1 INTEGER NOT NULL,
            coord_id_2 INTEGER NOT NULL,

            distance_geodesic_m DOUBLE PRECISION NOT NULL,

            -- Each unordered pair is stored once.
            CONSTRAINT ncpdp_retail_ak_pairs_order_check
              CHECK (
                coord_id_1 < coord_id_2
                OR (
                  coord_id_1 = coord_id_2
                  AND updt_address_key_1 COLLATE \"C\"
                    < updt_address_key_2 COLLATE \"C\"
                )
              ),

            CONSTRAINT ncpdp_retail_ak_pairs_distance_check
              CHECK (
                distance_geodesic_m >= 0
                AND distance_geodesic_m <= %.6f
              )
          );
          ",
          radius_m[3L]
        )
      )


      ### Create processing checkpoints ####

      DBI::dbExecute(
        con,
        "
        CREATE TABLE
        analysis.ncpdp_retail_address_key_geodesic_progress (

          batch_id INTEGER PRIMARY KEY,

          coord_id_start INTEGER NOT NULL,
          coord_id_end INTEGER NOT NULL,
          n_origins INTEGER NOT NULL,

          n_coord_pairs BIGINT NOT NULL,
          n_colocated_pairs BIGINT NOT NULL,
          n_pairs BIGINT NOT NULL,

          radius_tier1_m DOUBLE PRECISION NOT NULL,
          radius_tier2_m DOUBLE PRECISION NOT NULL,
          radius_tier3_m DOUBLE PRECISION NOT NULL,
          nearest_n INTEGER NOT NULL,
          batch_size INTEGER NOT NULL,

          n_coords INTEGER NOT NULL,
          n_address_keys INTEGER NOT NULL,
          source_hash TEXT NOT NULL,

          completed_at TIMESTAMPTZ NOT NULL DEFAULT NOW()
        );
        "
      )
    }
  )

  completed_ids <- integer()

} else {

  ### Validate resumed run ####

  settings_match <- all(
    abs(progress$radius_tier1_m - radius_m[1L]) < 1e-6,
    abs(progress$radius_tier2_m - radius_m[2L]) < 1e-6,
    abs(progress$radius_tier3_m - radius_m[3L]) < 1e-6,
    progress$nearest_n == nearest_n,
    progress$batch_size == batch_size,
    progress$n_coords == n_coords,
    progress$n_address_keys == n_keys,
    progress$source_hash == source_hash
  )

  if (!settings_match) {
    stop(
      "Completed batches used different settings or source ",
      "data. Set rebuild = TRUE."
    )
  }

  stored <- as.data.table(DBI::dbGetQuery(
    con,
    "
    SELECT
      coord_id,
      n_neighbors,
      final_search_tier,
      search_radius_m

    FROM analysis.ncpdp_retail_coords

    ORDER BY coord_id;
    "
  ))

  n_existing <- DBI::dbGetQuery(
    con,
    "
    SELECT
      (SELECT COUNT(*)
       FROM analysis.ncpdp_retail_address_keys)
        AS n_address_keys,

      (SELECT COUNT(*)
       FROM analysis.ncpdp_retail_address_key_geodesic_pairs)
        AS n_pairs;
    "
  )

  if (
    nrow(stored) != n_coords ||
    !identical(stored$coord_id, seq_len(n_coords)) ||
    any(stored$n_neighbors != coords_dt$n_neighbors) ||
    any(stored$final_search_tier != coords_dt$final_search_tier) ||
    any(abs(stored$search_radius_m - coords_dt$search_radius_m) > 1e-6) ||
    n_existing$n_address_keys != n_keys ||
    n_existing$n_pairs != sum(progress$n_pairs)
  ) {
    stop(
      "Existing outputs do not match their checkpoints. ",
      "Set rebuild = TRUE."
    )
  }

  completed_ids <- progress$batch_id
}


## Identify pending batches ####

pending <- Filter(
  function(b) !b$batch_id %in% completed_ids,
  batches
)

message(
  "Batches: ", length(batches),
  "; completed: ", length(completed_ids),
  "; remaining: ", length(pending)
)


## Pass 2: calculate and upload pending batches ####

# Workers calculate one group of batches in parallel; the
# main session then uploads each batch in its own
# transaction with its checkpoint.

batch_groups <- split(
  pending,
  ceiling(seq_along(pending) / workers)
)

for (group in batch_groups) {

  group_ids <- vapply(group, `[[`, integer(1), "batch_id")

  message(
    "\nPass 2: batches ",
    min(group_ids), "-", max(group_ids),
    " of ", length(batches)
  )

  results <- parallel::parLapplyLB(cl, group, pair_batch)

  for (item in results) {

    DBI::dbWithTransaction(
      con,
      {

        ### Insert pairs ####

        # RPostgres uploads with PostgreSQL COPY.

        DBI::dbWriteTable(
          con,
          name = "tmp_ak_pairs_upload",
          value = item$pairs,
          temporary = TRUE,
          overwrite = TRUE,
          row.names = FALSE
        )

        n_inserted <- DBI::dbExecute(
          con,
          "
          INSERT INTO
          analysis.ncpdp_retail_address_key_geodesic_pairs (
            updt_address_key_1,
            updt_address_key_2,
            coord_id_1,
            coord_id_2,
            distance_geodesic_m
          )

          SELECT
            updt_address_key_1,
            updt_address_key_2,
            coord_id_1,
            coord_id_2,
            distance_geodesic_m

          FROM pg_temp.tmp_ak_pairs_upload;
          "
        )

        if (n_inserted != item$n_pairs) {
          stop(
            "Pair upload row count mismatch for batch ",
            item$batch_id
          )
        }

        DBI::dbExecute(con, "DROP TABLE pg_temp.tmp_ak_pairs_upload;")


        ### Record successful completion ####

        DBI::dbExecute(
          con,
          sprintf(
            "
            INSERT INTO
            analysis.ncpdp_retail_address_key_geodesic_progress (
              batch_id,
              coord_id_start,
              coord_id_end,
              n_origins,
              n_coord_pairs,
              n_colocated_pairs,
              n_pairs,
              radius_tier1_m,
              radius_tier2_m,
              radius_tier3_m,
              nearest_n,
              batch_size,
              n_coords,
              n_address_keys,
              source_hash
            )

            VALUES (
              %d, %d, %d, %d,
              %.0f, %.0f, %.0f,
              %.6f, %.6f, %.6f,
              %d, %d, %d, %d,
              %s
            );
            ",
            item$batch_id,
            item$coord_id_start,
            item$coord_id_end,
            item$n_origins,
            item$n_coord_pairs,
            item$n_colocated_pairs,
            item$n_pairs,
            radius_m[1L],
            radius_m[2L],
            radius_m[3L],
            nearest_n,
            batch_size,
            n_coords,
            n_keys,
            as.character(DBI::dbQuoteString(con, source_hash))
          )
        )
      }
    )

    message(
      "  Batch ", item$batch_id,
      ": ", format(item$n_pairs, big.mark = ","),
      " address-key pairs"
    )
  }

  rm(results)
  gc(verbose = FALSE)
}

if (length(pending) == 0L) {
  message("All batches are already complete.")
}

parallel::stopCluster(cl)


## Add keys and indexes ####

message("\nAdding keys and indexes...")

DBI::dbExecute(
  con,
  sprintf(
    "SET maintenance_work_mem = %s;",
    as.character(DBI::dbQuoteString(con, index_maintenance_work_mem))
  )
)

# Constraints already present from an earlier run are
# skipped.

existing_constraints <- DBI::dbGetQuery(
  con,
  "
  SELECT conname
  FROM pg_constraint
  WHERE conrelid =
    'analysis.ncpdp_retail_address_key_geodesic_pairs'::regclass;
  "
)$conname


### Primary key ####

if (!"ncpdp_retail_ak_pairs_pkey" %in% existing_constraints) {

  DBI::dbExecute(
    con,
    "
    ALTER TABLE analysis.ncpdp_retail_address_key_geodesic_pairs
    ADD CONSTRAINT ncpdp_retail_ak_pairs_pkey
    PRIMARY KEY (updt_address_key_1, updt_address_key_2);
    "
  )
}


### Foreign keys to the retail address-key table ####

# Composite keys also confirm each coord_id matches its
# address key.

if (!"ncpdp_retail_ak_pairs_key1_fkey" %in% existing_constraints) {

  DBI::dbExecute(
    con,
    "
    ALTER TABLE analysis.ncpdp_retail_address_key_geodesic_pairs
    ADD CONSTRAINT ncpdp_retail_ak_pairs_key1_fkey
    FOREIGN KEY (updt_address_key_1, coord_id_1)
    REFERENCES analysis.ncpdp_retail_address_keys
      (updt_address_key, coord_id);
    "
  )
}

if (!"ncpdp_retail_ak_pairs_key2_fkey" %in% existing_constraints) {

  DBI::dbExecute(
    con,
    "
    ALTER TABLE analysis.ncpdp_retail_address_key_geodesic_pairs
    ADD CONSTRAINT ncpdp_retail_ak_pairs_key2_fkey
    FOREIGN KEY (updt_address_key_2, coord_id_2)
    REFERENCES analysis.ncpdp_retail_address_keys
      (updt_address_key, coord_id);
    "
  )
}


### Reverse lookup index ####

# The primary key serves lookups on updt_address_key_1.

DBI::dbExecute(
  con,
  "
  CREATE INDEX IF NOT EXISTS ncpdp_retail_ak_pairs_key2_idx
  ON analysis.ncpdp_retail_address_key_geodesic_pairs
  (updt_address_key_2);
  "
)

DBI::dbExecute(con, "ANALYZE analysis.ncpdp_retail_address_key_geodesic_pairs;")
DBI::dbExecute(con, "ANALYZE analysis.ncpdp_retail_address_keys;")
DBI::dbExecute(con, "ANALYZE analysis.ncpdp_retail_coords;")


## Add table metadata ####

DBI::dbExecute(
  con,
  "
  COMMENT ON TABLE analysis.ncpdp_retail_coords IS
  'Unique coordinates of geocoded NCPDP retail/IHS address
  keys, pooled across all years of
  stage.ncpdp_retail_pharmacy_year. Neighbor counts are
  other address keys, including co-located keys.
  search_radius_m defines each coordinate''s neighbor list
  in analysis.ncpdp_retail_address_key_geodesic_pairs.';
  "
)

DBI::dbExecute(
  con,
  "
  COMMENT ON TABLE analysis.ncpdp_retail_address_keys IS
  'Every updt_address_key used by a retail/IHS pharmacy-year
  in stage.ncpdp_retail_pharmacy_year, with its coord_id.';
  "
)

DBI::dbExecute(
  con,
  sprintf(
    "
    COMMENT ON TABLE
    analysis.ncpdp_retail_address_key_geodesic_pairs IS
    'WGS84 geodesic distances (meters, Karney) between retail
    updt_address_keys. Each address key''s list: all other
    keys within %s miles; if fewer than %d, the %d nearest
    within %s miles; if still fewer, the %d nearest within
    %s miles (ties kept). Stores the union of all lists,
    each unordered pair once, with coord_id_1 < coord_id_2
    (or key order in C collation for co-located keys). No
    year or operating-status restriction is applied.';
    ",
    format(tier_radius_miles[1L]),
    nearest_n,
    nearest_n,
    format(tier_radius_miles[2L]),
    nearest_n,
    format(tier_radius_miles[3L])
  )
)

DBI::dbExecute(
  con,
  "
  COMMENT ON COLUMN analysis.ncpdp_retail_coords.search_radius_m IS
  'Radius defining this coordinate''s neighbor list: the
  tier-1 radius, or the distance to the nearest_n-th other
  address key, or the tier-3 radius if never reached.';
  "
)

DBI::dbExecute(
  con,
  "
  COMMENT ON COLUMN analysis.ncpdp_retail_coords.final_search_tier IS
  'Widest tier searched. 1 = enough address keys within the
  first radius.';
  "
)


## Validate output ####

progress <- DBI::dbGetQuery(
  con,
  "
  SELECT *
  FROM analysis.ncpdp_retail_address_key_geodesic_progress
  ORDER BY batch_id;
  "
)

if (
  nrow(progress) != length(batches) ||
  !identical(as.integer(progress$batch_id), seq_along(batches))
) {
  stop("Not every batch has a completion checkpoint.")
}

n_pairs <- DBI::dbGetQuery(
  con,
  "
  SELECT COUNT(*) AS n
  FROM analysis.ncpdp_retail_address_key_geodesic_pairs;
  "
)$n[[1]]

if (n_pairs != sum(progress$n_pairs)) {
  stop("Final pair count does not match checkpoints.")
}


## Summary ####

tier_summary <- DBI::dbGetQuery(
  con,
  sprintf(
    "
    SELECT
      final_search_tier,

      COUNT(*) AS n_coords,
      SUM(n_address_keys) AS n_address_keys,

      SUM(
        CASE WHEN n_neighbors < %d
             THEN n_address_keys ELSE 0 END
      ) AS n_keys_below_nearest_n,

      PERCENTILE_CONT(0.5) WITHIN GROUP (
        ORDER BY n_neighbors
      ) AS median_neighbors,

      ROUND(
        MAX(search_radius_m / 1609.344)::numeric,
        1
      ) AS max_search_radius_mi

    FROM analysis.ncpdp_retail_coords

    GROUP BY final_search_tier

    ORDER BY final_search_tier;
    ",
    nearest_n
  )
)

print(tier_summary)

message(
  "\nAddress-key pairs: ",
  format(as.numeric(n_pairs), big.mark = ","),
  " (co-located: ",
  format(sum(as.numeric(progress$n_colocated_pairs)), big.mark = ","),
  ")"
)

# Coordinates still short of nearest_n within the widest
# radius (e.g., remote Alaska, Pacific islands).

short <- DBI::dbGetQuery(
  con,
  sprintf(
    "
    SELECT
      coord_id,
      longitude,
      latitude,
      n_address_keys,
      n_neighbors

    FROM analysis.ncpdp_retail_coords

    WHERE n_neighbors < %d

    ORDER BY n_neighbors, coord_id

    LIMIT 25;
    ",
    nearest_n
  )
)

if (nrow(short) > 0L) {

  message(
    "\nCoordinates with fewer than ", nearest_n,
    " other address keys within ",
    format(tier_radius_miles[3L]), " miles (first 25):"
  )

  print(short)
}

message("\nCompleted: analysis.ncpdp_retail_address_key_geodesic_pairs")


## Clean up ####

# Also run this section by hand if the script stops early.

if (exists("cl")) {
  try(parallel::stopCluster(cl), silent = TRUE)
}

if (DBI::dbIsValid(con)) {
  DBI::dbDisconnect(con)
}

close_ssh_tunnel(tunnel_pid)