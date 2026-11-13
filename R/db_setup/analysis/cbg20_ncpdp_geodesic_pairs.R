
# Calculate annual nearest retail pharmacies locally ####
#
# PURPOSE
# -------
# Identify the nearest operating retail/IHS pharmacy
# to each 2020 Census block-group population-weighted
# centroid for every year from 2010 through 2024.
#
# PROCESS
# -------
# 1. Download narrow source tables from PostgreSQL.
# 2. Create an in-memory spatial index for each year.
# 3. Run years in parallel on the local computer.
# 4. Calculate WGS84 ellipsoidal geodesic distances.
# 5. Verify the nearest pharmacy using an adaptive
#    candidate-expansion algorithm.
# 6. Upload one year at a time to PostgreSQL.
#
# Retail eligibility is already defined in:
# stage.ncpdp_retail_pharmacy_year
#
# OUTPUT
# ------
# analysis.cbg20_nearest_retail_pharmacy_by_year
#
#   cbg_geoid20
#   data_year
#   ncpdp_provider_id
#   distance_geodesic_m
#
# One row per CBG-year.
#
# If no operating retail pharmacy is within 20 miles,
# NCPDP ID and distance are NULL.
#
# Exact distance ties select the numerically smallest
# original NCPDP Provider ID.
#
# No intermediate distance matrix is stored.
# Completed years can be resumed safely.


## Load Environment ####

library(DBI)
library(RPostgres)
library(data.table)
library(parallel)

source(file.path("R", "functions", "db_functions.R"))


## Settings ####

years <- 2010:2024

# Number of local parallel workers.
# Six is a reasonable starting point for the 13900K.
n_workers <- 6L

# Number of CBGs processed per spatial-query chunk.
chunk_size <- 25000L

# Initial number of candidate locations per CBG.
initial_k <- 16L

# Maximum accepted geodesic distance.
radius_m <- 20 * 1609.344

# Mean Earth radius used ONLY for spatial indexing
# and conservative nearest-neighbor certification.
earth_radius_m <- 6371008.8

# Conservative lower bound for WGS84 geodesic length
# relative to spherical great-circle distance.
#
# This factor is deliberately below the minimum
# WGS84/spherical metric ratio.
geodesic_lower_factor <- 0.99

# TRUE = discard existing annual output and rebuild.
# FALSE = verify and skip previously completed years.
rebuild <- FALSE


## Convert geographic coordinates to 3D ####

# The nearest-neighbor index uses unit-sphere Cartesian
# coordinates. Chord distance gives the same ordering
# as spherical great-circle distance.
#
# These are NOT the final distances.

lonlat_xyz <- function(longitude, latitude) {

  lon <- longitude * pi / 180
  lat <- latitude * pi / 180

  cbind(
    x = cos(lat) * cos(lon),
    y = cos(lat) * sin(lon),
    z = sin(lat)
  )
}


## Local nearest-pharmacy calculation ####

calculate_year <- function(year_i) {

  library(data.table)

  ## Select operating pharmacies ####

  sites <- copy(
    pharm_dt[
      data_year == year_i,
      .(
        ncpdp_provider_id,
        longitude,
        latitude
      )
    ]
  )

  if (nrow(sites) == 0L) {
    stop("No operating pharmacy records for ", year_i)
  }

  ## Deduplicate identical coordinates ####

  # When multiple NCPDP IDs occupy exactly the same
  # coordinates, retain the numerically smallest ID.

  sites[
    , numeric_id := as.numeric(ncpdp_provider_id)
  ]

  setorder(
    sites,
    numeric_id,
    ncpdp_provider_id
  )

  sites <- unique(
    sites,
    by = c("longitude", "latitude")
  )

  n_sites <- nrow(sites)

  ## Build yearly spatial index inputs ####

  site_xyz <- lonlat_xyz(
    sites$longitude,
    sites$latitude
  )

  ## Initialize CBG output ####

  n_cbg <- nrow(cbg_dt)

  result <- data.table(
    cbg_geoid20 = cbg_dt$cbg_geoid20,
    data_year = as.integer(year_i),
    ncpdp_provider_id = rep(NA_character_, n_cbg),
    distance_geodesic_m = rep(NA_real_, n_cbg)
  )

  n_refinements <- 0L
  max_k_used <- 0L

  ## Process CBGs in chunks ####

  for (chunk_start in seq.int(
    1L,
    n_cbg,
    by = chunk_size
  )) {

    chunk_rows <- seq.int(
      chunk_start,
      min(chunk_start + chunk_size - 1L, n_cbg)
    )

    # Pending rows are positions within this chunk.
    pending <- seq_along(chunk_rows)

    # Start with 16 candidates, then expand as needed.
    k <- min(initial_k, n_sites)

    repeat {

      n_query <- length(pending)

      if (n_query == 0L) {
        break
      }

      max_k_used <- max(max_k_used, k)

      global_rows <- chunk_rows[pending]

      ## Find nearest spherical candidates ####

      nn <- RANN::nn2(
        data = site_xyz,
        query = cbg_xyz[
          global_rows,
          ,
          drop = FALSE
        ],
        k = k,
        searchtype = "standard",
        eps = 0
      )

      candidate_idx <- nn$nn.idx

      # Flatten in CBG-major order.
      flat_idx <- as.vector(t(candidate_idx))

      ## Calculate actual WGS84 geodesic distances ####

      # paired = TRUE performs elementwise comparisons.
      # measure = "geodesic" uses Karney's algorithm.

      distances <- geodist::geodist_vec(
        x1 = rep(
          cbg_dt$longitude[global_rows],
          each = k
        ),
        y1 = rep(
          cbg_dt$latitude[global_rows],
          each = k
        ),
        x2 = sites$longitude[flat_idx],
        y2 = sites$latitude[flat_idx],
        paired = TRUE,
        measure = "geodesic",
        quiet = TRUE
      )

      if (
        length(distances) != n_query * k ||
        any(!is.finite(distances))
      ) {
        stop(
          "Invalid geodesic distances for year ",
          year_i
        )
      }

      distance_matrix <- matrix(
        distances,
        nrow = n_query,
        ncol = k,
        byrow = TRUE
      )

      ## Identify shortest geodesic distance ####

      best_col <- max.col(
        -distance_matrix,
        ties.method = "first"
      )

      best_distance <- distance_matrix[
        cbind(seq_len(n_query), best_col)
      ]

      ## Resolve exact distance ties ####

      if (k > 1L) {

        tie_rows <- which(
          rowSums(
            distance_matrix == best_distance
          ) > 1L
        )

        for (j in tie_rows) {

          tie_cols <- which(
            distance_matrix[j, ] == best_distance[j]
          )

          tie_site_idx <- candidate_idx[
            j,
            tie_cols
          ]

          # Numeric NCPDP ordering first.
          # Character ordering makes equal numeric
          # representations deterministic.

          tie_order <- order(
            sites$numeric_id[tie_site_idx],
            sites$ncpdp_provider_id[tie_site_idx]
          )

          best_col[j] <- tie_cols[
            tie_order[1L]
          ]
        }
      }

      best_site_idx <- candidate_idx[
        cbind(seq_len(n_query), best_col)
      ]

      ## Certify nearest-neighbor result ####

      # The k-th candidate's spherical distance
      # bounds the distance to all omitted locations.
      #
      # WGS84 geodesic distance is greater than
      # 0.99 times the corresponding spherical
      # great-circle distance.
      #
      # Thus, if the best observed geodesic distance
      # is below that bound, no omitted location
      # can be closer or tied.
      #
      # If all locations were examined, certification
      # is automatic.

      if (k == n_sites) {

        certified <- rep(TRUE, n_query)

      } else {

        kth_chord <- nn$nn.dists[, k]

        kth_spherical_m <- (
          2 * earth_radius_m *
          asin(pmin(kth_chord / 2, 1))
        )

        lower_bound_m <- (
          geodesic_lower_factor *
          kth_spherical_m
        )

        certified <- (
          best_distance < lower_bound_m
        )
      }

      ## Save certified results ####

      certified_rows <- which(certified)

      if (length(certified_rows) > 0L) {

        out_rows <- global_rows[
          certified_rows
        ]

        valid_distance <- (
          best_distance[certified_rows] <= radius_m
        )

        valid_out_rows <- out_rows[valid_distance]

        if (length(valid_out_rows) > 0L) {

          result$ncpdp_provider_id[
            valid_out_rows
          ] <- sites$ncpdp_provider_id[
            best_site_idx[certified_rows][valid_distance]
          ]

          result$distance_geodesic_m[
            valid_out_rows
          ] <- best_distance[
            certified_rows
          ][valid_distance]
        }
      }

      ## Expand unresolved searches ####

      unresolved <- which(!certified)

      if (length(unresolved) == 0L) {
        break
      }

      if (k == n_sites) {
        stop("Failed to resolve all candidate locations.")
      }

      n_refinements <- n_refinements +
        length(unresolved)

      pending <- pending[unresolved]

      k <- min(
        n_sites,
        k * 2L
      )
    }
  }

  ## Final validation ####

  if (
    nrow(result) != n_cbg ||
    anyDuplicated(result$cbg_geoid20) ||
    any(
      is.na(result$ncpdp_provider_id) !=
        is.na(result$distance_geodesic_m)
    ) ||
    any(
      result$distance_geodesic_m > radius_m,
      na.rm = TRUE
    )
  ) {
    stop("Invalid CBG-year output for ", year_i)
  }

  list(
    year = year_i,
    data = as.data.frame(result),
    n_sites = n_sites,
    n_nearest = sum(!is.na(result$ncpdp_provider_id)),
    n_refinements = n_refinements,
    max_k_used = max_k_used
  )
}


## Run database and parallel workflow ####

run_nearest_pharmacy <- function() {

  ## Connect ####

  tunnel_pid <- start_ssh_tunnel()
  con <- set_conn("pharmacy")

  on.exit({

    if (DBI::dbIsValid(con)) {
      DBI::dbDisconnect(con)
    }

    close_ssh_tunnel(tunnel_pid)

  }, add = TRUE)


  ## Validate source tables ####

  required_tables <- c(
    "admin.cbg_2020_enviroatlas_centroids",
    "stage.ncpdp_retail_pharmacy_year",
    "stage.ncpdp_locations"
  )

  for (table_name in required_tables) {

    exists <- DBI::dbGetQuery(
      con,
      sprintf(
        "SELECT to_regclass(%s) IS NOT NULL AS present;",
        as.character(
          DBI::dbQuoteString(con, table_name)
        )
      )
    )$present[[1]]

    if (!exists) {
      stop("Missing prerequisite table: ", table_name)
    }
  }


  ## Download CBG coordinates ####

  message("Downloading CBG centroid coordinates...")

  cbg_dt <- as.data.table(DBI::dbGetQuery(
    con,
    "
    SELECT
      cbg_geoid20,
      centroid_lon AS longitude,
      centroid_lat AS latitude

    FROM admin.cbg_2020_enviroatlas_centroids

    ORDER BY cbg_geoid20;
    "
  ))

  if (
    nrow(cbg_dt) == 0L ||
    anyDuplicated(cbg_dt$cbg_geoid20) ||
    anyNA(cbg_dt) ||
    any(!grepl("^[0-9]{12}$", cbg_dt$cbg_geoid20)) ||
    any(!is.finite(cbg_dt$longitude)) ||
    any(!is.finite(cbg_dt$latitude)) ||
    any(abs(cbg_dt$longitude) > 180) ||
    any(abs(cbg_dt$latitude) > 90)
  ) {
    stop("Invalid CBG centroid data.")
  }

  ## Download all annual eligible pharmacies ####

  message("Downloading operating retail pharmacy-years...")

  pharm_dt <- as.data.table(DBI::dbGetQuery(
    con,
    "
    SELECT
      p.data_year,
      p.ncpdp_provider_id,
      l.longitude,
      l.latitude

    FROM stage.ncpdp_retail_pharmacy_year p

    INNER JOIN stage.ncpdp_locations l
      ON p.address_key = l.address_key

    WHERE p.data_year BETWEEN 2010 AND 2024

    ORDER BY
      p.data_year,
      p.ncpdp_provider_id;
    "
  ))

  if (
    nrow(pharm_dt) == 0L ||
    anyNA(pharm_dt) ||
    any(!grepl(
      "^[0-9]+$",
      pharm_dt$ncpdp_provider_id
    )) ||
    anyDuplicated(
      pharm_dt,
      by = c("data_year", "ncpdp_provider_id")
    ) ||
    any(!is.finite(pharm_dt$longitude)) ||
    any(!is.finite(pharm_dt$latitude)) ||
    any(abs(pharm_dt$longitude) > 180) ||
    any(abs(pharm_dt$latitude) > 90)
  ) {
    stop("Invalid annual pharmacy location data.")
  }

  missing_years <- setdiff(
    years,
    unique(pharm_dt$data_year)
  )

  if (length(missing_years) > 0L) {
    stop(
      "No operating retail records for years: ",
      paste(missing_years, collapse = ", ")
    )
  }


  ## Prepare local inputs ####

  cbg_xyz <- lonlat_xyz(
    cbg_dt$longitude,
    cbg_dt$latitude
  )

  cbg_hash <- digest::digest(
    cbg_dt,
    algo = "sha256"
  )

  # Fingerprints detect changes even if source row
  # counts remain unchanged.

  pharmacy_hashes <- vapply(
    years,
    function(yr) {

      digest::digest(
        pharm_dt[
          data_year == yr,
          .(
            ncpdp_provider_id,
            longitude,
            latitude
          )
        ],
        algo = "sha256"
      )

    },
    character(1)
  )

  names(pharmacy_hashes) <- as.character(years)

  message(
    "Downloaded ",
    format(nrow(cbg_dt), big.mark = ","),
    " CBGs and ",
    format(nrow(pharm_dt), big.mark = ","),
    " pharmacy-year records."
  )


  ## Initialize database outputs ####

  DBI::dbWithTransaction(
    con,
    {

      DBI::dbExecute(
        con,
        "CREATE SCHEMA IF NOT EXISTS analysis;"
      )

      if (rebuild) {

        # No CASCADE: protect downstream dependencies.

        DBI::dbExecute(
          con,
          "
          DROP TABLE IF EXISTS
          analysis.cbg20_nearest_retail_progress;
          "
        )

        DBI::dbExecute(
          con,
          "
          DROP TABLE IF EXISTS
          analysis.cbg20_nearest_retail_pharmacy_by_year;
          "
        )
      }

      DBI::dbExecute(
        con,
        "
        CREATE TABLE IF NOT EXISTS
        analysis.cbg20_nearest_retail_pharmacy_by_year (

          cbg_geoid20 TEXT NOT NULL,
          data_year INTEGER NOT NULL,

          ncpdp_provider_id TEXT,
          distance_geodesic_m DOUBLE PRECISION,

          PRIMARY KEY (cbg_geoid20, data_year),

          CONSTRAINT cbg20_nearest_null_check
            CHECK (
              (ncpdp_provider_id IS NULL) =
              (distance_geodesic_m IS NULL)
            ),

          CONSTRAINT cbg20_nearest_distance_check
            CHECK (
              distance_geodesic_m IS NULL
              OR (
                distance_geodesic_m >= 0
                AND distance_geodesic_m <= 32186.88
              )
            )
        );
        "
      )

      DBI::dbExecute(
        con,
        "
        CREATE TABLE IF NOT EXISTS
        analysis.cbg20_nearest_retail_progress (

          data_year INTEGER PRIMARY KEY,

          n_cbgs INTEGER NOT NULL,
          n_source_pharmacies INTEGER NOT NULL,
          n_with_nearest INTEGER NOT NULL,

          pharmacy_hash TEXT NOT NULL,
          cbg_hash TEXT NOT NULL,

          completed_at TIMESTAMPTZ
            NOT NULL DEFAULT NOW()
        );
        "
      )
    }
  )


  ## Check schema compatibility ####

  expected_progress_cols <- c(
    "data_year",
    "n_cbgs",
    "n_source_pharmacies",
    "n_with_nearest",
    "pharmacy_hash",
    "cbg_hash",
    "completed_at"
  )

  existing_progress_cols <- DBI::dbListFields(
    con,
    DBI::Id(
      schema = "analysis",
      table = "cbg20_nearest_retail_progress"
    )
  )

  if (!identical(
    existing_progress_cols,
    expected_progress_cols
  )) {
    stop(
      "Existing progress table uses the old schema. ",
      "Set rebuild = TRUE to initialize the local workflow."
    )
  }


  ## Identify completed years ####

  progress <- DBI::dbGetQuery(
    con,
    "
    SELECT *
    FROM analysis.cbg20_nearest_retail_progress;
    "
  )

  output_counts <- DBI::dbGetQuery(
    con,
    "
    SELECT
      data_year,
      COUNT(*) AS n

    FROM analysis.cbg20_nearest_retail_pharmacy_by_year

    GROUP BY data_year;
    "
  )

  # An output year without a checkpoint is not considered
  # complete and must not be silently overwritten.

  if (any(
    !output_counts$data_year %in% progress$data_year
  )) {
    stop(
      "Existing output rows lack completion checkpoints. ",
      "Set rebuild = TRUE."
    )
  }

  for (yr in intersect(years, progress$data_year)) {

    p <- progress[
      progress$data_year == yr,
      ,
      drop = FALSE
    ]

    actual_rows <- output_counts$n[
      match(yr, output_counts$data_year)
    ]

    n_source <- sum(
      pharm_dt$data_year == yr
    )

    if (
      is.na(actual_rows) ||
      actual_rows != nrow(cbg_dt) ||
      p$n_cbgs != nrow(cbg_dt) ||
      p$n_source_pharmacies != n_source ||
      p$cbg_hash != cbg_hash ||
      p$pharmacy_hash != pharmacy_hashes[as.character(yr)]
    ) {
      stop(
        "Source data or output changed for ", yr,
        ". Set rebuild = TRUE."
      )
    }
  }

  pending_years <- setdiff(
    years,
    progress$data_year
  )

  if (length(pending_years) == 0L) {

    message("All requested years are already complete.")
    return(invisible(NULL))
  }

  message(
    "Years remaining: ",
    paste(pending_years, collapse = ", ")
  )


  ## Configure local parallel workers ####

  available_cores <- parallel::detectCores(
    logical = TRUE
  )

  workers <- min(
    n_workers,
    length(pending_years),
    if (is.na(available_cores)) n_workers else available_cores
  )

  message("Starting ", workers, " local workers.")

  cl <- parallel::makeCluster(
    workers,
    type = "PSOCK"
  )

  on.exit(
    parallel::stopCluster(cl),
    add = TRUE
  )

  parallel::clusterEvalQ(
    cl,
    library(data.table)
  )

  # Export the downloaded inputs only once.
  # Individual workers do not connect to PostgreSQL.

  parallel::clusterExport(
    cl,
    varlist = c(
      "cbg_dt",
      "cbg_xyz",
      "pharm_dt"
    ),
    envir = environment()
  )

  parallel::clusterExport(
    cl,
    varlist = c(
      "lonlat_xyz",
      "calculate_year",
      "chunk_size",
      "initial_k",
      "radius_m",
      "earth_radius_m",
      "geodesic_lower_factor"
    ),
    envir = .GlobalEnv
  )


  ## Process and upload in batches ####

  year_batches <- split(
    pending_years,
    ceiling(
      seq_along(pending_years) / workers
    )
  )

  for (batch in year_batches) {

    message(
      "\nCalculating locally: ",
      paste(batch, collapse = ", ")
    )

    results <- parallel::parLapplyLB(
      cl,
      batch,
      calculate_year
    )

    ## Upload completed years sequentially ####

    for (item in results) {

      yr <- item$year

      message(
        "Uploading ", yr,
        ": ", format(nrow(item$data), big.mark = ","),
        " CBGs; ",
        format(item$n_nearest, big.mark = ","),
        " with nearest pharmacy."
      )

      DBI::dbWithTransaction(
        con,
        {

          # RPostgres uploads data using PostgreSQL COPY.
          # This temporary table is not persisted.

          DBI::dbWriteTable(
            con,
            name = "tmp_cbg_nearest_upload",
            value = item$data,
            temporary = TRUE,
            overwrite = TRUE,
            row.names = FALSE
          )

          n_inserted <- DBI::dbExecute(
            con,
            "
            INSERT INTO
            analysis.cbg20_nearest_retail_pharmacy_by_year (

              cbg_geoid20,
              data_year,
              ncpdp_provider_id,
              distance_geodesic_m
            )

            SELECT
              cbg_geoid20,
              data_year,
              ncpdp_provider_id,
              distance_geodesic_m

            FROM pg_temp.tmp_cbg_nearest_upload;
            "
          )

          if (n_inserted != nrow(cbg_dt)) {
            stop("Upload row count mismatch for ", yr)
          }

          DBI::dbExecute(
            con,
            sprintf(
              "
              INSERT INTO analysis.cbg20_nearest_retail_progress (

                data_year,
                n_cbgs,
                n_source_pharmacies,
                n_with_nearest,
                pharmacy_hash,
                cbg_hash
              )

              VALUES (
                %d, %d, %d, %d, %s, %s
              );
              ",
              yr,
              nrow(cbg_dt),
              sum(pharm_dt$data_year == yr),
              item$n_nearest,
              as.character(DBI::dbQuoteString(
                con,
                pharmacy_hashes[as.character(yr)]
              )),
              as.character(DBI::dbQuoteString(
                con,
                cbg_hash
              ))
            )
          )

          DBI::dbExecute(
            con,
            "DROP TABLE pg_temp.tmp_cbg_nearest_upload;"
          )
        }
      )

      message(
        "Completed ", yr,
        "; candidate refinements: ",
        item$n_refinements,
        "; maximum candidates examined: ",
        item$max_k_used
      )
    }

    rm(results)
    gc(verbose = FALSE)
  }


  ## Index final output ####

  DBI::dbExecute(
    con,
    "
    CREATE INDEX IF NOT EXISTS
    cbg20_nearest_retail_year_idx

    ON analysis.cbg20_nearest_retail_pharmacy_by_year
    (data_year, cbg_geoid20);
    "
  )

  DBI::dbExecute(
    con,
    "
    CREATE INDEX IF NOT EXISTS
    cbg20_nearest_retail_ncpdp_idx

    ON analysis.cbg20_nearest_retail_pharmacy_by_year
    (ncpdp_provider_id);
    "
  )

  DBI::dbExecute(
    con,
    "
    ANALYZE analysis.cbg20_nearest_retail_pharmacy_by_year;
    "
  )


  ## Add table metadata ####

  DBI::dbExecute(
    con,
    "
    COMMENT ON TABLE
    analysis.cbg20_nearest_retail_pharmacy_by_year IS

    'Nearest operating retail/IHS pharmacy to each 2020
    Census block group for 2010-2024.

    Distances are WGS84 ellipsoidal geodesic meters,
    calculated locally with the Karney geodesic algorithm.

    An exact 3D spherical nearest-neighbor index selects
    candidates. A conservative geometric lower bound
    certifies the final nearest pharmacy, expanding the
    candidate set when necessary.

    Exact distance ties use the numerically smallest
    NCPDP Provider ID.

    NULL indicates no eligible pharmacy within 20 miles.

    Source tables are downloaded from PostgreSQL and
    final CBG-year results are uploaded transactionally.';
    "
  )


  ## Annual summary ####

  summary <- DBI::dbGetQuery(
    con,
    "
    SELECT

      data_year,

      COUNT(*) AS n_cbgs,

      COUNT(ncpdp_provider_id) AS n_with_nearest,

      COUNT(*) - COUNT(ncpdp_provider_id)
        AS n_missing_nearest,

      ROUND(
        AVG(distance_geodesic_m / 1609.344)::numeric,
        2
      ) AS mean_observed_distance_miles

    FROM analysis.cbg20_nearest_retail_pharmacy_by_year

    GROUP BY data_year

    ORDER BY data_year;
    "
  )

  print(summary)

  message(
    "\nCompleted local nearest-pharmacy calculations."
  )
}


## Execute ####

run_nearest_pharmacy()
