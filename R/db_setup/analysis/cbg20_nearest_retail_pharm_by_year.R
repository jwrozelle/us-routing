# Annual nearest retail pharmacy by CBG ####
#
# Geographic method:
#   1. Use existing tract-to-pharmacy pairs for candidates.
#   2. Identify operating retail pharmacies by year.
#   3. Calculate CBG-to-pharmacy WGS84 geodesic distances.
#   4. Select minimum distance, then smallest NCPDP ID.
#
# Years: 2010-2026
#
# Output:
# analysis.cbg20_nearest_retail_pharmacy_by_year
#
# Missing nearest pharmacy among candidates within 20 mi:
#   ncpdp_provider_id = NA
#   distance_geodesic_m = NA
#
# All final database writes are transactional.


## Libraries ####

library(DBI)
library(RPostgres)
library(dplyr)
library(geodist)
library(future.apply)

source(file.path("R", "functions", "db_functions.R"))


## Settings ####

years <- 2010:2026

n_workers <- 4L

# Shortlist closest locations to each tract across all years.
n_tract_candidates <- 100L

# Evaluate these nearest operating locations per tract/year.
n_active_candidates <- 30L

max_distance_m <- 20 * 1609.344

# TRUE starts a new staging calculation.
# The existing published table remains intact until
# all years finish successfully.
rebuild <- FALSE


## Connect ####

tunnel_pid <- start_ssh_tunnel()
con <- set_conn("pharmacy")


## Download CBG centroids ####

message("Downloading CBG centroids...")

cbg.df <- DBI::dbGetQuery(con, "
  SELECT
    cbg_geoid20,
    centroid_lon AS cbg_lon,
    centroid_lat AS cbg_lat
  FROM admin.cbg_2020_enviroatlas_centroids
  ORDER BY cbg_geoid20;
") %>%
  mutate(
    tract_geoid = substr(cbg_geoid20, 1, 11)
  )

stopifnot(
  nrow(cbg.df) > 0,
  !anyDuplicated(cbg.df$cbg_geoid20),
  !anyNA(cbg.df)
)


## Download tract-derived candidate pharmacies ####

# Only retrieve the closest candidate addresses to each
# tract centroid. The precomputed tract distances are
# used for shortlisting, not as CBG distances.
#
# This query scans the existing tract distance pairs once.

message("Downloading tract-derived candidate pharmacies...")

tract_pairs.df <- DBI::dbGetQuery(
  con,
  sprintf("
    SELECT
      tract_geoid,
      address_key,
      distance_geodesic_m AS tract_distance_m
    FROM (
      SELECT
        tract_geoid,
        address_key,
        distance_geodesic_m,

        ROW_NUMBER() OVER (
          PARTITION BY tract_geoid
          ORDER BY distance_geodesic_m, address_key
        ) AS candidate_rank

      FROM analysis.tract20_ncpdp_geodesic_pairs
    ) ranked

    WHERE candidate_rank <= %d;
  ", n_tract_candidates)
)

stopifnot(nrow(tract_pairs.df) > 0)

message(
  "Candidate pairs downloaded: ",
  format(nrow(tract_pairs.df), big.mark = ",")
)


## Download annual operating retail pharmacies ####

message("Downloading operating retail pharmacies...")

pharmacy.df <- DBI::dbGetQuery(
  con,
  sprintf("
    SELECT
      p.data_year,
      p.ncpdp_provider_id,
      p.address_key,
      l.longitude AS pharmacy_lon,
      l.latitude AS pharmacy_lat

    FROM stage.ncpdp_retail_pharmacy_year p

    INNER JOIN stage.ncpdp_locations l
      ON p.address_key = l.address_key

    WHERE p.data_year BETWEEN %d AND %d;
  ", min(years), max(years))
)

stopifnot(
  nrow(pharmacy.df) > 0,
  !anyNA(pharmacy.df),
  all(grepl("^[0-9]+$", pharmacy.df$ncpdp_provider_id))
)

missing_years <- setdiff(
  years,
  unique(pharmacy.df$data_year)
)

if (length(missing_years) > 0L) {
  stop(
    "Missing retail pharmacy-years: ",
    paste(missing_years, collapse = ", "),
    ". Refresh stage.ncpdp_retail_pharmacy_year first."
  )
}


## Check tract candidate coverage ####

unmatched_tracts <- setdiff(
  unique(cbg.df$tract_geoid),
  unique(tract_pairs.df$tract_geoid)
)

if (length(unmatched_tracts) > 0L) {
  warning(
    length(unmatched_tracts),
    " tracts have no precomputed pharmacy candidates."
  )
}


## Initialize staging table ####

DBI::dbWithTransaction(con, {

  DBI::dbExecute(
    con,
    "CREATE SCHEMA IF NOT EXISTS analysis;"
  )

  if (rebuild) {
    DBI::dbExecute(con, "
      DROP TABLE IF EXISTS
      analysis.cbg20_nearest_retail_pharmacy_by_year_build;
    ")
  }

  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS
    analysis.cbg20_nearest_retail_pharmacy_by_year_build (

      cbg_geoid20 TEXT NOT NULL,
      data_year INTEGER NOT NULL,
      ncpdp_provider_id TEXT,
      distance_geodesic_m DOUBLE PRECISION,

      PRIMARY KEY (cbg_geoid20, data_year),

      CHECK (
        (ncpdp_provider_id IS NULL) =
        (distance_geodesic_m IS NULL)
      )
    );
  ")
})


## Identify completed staging years ####

completed.df <- DBI::dbGetQuery(con, "
  SELECT
    data_year,
    COUNT(*) AS n_cbgs
  FROM analysis.cbg20_nearest_retail_pharmacy_by_year_build
  GROUP BY data_year;
")

if (any(completed.df$n_cbgs != nrow(cbg.df))) {
  stop(
    "An incomplete staging year was found. ",
    "Set rebuild = TRUE."
  )
}

pending_years <- setdiff(
  years,
  completed.df$data_year
)

message(
  "Years remaining: ",
  paste(pending_years, collapse = ", ")
)


## Parallel calculations ####

if (length(pending_years) > 0L) {

  workers <- min(n_workers, length(pending_years))

  future::plan(
    future::multisession,
    workers = workers
  )

  options(
    future.globals.maxSize = 12 * 1024^3
  )

  year_batches <- split(
    pending_years,
    ceiling(seq_along(pending_years) / workers)
  )

  for (batch in year_batches) {

    message(
      "\nCalculating: ",
      paste(batch, collapse = ", ")
    )

    results <- future.apply::future_lapply(
      batch,
      function(year_i) {

        ## Operating pharmacies in this year ####

        active.df <- pharmacy.df %>%
          filter(data_year == year_i) %>%
          select(
            ncpdp_provider_id,
            address_key,
            pharmacy_lon,
            pharmacy_lat
          )


        ## Select nearby operating pharmacies by tract ####

        candidates.df <- tract_pairs.df %>%
          inner_join(
            active.df,
            by = "address_key",
            relationship = "many-to-many"
          ) %>%
          group_by(tract_geoid) %>%
          slice_min(
            order_by = tract_distance_m,
            n = n_active_candidates,
            with_ties = TRUE
          ) %>%
          ungroup()


        ## Attach candidate locations to CBGs ####

        cbg_candidates.df <- cbg.df %>%
          inner_join(
            candidates.df,
            by = "tract_geoid",
            relationship = "many-to-many"
          )


        ## Calculate WGS84 geodesic distances ####

        # Karney geodesic distance in meters.
        # No coordinate transformation is needed.

        cbg_candidates.df$distance_geodesic_m <-
          geodist::geodist_vec(
            x1 = cbg_candidates.df$cbg_lon,
            y1 = cbg_candidates.df$cbg_lat,
            x2 = cbg_candidates.df$pharmacy_lon,
            y2 = cbg_candidates.df$pharmacy_lat,
            paired = TRUE,
            measure = "geodesic",
            quiet = TRUE
          )


        ## Select nearest eligible pharmacy ####

        nearest.df <- cbg_candidates.df %>%
          filter(
            is.finite(distance_geodesic_m),
            distance_geodesic_m <= max_distance_m
          ) %>%
          mutate(
            ncpdp_numeric = as.integer(ncpdp_provider_id)
          ) %>%
          arrange(
            cbg_geoid20,
            distance_geodesic_m,
            ncpdp_numeric,
            ncpdp_provider_id
          ) %>%
          distinct(
            cbg_geoid20,
            .keep_all = TRUE
          ) %>%
          select(
            cbg_geoid20,
            ncpdp_provider_id,
            distance_geodesic_m
          )


        ## Retain every CBG ####

        output.df <- cbg.df %>%
          select(cbg_geoid20) %>%
          left_join(
            nearest.df,
            by = "cbg_geoid20"
          ) %>%
          mutate(
            data_year = as.integer(year_i)
          ) %>%
          select(
            cbg_geoid20,
            data_year,
            ncpdp_provider_id,
            distance_geodesic_m
          )

        stopifnot(
          nrow(output.df) == nrow(cbg.df),
          !anyDuplicated(output.df$cbg_geoid20)
        )

        output.df

      },
      future.seed = TRUE
    )


    ## Upload completed years ####

    for (i in seq_along(results)) {

      result.df <- results[[i]]
      year_i <- batch[[i]]

      message(
        "Uploading ", year_i,
        ": ", format(nrow(result.df), big.mark = ","),
        " CBGs"
      )

      DBI::dbWithTransaction(con, {

        DBI::dbWriteTable(
          con,
          name = "tmp_nearest_year",
          value = as.data.frame(result.df),
          temporary = TRUE,
          overwrite = TRUE,
          row.names = FALSE
        )

        n_uploaded <- DBI::dbExecute(con, "
          INSERT INTO
          analysis.cbg20_nearest_retail_pharmacy_by_year_build (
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

          FROM pg_temp.tmp_nearest_year;
        ")

        if (n_uploaded != nrow(cbg.df)) {
          stop("Upload count mismatch for ", year_i)
        }

        DBI::dbExecute(
          con,
          "DROP TABLE pg_temp.tmp_nearest_year;"
        )
      })
    }

    rm(results)
    gc(verbose = FALSE)
  }

  future::plan(future::sequential)
}


## Validate all years ####

final_check.df <- DBI::dbGetQuery(con, "
  SELECT
    data_year,
    COUNT(*) AS n_cbgs
  FROM analysis.cbg20_nearest_retail_pharmacy_by_year_build
  GROUP BY data_year
  ORDER BY data_year;
")

print(final_check.df)

if (
  !setequal(final_check.df$data_year, years) ||
  any(final_check.df$n_cbgs != nrow(cbg.df))
) {
  stop("CBG-year results are incomplete.")
}


## Publish completed table ####

# The existing published table is preserved until
# the complete replacement is ready.

DBI::dbWithTransaction(con, {

  DBI::dbExecute(con, "
    DROP TABLE IF EXISTS
    analysis.cbg20_nearest_retail_pharmacy_by_year;
  ")

  DBI::dbExecute(con, "
    ALTER TABLE
    analysis.cbg20_nearest_retail_pharmacy_by_year_build
    RENAME TO cbg20_nearest_retail_pharmacy_by_year;
  ")

  DBI::dbExecute(con, "
    CREATE INDEX cbg20_nearest_retail_year_idx
    ON analysis.cbg20_nearest_retail_pharmacy_by_year
    (data_year);
  ")

  DBI::dbExecute(con, "
    COMMENT ON TABLE
    analysis.cbg20_nearest_retail_pharmacy_by_year IS
    'Nearest eligible NCPDP retail pharmacy among
    tract-derived candidate locations, 2010-2026.
    CBG-to-pharmacy distances are WGS84 ellipsoidal
    geodesic meters, computed with geodist.
    Missing results indicate no eligible candidate
    within 20 miles. Exact ties use the numerically
    smallest NCPDP Provider ID.';
  ")
})

DBI::dbExecute(
  con,
  "ANALYZE analysis.cbg20_nearest_retail_pharmacy_by_year;"
)


## Summary ####

print(DBI::dbGetQuery(con, "
  SELECT
    data_year,
    COUNT(*) AS n_cbgs,
    COUNT(ncpdp_provider_id) AS n_with_nearest,
    COUNT(*) - COUNT(ncpdp_provider_id) AS n_missing_nearest
  FROM analysis.cbg20_nearest_retail_pharmacy_by_year
  GROUP BY data_year
  ORDER BY data_year;
"))


## Disconnect ####

DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)

message("Completed annual CBG nearest-pharmacy calculation.")