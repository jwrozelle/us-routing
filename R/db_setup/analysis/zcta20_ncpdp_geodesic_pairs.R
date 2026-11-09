
# Calculate ZCTA-to-NCPDP geodesic distances ####
#
# PURPOSE
# -------
# For every 2020 EnviroAtlas-derived ZCTA centroid:
#
#   1. Include all NCPDP locations within 20 geodesic miles.
#   2. If fewer than 10 locations, include the nearest 10 overall.
#   3. Retain one row per ZCTA x address_key.
#
# No year, retail, or operating-status filters are applied.
#
# INPUTS
# ------
# admin.zcta_2020_enviroatlas_centroids
# stage.ncpdp_locations
#
# OUTPUT
# ------
# analysis.zcta20_ncpdp_geodesic_pairs
#
#   zcta_geoid20
#   address_key
#   distance_geodesic_m
#
# Processing occurs in PostgreSQL, orchestrated by R.
# Each two-digit ZCTA prefix is processed in one transaction.
# Completed batches are skipped when resuming.


## Load Environment ####

library(DBI)
library(RPostgres)

source(file.path("R", "functions", "db_functions.R"))


## Settings ####

radius_m <- 20 * 1609.344
nearest_n <- 10L

# TRUE: drop previous results and begin again.
# FALSE: resume completed batches.
rebuild <- FALSE

# NULL = all ZCTAs.
# Example: c("20") for ZCTAs beginning with 20.
prefixes_to_run <- NULL


## Connect to database ####

tunnel_pid <- start_ssh_tunnel()
con <- set_conn("pharmacy")


## Validate source data ####

### Check NCPDP locations ####

location_count <- DBI::dbGetQuery(
  con,
  "
  SELECT COUNT(*) AS n
  FROM stage.ncpdp_locations;
  "
)$n[[1]]

if (location_count < nearest_n) {
  stop("Insufficient NCPDP locations for nearest-neighbor search.")
}

message(
  "NCPDP locations: ",
  format(location_count, big.mark = ",")
)


### Check ZCTA centroids ####

invalid_zctas <- DBI::dbGetQuery(
  con,
  "
  SELECT COUNT(*) AS n
  FROM admin.zcta_2020_enviroatlas_centroids
  WHERE zcta_geoid20 IS NULL
     OR zcta_geoid20::text !~ '^[0-9]{5}$'
     OR geom IS NULL
     OR ST_IsEmpty(geom::geometry);
  "
)$n[[1]]

if (invalid_zctas > 0) {
  stop(invalid_zctas, " ZCTAs have invalid identifiers or geometry.")
}

zcta_count <- DBI::dbGetQuery(
  con,
  "
  SELECT COUNT(*) AS n
  FROM admin.zcta_2020_enviroatlas_centroids;
  "
)$n[[1]]

message(
  "ZCTA centroids: ",
  format(zcta_count, big.mark = ",")
)


## Initialize output and centroid cache ####

DBI::dbWithTransaction(
  con,
  {

    ### Ensure schemas exist ####

    DBI::dbExecute(
      con,
      "CREATE SCHEMA IF NOT EXISTS stage;"
    )

    DBI::dbExecute(
      con,
      "CREATE SCHEMA IF NOT EXISTS analysis;"
    )


    ### Delete old results when rebuilding ####

    if (rebuild) {

      DBI::dbExecute(
        con,
        "
        DROP TABLE IF EXISTS
        analysis.zcta20_ncpdp_geodesic_pairs;
        "
      )

      DBI::dbExecute(
        con,
        "
        DROP TABLE IF EXISTS
        analysis.zcta20_ncpdp_geodesic_progress;
        "
      )

      DBI::dbExecute(
        con,
        "
        DROP MATERIALIZED VIEW IF EXISTS
        stage.zcta20_centroids_geog;
        "
      )
    }


    ### Create ZCTA centroid cache ####

    DBI::dbExecute(
      con,
      "
      CREATE MATERIALIZED VIEW IF NOT EXISTS
      stage.zcta20_centroids_geog AS

      SELECT
        zcta_geoid20::text AS zcta_geoid20,

        ST_Transform(
          geom::geometry,
          4326
        )::geography(Point, 4326) AS geog_4326

      FROM admin.zcta_2020_enviroatlas_centroids

      WHERE geom IS NOT NULL
        AND NOT ST_IsEmpty(geom::geometry);
      "
    )


    ### Index centroid cache ####

    DBI::dbExecute(
      con,
      "
      CREATE UNIQUE INDEX IF NOT EXISTS
      zcta20_centroids_geog_uidx
      ON stage.zcta20_centroids_geog (zcta_geoid20);
      "
    )

    DBI::dbExecute(
      con,
      "
      CREATE INDEX IF NOT EXISTS
      zcta20_centroids_prefix_idx
      ON stage.zcta20_centroids_geog
      ((LEFT(zcta_geoid20, 2)));
      "
    )


    ### Create distance output ####

    DBI::dbExecute(
      con,
      "
      CREATE TABLE IF NOT EXISTS
      analysis.zcta20_ncpdp_geodesic_pairs (

        zcta_geoid20 TEXT NOT NULL,
        address_key TEXT NOT NULL,
        distance_geodesic_m DOUBLE PRECISION NOT NULL

      );
      "
    )


    ### Create processing checkpoints ####

    DBI::dbExecute(
      con,
      "
      CREATE TABLE IF NOT EXISTS
      analysis.zcta20_ncpdp_geodesic_progress (

        zcta_prefix2 TEXT PRIMARY KEY,
        radius_m DOUBLE PRECISION NOT NULL,
        nearest_n INTEGER NOT NULL,
        source_location_count BIGINT NOT NULL,
        n_within20 BIGINT NOT NULL,
        n_fallback BIGINT NOT NULL,
        completed_at TIMESTAMPTZ NOT NULL DEFAULT NOW()

      );
      "
    )
  }
)


## Prepare batch processing ####

DBI::dbExecute(
  con,
  "ANALYZE stage.zcta20_centroids_geog;"
)

DBI::dbExecute(
  con,
  "ANALYZE stage.ncpdp_locations;"
)


### Check cached centroid count ####

cached_zcta_count <- DBI::dbGetQuery(
  con,
  "
  SELECT COUNT(*) AS n
  FROM stage.zcta20_centroids_geog;
  "
)$n[[1]]

if (cached_zcta_count != zcta_count) {
  stop(
    "ZCTA centroid cache differs from the source table. ",
    "Set rebuild = TRUE."
  )
}


### Validate existing checkpoint settings ####

settings_mismatch <- DBI::dbGetQuery(
  con,
  sprintf(
    "
    SELECT COUNT(*) AS n
    FROM analysis.zcta20_ncpdp_geodesic_progress
    WHERE radius_m <> %.6f
       OR nearest_n <> %d
       OR source_location_count <> %s;
    ",
    radius_m,
    nearest_n,
    as.character(location_count)
  )
)$n[[1]]

if (settings_mismatch > 0) {
  stop(
    "Previous batches used different settings or a different ",
    "source-location count. Set rebuild = TRUE."
  )
}


### Identify ZCTA prefixes ####

# ZCTA identifiers are five digits and do not contain state FIPS.
# We use the first two digits only to divide the workload.
# Pharmacy searches remain nationwide.

all_prefixes <- DBI::dbGetQuery(
  con,
  "
  SELECT DISTINCT
    LEFT(zcta_geoid20, 2) AS zcta_prefix2
  FROM stage.zcta20_centroids_geog
  ORDER BY zcta_prefix2;
  "
)$zcta_prefix2

prefixes <- if (is.null(prefixes_to_run)) {
  all_prefixes
} else {
  intersect(all_prefixes, prefixes_to_run)
}

if (length(prefixes) == 0L) {
  stop("No matching ZCTA prefixes found.")
}


### Identify completed batches ####

completed_prefixes <- DBI::dbGetQuery(
  con,
  "
  SELECT zcta_prefix2
  FROM analysis.zcta20_ncpdp_geodesic_progress;
  "
)$zcta_prefix2

prefixes_pending <- setdiff(
  prefixes,
  completed_prefixes
)

message("Selected prefixes: ", length(prefixes))
message(
  "Already completed: ",
  length(intersect(prefixes, completed_prefixes))
)
message("Remaining batches: ", length(prefixes_pending))


## Calculate distances by ZCTA prefix ####

for (prefix in prefixes_pending) {

  message("\nProcessing ZCTA prefix ", prefix)

  prefix_sql <- as.character(
    DBI::dbQuoteString(con, prefix)
  )

  # Both distance inserts and the checkpoint are committed
  # together. A failed batch is rolled back completely.

  counts <- DBI::dbWithTransaction(
    con,
    {

      ### Step 1: All locations within 20 miles ####

      n_within20 <- DBI::dbExecute(
        con,
        sprintf(
          "
          INSERT INTO analysis.zcta20_ncpdp_geodesic_pairs (
            zcta_geoid20,
            address_key,
            distance_geodesic_m
          )

          SELECT
            z.zcta_geoid20,
            p.address_key,

            ST_Distance(
              z.geog_4326,
              p.geog_4326
            ) AS distance_geodesic_m

          FROM stage.zcta20_centroids_geog AS z

          JOIN stage.ncpdp_locations AS p
            ON ST_DWithin(
              z.geog_4326,
              p.geog_4326,
              %.6f
            )

          WHERE LEFT(z.zcta_geoid20, 2) = %s;
          ",
          radius_m,
          prefix_sql
        )
      )


      ### Step 2: Nearest-10 fallback ####

      # Only ZCTAs with fewer than 10 locations within
      # 20 miles are included.
      #
      # Indexed spherical KNN establishes a search radius.
      # Candidate locations are then ranked by their
      # exact spheroidal distances.
      #
      # Only distances greater than 20 miles are inserted,
      # preventing duplicates with Step 1.

      n_fallback <- DBI::dbExecute(
        con,
        sprintf(
          "
          WITH sparse_zctas AS MATERIALIZED (

            SELECT
              z.zcta_geoid20,
              z.geog_4326

            FROM stage.zcta20_centroids_geog AS z

            WHERE LEFT(z.zcta_geoid20, 2) = %s

              AND NOT EXISTS (

                SELECT 1

                FROM stage.ncpdp_locations AS p

                WHERE ST_DWithin(
                  z.geog_4326,
                  p.geog_4326,
                  %.6f
                )

                LIMIT 1 OFFSET %d
              )
          )

          INSERT INTO analysis.zcta20_ncpdp_geodesic_pairs (
            zcta_geoid20,
            address_key,
            distance_geodesic_m
          )

          SELECT
            z.zcta_geoid20,
            nn.address_key,
            nn.distance_geodesic_m

          FROM sparse_zctas AS z

          -- Find the tenth-nearest spherical distance
          -- using the geography GiST index.
          CROSS JOIN LATERAL (

            SELECT
              ST_Distance(
                z.geog_4326,
                p.geog_4326,
                FALSE
              ) AS kth_spherical_m

            FROM stage.ncpdp_locations AS p

            ORDER BY
              p.geog_4326 <-> z.geog_4326

            LIMIT 1 OFFSET %d

          ) AS kth

          -- Expand the candidate radius slightly and
          -- select the 10 nearest by spheroidal distance.
          CROSS JOIN LATERAL (

            SELECT
              p.address_key,

              ST_Distance(
                z.geog_4326,
                p.geog_4326
              ) AS distance_geodesic_m

            FROM stage.ncpdp_locations AS p

            WHERE ST_DWithin(
              z.geog_4326,
              p.geog_4326,
              kth.kth_spherical_m * 1.02 + 1.0
            )

            ORDER BY
              distance_geodesic_m,
              p.address_key

            LIMIT %d

          ) AS nn

          WHERE nn.distance_geodesic_m > %.6f;
          ",
          prefix_sql,
          radius_m,
          nearest_n - 1L,
          nearest_n - 1L,
          nearest_n,
          radius_m
        )
      )


      ### Step 3: Record successful completion ####

      DBI::dbExecute(
        con,
        sprintf(
          "
          INSERT INTO analysis.zcta20_ncpdp_geodesic_progress (
            zcta_prefix2,
            radius_m,
            nearest_n,
            source_location_count,
            n_within20,
            n_fallback
          )

          VALUES (
            %s,
            %.6f,
            %d,
            %s,
            %s,
            %s
          );
          ",
          prefix_sql,
          radius_m,
          nearest_n,
          as.character(location_count),
          as.character(n_within20),
          as.character(n_fallback)
        )
      )

      list(
        within20 = n_within20,
        fallback = n_fallback
      )
    }
  )

  message(
    "  Within 20 miles: ",
    format(counts$within20, big.mark = ",")
  )

  message(
    "  Fallback pairs: ",
    format(counts$fallback, big.mark = ",")
  )

  message("  Prefix ", prefix, " committed.")
}


## Index and validate output ####

DBI::dbWithTransaction(
  con,
  {

    ### Create indexes after bulk insertion ####

    DBI::dbExecute(
      con,
      "
      CREATE UNIQUE INDEX IF NOT EXISTS
      zcta20_ncpdp_geodesic_pairs_uidx
      ON analysis.zcta20_ncpdp_geodesic_pairs
      (zcta_geoid20, address_key);
      "
    )

    DBI::dbExecute(
      con,
      "
      CREATE INDEX IF NOT EXISTS
      zcta20_ncpdp_geodesic_pairs_address_idx
      ON analysis.zcta20_ncpdp_geodesic_pairs
      (address_key);
      "
    )

    DBI::dbExecute(
      con,
      "
      ANALYZE analysis.zcta20_ncpdp_geodesic_pairs;
      "
    )


    ### Add table metadata ####

    DBI::dbExecute(
      con,
      "
      COMMENT ON TABLE analysis.zcta20_ncpdp_geodesic_pairs IS
      'Geodesic distances from 2020 EnviroAtlas-derived
      population-weighted ZCTA centroids to all geocoded
      NCPDP locations within 20 miles, with a minimum
      of 10 nearest locations per ZCTA. Distances are
      WGS84 spheroidal meters. No year, retail, or
      operating-status restrictions are applied.';
      "
    )
  }
)


## Validate minimum of 10 locations per ZCTA ####

# Include ZCTAs that might have no output rows at all.

prefix_list_sql <- paste(
  as.character(DBI::dbQuoteString(con, prefixes)),
  collapse = ", "
)

insufficient <- DBI::dbGetQuery(
  con,
  sprintf(
    "
    SELECT COUNT(*) AS n

    FROM stage.zcta20_centroids_geog AS z

    WHERE LEFT(z.zcta_geoid20, 2) IN (%s)

      AND NOT EXISTS (

        SELECT 1
        FROM analysis.zcta20_ncpdp_geodesic_pairs AS p

        WHERE p.zcta_geoid20 = z.zcta_geoid20

        LIMIT 1 OFFSET %d
      );
    ",
    prefix_list_sql,
    nearest_n - 1L
  )
)$n[[1]]

if (insufficient > 0) {
  stop(
    insufficient,
    " ZCTAs have fewer than ",
    nearest_n,
    " locations."
  )
}


## Summary ####

summary.df <- DBI::dbGetQuery(
  con,
  "
  SELECT
    COUNT(*) AS n_batches,
    SUM(n_within20) AS n_within20,
    SUM(n_fallback) AS n_fallback,
    SUM(n_within20 + n_fallback) AS n_total_pairs
  FROM analysis.zcta20_ncpdp_geodesic_progress;
  "
)

print(summary.df)

message(
  "\nCompleted: analysis.zcta20_ncpdp_geodesic_pairs"
)


## Close database connection ####

DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)
