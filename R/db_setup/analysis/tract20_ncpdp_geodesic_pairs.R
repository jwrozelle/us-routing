
# Calculate tract-to-NCPDP geodesic distances ####
#
# PURPOSE
# -------
# For every 2020 EnviroAtlas-derived tract centroid:
#
#   1. Include all NCPDP locations within 20 geodesic miles.
#   2. If fewer than 10 locations, include the nearest 10 overall.
#   3. Retain one row per tract x address_key.
#
# No year, retail, or operating-status filters are applied.
#
# INPUTS
# ------
# admin.tract_2020_enviroatlas_centroids
# stage.ncpdp_locations
#
# OUTPUT
# ------
# analysis.tract20_ncpdp_geodesic_pairs
#
#   tract_geoid
#   address_key
#   distance_geodesic_m
#
# Processing occurs in PostgreSQL, orchestrated by R.
# Each state is processed in a single transaction.
# Completed states are skipped when resuming.


## Load Environment ####

library(DBI)
library(RPostgres)

source(file.path("R", "functions", "db_functions.R"))


## Settings ####

radius_m <- 20 * 1609.344
nearest_n <- 10L

# TRUE: drop previous results and begin again.
# FALSE: resume completed states.
rebuild <- FALSE

# NULL = all states.
# Example: c("11") for Washington, DC.
states_to_run <- NULL


## Connect to database ####

tunnel_pid <- start_ssh_tunnel()
con <- set_conn("pharmacy")


## Validate source data ####

### Check pharmacy locations ####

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


### Check tract centroids ####

invalid_tracts <- DBI::dbGetQuery(
  con,
  "
  SELECT COUNT(*) AS n
  FROM admin.tract_2020_enviroatlas_centroids
  WHERE geom IS NULL
     OR ST_IsEmpty(geom::geometry);
  "
)$n[[1]]

if (invalid_tracts > 0) {
  stop(invalid_tracts, " tracts have missing or empty geometry.")
}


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
        analysis.tract20_ncpdp_geodesic_pairs;
        "
      )

      DBI::dbExecute(
        con,
        "
        DROP TABLE IF EXISTS
        analysis.tract20_ncpdp_geodesic_progress;
        "
      )

      DBI::dbExecute(
        con,
        "
        DROP MATERIALIZED VIEW IF EXISTS
        stage.tract20_centroids_geog;
        "
      )
    }


    ### Create tract centroid cache ####

    # On resume, retain the previous centroid snapshot.
    # On rebuild, create it from the current admin table.

    DBI::dbExecute(
      con,
      "
      CREATE MATERIALIZED VIEW IF NOT EXISTS
      stage.tract20_centroids_geog AS

      SELECT
        geoid::text AS tract_geoid,

        ST_Transform(
          geom::geometry,
          4326
        )::geography(Point, 4326) AS geog_4326

      FROM admin.tract_2020_enviroatlas_centroids

      WHERE geom IS NOT NULL
        AND NOT ST_IsEmpty(geom::geometry);
      "
    )

    DBI::dbExecute(
      con,
      "
      CREATE UNIQUE INDEX IF NOT EXISTS
      tract20_centroids_geog_uidx
      ON stage.tract20_centroids_geog (tract_geoid);
      "
    )

    DBI::dbExecute(
      con,
      "
      CREATE INDEX IF NOT EXISTS
      tract20_centroids_geog_state_idx
      ON stage.tract20_centroids_geog
      ((LEFT(tract_geoid, 2)));
      "
    )


    ### Create distance output ####

    DBI::dbExecute(
      con,
      "
      CREATE TABLE IF NOT EXISTS
      analysis.tract20_ncpdp_geodesic_pairs (

        tract_geoid TEXT NOT NULL,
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
      analysis.tract20_ncpdp_geodesic_progress (

        state_fips TEXT PRIMARY KEY,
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


## Prepare state processing ####

DBI::dbExecute(
  con,
  "ANALYZE stage.tract20_centroids_geog;"
)

DBI::dbExecute(
  con,
  "ANALYZE stage.ncpdp_locations;"
)


### Validate existing checkpoint settings ####

# A resumed job must use the same radius, minimum number,
# and source-location count as its previous batches.

settings_mismatch <- DBI::dbGetQuery(
  con,
  sprintf(
    "
    SELECT COUNT(*) AS n
    FROM analysis.tract20_ncpdp_geodesic_progress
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


### Identify states ####

all_states <- DBI::dbGetQuery(
  con,
  "
  SELECT DISTINCT
    LEFT(tract_geoid, 2) AS state_fips
  FROM stage.tract20_centroids_geog
  ORDER BY state_fips;
  "
)$state_fips

states <- if (is.null(states_to_run)) {
  all_states
} else {
  intersect(all_states, states_to_run)
}

if (length(states) == 0L) {
  stop("No matching states found.")
}


### Identify completed states ####

completed_states <- DBI::dbGetQuery(
  con,
  "
  SELECT state_fips
  FROM analysis.tract20_ncpdp_geodesic_progress;
  "
)$state_fips

states_pending <- setdiff(
  states,
  completed_states
)

message("Selected states: ", length(states))
message("Already completed: ", length(intersect(states, completed_states)))
message("Remaining states: ", length(states_pending))


## Calculate distances by state ####

for (state in states_pending) {

  message("\nProcessing state ", state)

  state_sql <- as.character(
    DBI::dbQuoteString(con, state)
  )

  # Both inserts and the checkpoint are committed together.
  # If either calculation fails, all writes for this state
  # are rolled back.

  counts <- DBI::dbWithTransaction(
    con,
    {

      ### Step 1: All locations within 20 miles ####

      n_within20 <- DBI::dbExecute(
        con,
        sprintf(
          "
          INSERT INTO analysis.tract20_ncpdp_geodesic_pairs (
            tract_geoid,
            address_key,
            distance_geodesic_m
          )

          SELECT
            t.tract_geoid,
            p.address_key,

            ST_Distance(
              t.geog_4326,
              p.geog_4326
            ) AS distance_geodesic_m

          FROM stage.tract20_centroids_geog AS t

          JOIN stage.ncpdp_locations AS p
            ON ST_DWithin(
              t.geog_4326,
              p.geog_4326,
              %.6f
            )

          WHERE LEFT(t.tract_geoid, 2) = %s;
          ",
          radius_m,
          state_sql
        )
      )


      ### Step 2: Nearest-10 fallback ####

      # Only tracts with fewer than 10 locations within
      # 20 miles are included.
      #
      # Use indexed spherical KNN to establish a search
      # radius, then rank candidates by spheroidal distance.
      #
      # Only locations OUTSIDE 20 miles are inserted.
      # This prevents duplicates with Step 1.

      n_fallback <- DBI::dbExecute(
        con,
        sprintf(
          "
          WITH sparse_tracts AS MATERIALIZED (

            SELECT
              t.tract_geoid,
              t.geog_4326

            FROM stage.tract20_centroids_geog AS t

            WHERE LEFT(t.tract_geoid, 2) = %s

              AND NOT EXISTS (

                SELECT 1

                FROM stage.ncpdp_locations AS p

                WHERE ST_DWithin(
                  t.geog_4326,
                  p.geog_4326,
                  %.6f
                )

                LIMIT 1 OFFSET %d
              )
          )

          INSERT INTO analysis.tract20_ncpdp_geodesic_pairs (
            tract_geoid,
            address_key,
            distance_geodesic_m
          )

          SELECT
            t.tract_geoid,
            nn.address_key,
            nn.distance_geodesic_m

          FROM sparse_tracts AS t

          -- Find distance to tenth-nearest location
          -- using indexed spherical KNN.
          CROSS JOIN LATERAL (

            SELECT
              ST_Distance(
                t.geog_4326,
                p.geog_4326,
                FALSE
              ) AS kth_spherical_m

            FROM stage.ncpdp_locations AS p

            ORDER BY
              p.geog_4326 <-> t.geog_4326

            LIMIT 1 OFFSET %d

          ) AS kth

          -- Expand the radius slightly, then select
          -- the 10 nearest by spheroidal distance.
          CROSS JOIN LATERAL (

            SELECT
              p.address_key,

              ST_Distance(
                t.geog_4326,
                p.geog_4326
              ) AS distance_geodesic_m

            FROM stage.ncpdp_locations AS p

            WHERE ST_DWithin(
              t.geog_4326,
              p.geog_4326,
              kth.kth_spherical_m * 1.02 + 1.0
            )

            ORDER BY
              distance_geodesic_m,
              p.address_key

            LIMIT %d

          ) AS nn

          -- Exclude pairs already inserted in Step 1.
          WHERE nn.distance_geodesic_m > %.6f;
          ",
          state_sql,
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
          INSERT INTO analysis.tract20_ncpdp_geodesic_progress (
            state_fips,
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
          state_sql,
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

  message("  State ", state, " committed.")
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
      tract20_ncpdp_geodesic_pairs_uidx
      ON analysis.tract20_ncpdp_geodesic_pairs
      (tract_geoid, address_key);
      "
    )

    DBI::dbExecute(
      con,
      "
      CREATE INDEX IF NOT EXISTS
      tract20_ncpdp_geodesic_pairs_address_idx
      ON analysis.tract20_ncpdp_geodesic_pairs
      (address_key);
      "
    )

    DBI::dbExecute(
      con,
      "
      ANALYZE analysis.tract20_ncpdp_geodesic_pairs;
      "
    )


    ### Add table metadata ####

    DBI::dbExecute(
      con,
      "
      COMMENT ON TABLE analysis.tract20_ncpdp_geodesic_pairs IS
      'Geodesic distances from 2020 EnviroAtlas-derived
      population-weighted tract centroids to all geocoded
      NCPDP locations within 20 miles, with a minimum
      of 10 nearest locations per tract. Distances are
      WGS84 spheroidal meters. No year, retail, or
      operating-status restrictions are applied.';
      "
    )
  }
)


## Validate minimum of 10 locations per tract ####

# Check selected states, including tracts that might
# have no output rows at all.

state_list_sql <- paste(
  as.character(DBI::dbQuoteString(con, states)),
  collapse = ", "
)

insufficient <- DBI::dbGetQuery(
  con,
  sprintf(
    "
    SELECT COUNT(*) AS n

    FROM stage.tract20_centroids_geog AS t

    WHERE LEFT(t.tract_geoid, 2) IN (%s)

      AND NOT EXISTS (

        SELECT 1
        FROM analysis.tract20_ncpdp_geodesic_pairs AS p

        WHERE p.tract_geoid = t.tract_geoid

        LIMIT 1 OFFSET %d
      );
    ",
    state_list_sql,
    nearest_n - 1L
  )
)$n[[1]]

if (insufficient > 0) {
  stop(
    insufficient,
    " tracts have fewer than ",
    nearest_n,
    " locations."
  )
}


## Summary ####

summary.df <- DBI::dbGetQuery(
  con,
  "
  SELECT
    COUNT(*) AS n_states,
    SUM(n_within20) AS n_within20,
    SUM(n_fallback) AS n_fallback,
    SUM(n_within20 + n_fallback) AS n_total_pairs
  FROM analysis.tract20_ncpdp_geodesic_progress;
  "
)

print(summary.df)

message(
  "\nCompleted: analysis.tract20_ncpdp_geodesic_pairs"
)


## Close database connection ####

DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)