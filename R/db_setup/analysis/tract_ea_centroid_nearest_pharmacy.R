


library(DBI)
library(RPostgres)
library(future)
library(future.apply)
library(data.table)

# ---------------------------------------------------------------------
# 0. Connect to PostgreSQL
# ---------------------------------------------------------------------

con <- DBI::dbConnect(
  RPostgres::Postgres(),
  host = "localhost",
  port = 5433,
  dbname = "pharmacy",
  user = Sys.getenv("POSTGRES_USER"),
  password = Sys.getenv("POSTGRES_PW")
)

# Store connection arguments for worker processes.
# Each parallel worker must open its own DB connection.
db_args <- list(
  host = "localhost",
  port = 5433,
  dbname = "pharmacy",
  user = Sys.getenv("POSTGRES_USER"),
  password = Sys.getenv("POSTGRES_PW")
)


# ---------------------------------------------------------------------
# 1. Supporting indexes on source tables
#
# These support source-table joins, tract lookup, and spatial search.
# They are safe to rerun.
# ---------------------------------------------------------------------

DBI::dbExecute(con, "
CREATE INDEX IF NOT EXISTS tract_2020_enviroatlas_centroids_geoid_idx
ON admin.tract_2020_enviroatlas_centroids (geoid);
")

DBI::dbExecute(con, "
CREATE INDEX IF NOT EXISTS tract_2020_enviroatlas_centroids_geom_gix
ON admin.tract_2020_enviroatlas_centroids
USING gist ((geom::geometry));
")

DBI::dbExecute(con, "
CREATE INDEX IF NOT EXISTS pharmacy_locations_addresskey_idx
ON admin.pharmacy_locations (addresskey);
")

DBI::dbExecute(con, "
CREATE INDEX IF NOT EXISTS pharmacy_locations_geom_gix
ON admin.pharmacy_locations
USING gist ((geom::geometry));
")

DBI::dbExecute(con, "
CREATE INDEX IF NOT EXISTS pharmacy_year_year_ncpdpid_idx
ON raw.pharmacy_year (year, ncpdpid);
")

DBI::dbExecute(con, "
CREATE INDEX IF NOT EXISTS pharmacy_year_year_addresskey_idx
ON raw.pharmacy_year (year, addresskey);
")


# ---------------------------------------------------------------------
# 2. Create standardized tract centroid helper materialized view
#
# This avoids transforming tract geometries repeatedly inside the nearest
# pharmacy search.
#
# geom_4326 is used for fast KNN ordering.
# geog_4326 is used for final geodesic distance in meters.
#
# geom::geometry makes this robust whether the source column is geometry
# or geography.
# ---------------------------------------------------------------------

DBI::dbExecute(con, "
DROP MATERIALIZED VIEW IF EXISTS analysis.tract_2020_enviroatlas_centroids_4326;
")

DBI::dbExecute(con, "
CREATE MATERIALIZED VIEW analysis.tract_2020_enviroatlas_centroids_4326 AS
SELECT
    geoid AS tract_geoid,
    ST_Transform(geom::geometry, 4326) AS geom_4326,
    ST_Transform(geom::geometry, 4326)::geography AS geog_4326
FROM admin.tract_2020_enviroatlas_centroids
WHERE geom IS NOT NULL;
")

DBI::dbExecute(con, "
CREATE UNIQUE INDEX tract_2020_enviroatlas_centroids_4326_uidx
ON analysis.tract_2020_enviroatlas_centroids_4326 (tract_geoid);
")

DBI::dbExecute(con, "
CREATE INDEX tract_2020_enviroatlas_centroids_4326_state_idx
ON analysis.tract_2020_enviroatlas_centroids_4326 ((substr(tract_geoid, 1, 2)));
")

DBI::dbExecute(con, "
CREATE INDEX tract_2020_enviroatlas_centroids_4326_geom_gix
ON analysis.tract_2020_enviroatlas_centroids_4326
USING gist (geom_4326);
")


# ---------------------------------------------------------------------
# 3. Create standardized pharmacy-year helper materialized view
#
# This does the cleanup once:
#   - keeps valid year/ncpdpid/addresskey rows
#   - joins each pharmacy-year record to its unique location
#   - deduplicates repeated year/ncpdpid/addresskey/location combinations
#   - stores geometry/geography in EPSG:4326
#
# The final nearest-neighbor stage uses this helper view rather than repeatedly
# querying and deduplicating raw.pharmacy_year.
# ---------------------------------------------------------------------

DBI::dbExecute(con, "
DROP MATERIALIZED VIEW IF EXISTS analysis.pharmacy_year_locations_4326;
")

DBI::dbExecute(con, "
CREATE MATERIALIZED VIEW analysis.pharmacy_year_locations_4326 AS
SELECT DISTINCT
    py.year,
    py.ncpdpid,
    py.addresskey,
    ST_Transform(pl.geom::geometry, 4326) AS geom_4326,
    ST_Transform(pl.geom::geometry, 4326)::geography AS geog_4326
FROM raw.pharmacy_year py
JOIN admin.pharmacy_locations pl
  ON pl.addresskey = py.addresskey
WHERE py.year IS NOT NULL
  AND py.ncpdpid IS NOT NULL
  AND py.addresskey IS NOT NULL
  AND pl.geom IS NOT NULL;
")

DBI::dbExecute(con, "
CREATE INDEX pharmacy_year_locations_4326_year_idx
ON analysis.pharmacy_year_locations_4326 (year);
")

DBI::dbExecute(con, "
CREATE INDEX pharmacy_year_locations_4326_year_ncpdpid_idx
ON analysis.pharmacy_year_locations_4326 (year, ncpdpid);
")

DBI::dbExecute(con, "
CREATE INDEX pharmacy_year_locations_4326_addresskey_idx
ON analysis.pharmacy_year_locations_4326 (addresskey);
")

DBI::dbExecute(con, "
CREATE INDEX pharmacy_year_locations_4326_geom_gix
ON analysis.pharmacy_year_locations_4326
USING gist (geom_4326);
")


# ---------------------------------------------------------------------
# 4. Drop any existing final output object
#
# This handles table/materialized-view/view conflicts from previous versions.
# ---------------------------------------------------------------------

DBI::dbExecute(con, "
DO $$
DECLARE
    obj_kind char;
BEGIN
    SELECT c.relkind
    INTO obj_kind
    FROM pg_class c
    JOIN pg_namespace n
      ON n.oid = c.relnamespace
    WHERE n.nspname = 'analysis'
      AND c.relname = 'tract_2020_nearest_pharmacy_by_year';

    IF obj_kind = 'r' THEN
        DROP TABLE analysis.tract_2020_nearest_pharmacy_by_year;
    ELSIF obj_kind = 'm' THEN
        DROP MATERIALIZED VIEW analysis.tract_2020_nearest_pharmacy_by_year;
    ELSIF obj_kind = 'v' THEN
        DROP VIEW analysis.tract_2020_nearest_pharmacy_by_year;
    END IF;
END $$;
")


# ---------------------------------------------------------------------
# 5. Create final output table
#
# This is a regular table rather than a materialized view because we are
# inserting state-year chunks in parallel. Indexes are created after insertion
# for better write performance.
# ---------------------------------------------------------------------

DBI::dbExecute(con, "
CREATE TABLE analysis.tract_2020_nearest_pharmacy_by_year (
    tract_geoid text NOT NULL,
    year integer NOT NULL,
    ncpdpid text NOT NULL,
    addresskey text NOT NULL,
    distance_meters double precision NOT NULL,
    distance_miles double precision NOT NULL
);
")


# ---------------------------------------------------------------------
# 6. Build state-year job list
#
# Each job inserts results for one state FIPS and one year.
# Pharmacies are not restricted to the same state, so nearest pharmacy can
# still be across state borders.
# ---------------------------------------------------------------------

years <- DBI::dbGetQuery(con, "
SELECT DISTINCT year
FROM analysis.pharmacy_year_locations_4326
ORDER BY year;
")$year

states <- DBI::dbGetQuery(con, "
SELECT DISTINCT substr(tract_geoid, 1, 2) AS state_fips
FROM analysis.tract_2020_enviroatlas_centroids_4326
ORDER BY state_fips;
")$state_fips

jobs <- data.table::CJ(
  year = years,
  state_fips = states,
  sorted = TRUE
)

message("Total jobs: ", nrow(jobs))


# ---------------------------------------------------------------------
# 7. Define one state-year insert job
#
# For each tract in the state-year chunk:
#   - find the 50 nearest candidate pharmacies using fast geometry KNN
#   - calculate exact geodesic distances in meters
#   - keep the nearest pharmacy
#
# LIMIT 50 is the speed/accuracy tradeoff. Increase if you want to be more
# conservative, decrease if you want the job to run faster.
# ---------------------------------------------------------------------

insert_nearest_for_job <- function(year_i, state_fips_i, db_args) {

  con_i <- DBI::dbConnect(
    RPostgres::Postgres(),
    host = db_args$host,
    port = db_args$port,
    dbname = db_args$dbname,
    user = db_args$user,
    password = db_args$password
  )

  on.exit(DBI::dbDisconnect(con_i), add = TRUE)

  year_sql <- as.character(DBI::dbQuoteLiteral(con_i, year_i))
  state_sql <- as.character(DBI::dbQuoteLiteral(con_i, state_fips_i))

  DBI::dbExecute(con_i, sprintf("
    INSERT INTO analysis.tract_2020_nearest_pharmacy_by_year (
        tract_geoid,
        year,
        ncpdpid,
        addresskey,
        distance_meters,
        distance_miles
    )

    SELECT
        t.tract_geoid,
        %s::integer AS year,
        nn.ncpdpid,
        nn.addresskey,
        nn.distance_meters,
        nn.distance_meters / 1609.344 AS distance_miles

    FROM analysis.tract_2020_enviroatlas_centroids_4326 t

    CROSS JOIN LATERAL (

        SELECT
            cand.ncpdpid,
            cand.addresskey,
            cand.distance_meters

        FROM (

            SELECT
                p.ncpdpid,
                p.addresskey,
                ST_Distance(t.geog_4326, p.geog_4326) AS distance_meters

            FROM analysis.pharmacy_year_locations_4326 p

            WHERE p.year = %s::integer

            ORDER BY
                p.geom_4326 <-> t.geom_4326

            LIMIT 50

        ) cand

        ORDER BY
            cand.distance_meters,
            cand.ncpdpid,
            cand.addresskey

        LIMIT 1

    ) nn

    WHERE substr(t.tract_geoid, 1, 2) = %s;
  ", year_sql, year_sql, state_sql))

  invisible(NULL)
}


# ---------------------------------------------------------------------
# 8. Run state-year jobs in parallel
#
# Six workers means six simultaneous DB connections, each running a spatial
# insert query. This should use more of the 8-core cloud box without going
# straight to full saturation.
# ---------------------------------------------------------------------

future::plan(future::multisession, workers = 6)

future.apply::future_lapply(
  seq_len(nrow(jobs)),
  function(i) {
    message(
      "Processing job ", i, " of ", nrow(jobs),
      ": year = ", jobs$year[i],
      ", state_fips = ", jobs$state_fips[i]
    )

    insert_nearest_for_job(
      year_i = jobs$year[i],
      state_fips_i = jobs$state_fips[i],
      db_args = db_args
    )

    NULL
  },
  future.seed = TRUE
)

future::plan(future::sequential)


# ---------------------------------------------------------------------
# 9. Index final output table
#
# Create indexes after insertion. This is usually faster than maintaining
# indexes during all parallel inserts.
# ---------------------------------------------------------------------

DBI::dbExecute(con, "
CREATE UNIQUE INDEX tract_2020_nearest_pharmacy_by_year_uidx
ON analysis.tract_2020_nearest_pharmacy_by_year (tract_geoid, year);
")

DBI::dbExecute(con, "
CREATE INDEX tract_2020_nearest_pharmacy_by_year_year_idx
ON analysis.tract_2020_nearest_pharmacy_by_year (year);
")

DBI::dbExecute(con, "
CREATE INDEX tract_2020_nearest_pharmacy_by_year_ncpdpid_idx
ON analysis.tract_2020_nearest_pharmacy_by_year (ncpdpid);
")

DBI::dbExecute(con, "
CREATE INDEX tract_2020_nearest_pharmacy_by_year_addresskey_idx
ON analysis.tract_2020_nearest_pharmacy_by_year (addresskey);
")


# ---------------------------------------------------------------------
# 10. QA final output
# ---------------------------------------------------------------------

DBI::dbGetQuery(con, "
SELECT
    COUNT(*) AS n_rows,
    COUNT(DISTINCT tract_geoid) AS n_tracts,
    COUNT(DISTINCT year) AS n_years
FROM analysis.tract_2020_nearest_pharmacy_by_year;
")

DBI::dbGetQuery(con, "
SELECT
    year,
    COUNT(*) AS n_tracts,
    MIN(distance_meters) AS min_distance_meters,
    PERCENTILE_CONT(0.5) WITHIN GROUP (ORDER BY distance_meters) AS median_distance_meters,
    MAX(distance_meters) AS max_distance_meters,
    MIN(distance_miles) AS min_distance_miles,
    PERCENTILE_CONT(0.5) WITHIN GROUP (ORDER BY distance_miles) AS median_distance_miles,
    MAX(distance_miles) AS max_distance_miles
FROM analysis.tract_2020_nearest_pharmacy_by_year
GROUP BY year
ORDER BY year;
")


# ---------------------------------------------------------------------
# 11. Optional disconnect
# ---------------------------------------------------------------------

DBI::dbDisconnect(con)