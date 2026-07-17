library(sf)
library(dplyr)
library(data.table)
library(DBI)
library(RPostgres)

# Connect to PostgreSQL/PostGIS
con <- DBI::dbConnect(
  RPostgres::Postgres(),
  host = "localhost",
  port = 5433,
  dbname = "pharmacy",
  user = Sys.getenv("POSTGRES_USER"),
  password = Sys.getenv("POSTGRES_PW")
)

# Drop dependent view first, if it exists
DBI::dbExecute(
  con,
  "DROP VIEW IF EXISTS admin.v_pharmacy_year_tract_points;"
)

# Drop existing relationship table
DBI::dbExecute(
  con,
  "DROP TABLE IF EXISTS admin.pharmacy_tract_2020;"
)

# Recreate minimal pharmacy-to-tract relationship table
DBI::dbExecute(
  con,
  "
  CREATE TABLE admin.pharmacy_tract_2020 AS
  WITH tract_srid AS (
    SELECT ST_SRID(geometry) AS srid
    FROM raw.tract_2020_tl
    LIMIT 1
  ),
  pharmacy_points AS (
    SELECT
      loc.addresskey,
      ST_Transform(loc.geom, tract_srid.srid) AS geom_tract_crs
    FROM admin.pharmacy_locations loc
    CROSS JOIN tract_srid
  )
  SELECT
    p.addresskey,
    t.geoid AS tract_geoid
  FROM pharmacy_points p
  LEFT JOIN LATERAL (
    SELECT tr.geoid
    FROM raw.tract_2020_tl tr
    WHERE ST_Covers(tr.geometry, p.geom_tract_crs)
    ORDER BY tr.geoid
    LIMIT 1
  ) t ON TRUE;
  "
)

# Add primary key
DBI::dbExecute(
  con,
  "
  ALTER TABLE admin.pharmacy_tract_2020
  ADD CONSTRAINT pharmacy_tract_2020_pkey
  PRIMARY KEY (addresskey);
  "
)

# Add index for tract-level joins
DBI::dbExecute(
  con,
  "
  CREATE INDEX pharmacy_tract_2020_tract_geoid_idx
  ON admin.pharmacy_tract_2020 (tract_geoid);
  "
)

DBI::dbExecute(
  con,
  "ANALYZE admin.pharmacy_tract_2020;"
)

# Check match rate
DBI::dbGetQuery(
  con,
  "
  SELECT
    COUNT(*) AS n_pharmacy_locations,
    COUNT(tract_geoid) AS n_matched_to_tract,
    COUNT(*) - COUNT(tract_geoid) AS n_unmatched
  FROM admin.pharmacy_tract_2020;
  "
)

# lightweight pharmacy-level view
DBI::dbExecute(
  con,
  "
  CREATE OR REPLACE VIEW admin.v_pharmacy_year_tract_points AS
  SELECT
    py.*,
    pt.tract_geoid,
    loc.geom
  FROM raw.pharmacy_year py
  LEFT JOIN admin.pharmacy_locations loc
    ON py.addresskey = loc.addresskey
  LEFT JOIN admin.pharmacy_tract_2020 pt
    ON py.addresskey = pt.addresskey;
  "
)