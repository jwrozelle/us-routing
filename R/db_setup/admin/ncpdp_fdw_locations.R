
# Connect NCPDP locations through postgres_fdw ####
#
# SOURCE
# ------
# ncpdp_dataq.exports.locations_all
#
# OUTPUTS (pharmacy database)
# ---------------------------
# ncpdp_source.locations_all
#   Foreign table referencing the NCPDP export view.
#
# stage.ncpdp_locations
#   Locally cached and spatially indexed NCPDP locations.
#
# No pharmacy classification or year filtering is applied.


## Load Environment ####
library(DBI)
library(RPostgres)


### Connect to the database ####
source(file.path("R", "functions", "db_functions.R"))
tunnel_pid <- start_ssh_tunnel()
con <- set_conn("pharmacy")

# Prefer a dedicated read-only NCPDP role when available.
# Otherwise use the existing PostgreSQL credentials.
fdw_user <- Sys.getenv(
  "NCPDP_FDW_USER",
  unset = Sys.getenv("POSTGRES_USER")
)

fdw_password <- Sys.getenv(
  "NCPDP_FDW_PW",
  unset = Sys.getenv("POSTGRES_PW")
)

if (!nzchar(fdw_user) || !nzchar(fdw_password)) {
  stop("Missing FDW database credentials.")
}


## Configure postgres_fdw ####

### Enable extension ####

DBI::dbExecute(
  con,
  "CREATE EXTENSION IF NOT EXISTS postgres_fdw;"
)


### Register NCPDP database ####

# This connection originates on the PostgreSQL server,
# not on the local machine running R.

DBI::dbExecute(
  con,
  "
  CREATE SERVER IF NOT EXISTS ncpdp_db
  FOREIGN DATA WRAPPER postgres_fdw
  OPTIONS (
    host '127.0.0.1',
    port '5432',
    dbname 'ncpdp_dataq'
  );
  "
)


### Create user mapping ####

DBI::dbExecute(
  con,
  "
  DROP USER MAPPING IF EXISTS
  FOR CURRENT_USER SERVER ncpdp_db;
  "
)

DBI::dbExecute(
  con,
  sprintf(
    "
    CREATE USER MAPPING FOR CURRENT_USER
    SERVER ncpdp_db
    OPTIONS (
      user %s,
      password %s
    );
    ",
    as.character(DBI::dbQuoteString(con, fdw_user)),
    as.character(DBI::dbQuoteString(con, fdw_password))
  )
)


## Create foreign source schema ####

DBI::dbExecute(
  con,
  "CREATE SCHEMA IF NOT EXISTS ncpdp_source;"
)


### Register foreign locations view ####

DBI::dbExecute(
  con,
  "
  CREATE FOREIGN TABLE IF NOT EXISTS
  ncpdp_source.locations_all (
    address_key TEXT,
    latitude DOUBLE PRECISION,
    longitude DOUBLE PRECISION
  )
  SERVER ncpdp_db
  OPTIONS (
    schema_name 'exports',
    table_name 'locations_all',
    updatable 'false'
  );
  "
)


## Test foreign connection ####

source_count <- DBI::dbGetQuery(
  con,
  "
  SELECT COUNT(*) AS n
  FROM ncpdp_source.locations_all;
  "
)$n

message(
  "NCPDP foreign locations: ",
  format(source_count, big.mark = ",")
)


## Create local spatial cache ####

### Create stage schema ####

DBI::dbExecute(
  con,
  "CREATE SCHEMA IF NOT EXISTS stage;"
)


### Create materialized view ####

DBI::dbExecute(
  con,
  "
  CREATE MATERIALIZED VIEW IF NOT EXISTS
  stage.ncpdp_locations AS

  SELECT
    address_key,
    latitude,
    longitude,

    ST_SetSRID(
      ST_MakePoint(longitude, latitude),
      4326
    )::geometry(Point, 4326) AS geom_4326,

    ST_SetSRID(
      ST_MakePoint(longitude, latitude),
      4326
    )::geography(Point, 4326) AS geog_4326

  FROM ncpdp_source.locations_all

  WHERE latitude BETWEEN -90 AND 90
    AND longitude BETWEEN -180 AND 180
    AND NOT (
      latitude = 0 AND longitude = 0
    )

  WITH NO DATA;
  "
)


### Refresh local locations ####

DBI::dbExecute(
  con,
  "REFRESH MATERIALIZED VIEW stage.ncpdp_locations;"
)


### Create indexes ####

DBI::dbExecute(
  con,
  "
  CREATE UNIQUE INDEX IF NOT EXISTS
  ncpdp_locations_address_idx
  ON stage.ncpdp_locations (address_key);
  "
)

DBI::dbExecute(
  con,
  "
  CREATE INDEX IF NOT EXISTS
  ncpdp_locations_geog_gix
  ON stage.ncpdp_locations
  USING GIST (geog_4326);
  "
)


### Update query planner statistics ####

DBI::dbExecute(
  con,
  "ANALYZE stage.ncpdp_locations;"
)


## Add metadata ####

DBI::dbExecute(
  con,
  "
  COMMENT ON MATERIALIZED VIEW stage.ncpdp_locations IS
  'Local spatial cache of all geocoded NCPDP provider
  locations from ncpdp_dataq.exports.locations_all.
  Independent of year and retail classification.
  Refresh after source geocodes are updated.';
  "
)


## Validate output ####

local_count <- DBI::dbGetQuery(
  con,
  "
  SELECT COUNT(*) AS n
  FROM stage.ncpdp_locations;
  "
)$n

if (source_count != local_count) {
  stop("Foreign source and local cache row counts differ.")
}

message(
  "Created stage.ncpdp_locations with ",
  format(local_count, big.mark = ","),
  " locations."
)


## Close database connection ####
DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)
