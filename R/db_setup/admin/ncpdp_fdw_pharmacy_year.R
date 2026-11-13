
# Import annual retail pharmacy records through postgres_fdw ####
#
# SOURCE
# ------
# ncpdp_dataq.exports.pharmacy_year
#
# OUTPUTS
# -------
# ncpdp_source.pharmacy_year         (foreign table)
# stage.ncpdp_retail_pharmacy_year   (local indexed table)
#
# Retail criterion:
# type_primary_retail_ihs_halfyears = TRUE
#
# The NCPDP ID remains the original observed provider ID.
# Only geocoded pharmacy-years are included in the local
# routing table. Original source records remain unchanged.

## Load Environment ####

library(DBI)
library(RPostgres)

source(file.path("R", "functions", "db_functions.R"))

tunnel_pid <- start_ssh_tunnel()
con <- set_conn("pharmacy")

## Validate existing FDW connection ####

server_exists <- DBI::dbGetQuery(
  con,
  "
  SELECT EXISTS (
    SELECT 1
    FROM pg_foreign_server
    WHERE srvname = 'ncpdp_db'
  ) AS present;
  "
)$present[[1]]

if (!server_exists) {
  stop("Run R/db_setup/admin/ncpdp_fdw_locations.R first.")
}

if (!DBI::dbExistsTable(
  con,
  DBI::Id(schema = "stage", table = "ncpdp_locations")
)) {
  stop("Missing stage.ncpdp_locations.")
}

## Register remote pharmacy-year table ####

DBI::dbExecute(
  con,
  "CREATE SCHEMA IF NOT EXISTS ncpdp_source;"
)

DBI::dbExecute(
  con,
  "
  CREATE FOREIGN TABLE IF NOT EXISTS
  ncpdp_source.pharmacy_year (

    ncpdp_provider_id TEXT,
    data_year INTEGER,
    updt_address_key TEXT,
    type_primary_retail_ihs_halfyears BOOLEAN,
    gap_fill_flag BOOLEAN

  )
  SERVER ncpdp_db
  OPTIONS (
    schema_name 'exports',
    table_name 'pharmacy_year',
    updatable 'false'
  );
  "
)

## Build local annual retail table ####

DBI::dbWithTransaction(
  con,
  {

    DBI::dbExecute(
      con,
      "CREATE SCHEMA IF NOT EXISTS stage;"
    )

    DBI::dbExecute(
      con,
      "
      DROP TABLE IF EXISTS stage.ncpdp_retail_pharmacy_year;
      "
    )

    DBI::dbExecute(
      con,
      "
      CREATE TABLE stage.ncpdp_retail_pharmacy_year AS

      SELECT
        y.data_year,
        y.ncpdp_provider_id,
        y.updt_address_key AS address_key,
        COALESCE(y.gap_fill_flag, FALSE) AS gap_fill_flag

      FROM ncpdp_source.pharmacy_year y

      INNER JOIN stage.ncpdp_locations l
        ON y.updt_address_key = l.address_key

      WHERE y.data_year BETWEEN 2010 AND 2026
        AND y.type_primary_retail_ihs_halfyears IS TRUE
        AND y.ncpdp_provider_id IS NOT NULL
        AND y.updt_address_key IS NOT NULL;
      "
    )

    DBI::dbExecute(
      con,
      "
      ALTER TABLE stage.ncpdp_retail_pharmacy_year
      ADD CONSTRAINT ncpdp_retail_pharmacy_year_pkey
      PRIMARY KEY (data_year, ncpdp_provider_id);
      "
    )

    DBI::dbExecute(
      con,
      "
      CREATE INDEX ncpdp_retail_pharmacy_year_address_idx
      ON stage.ncpdp_retail_pharmacy_year
      (address_key, data_year, ncpdp_provider_id);
      "
    )

    DBI::dbExecute(
      con,
      "
      COMMENT ON TABLE stage.ncpdp_retail_pharmacy_year IS
      'Geocoded NCPDP retail/IHS pharmacy-years for
      2010-2026, using the provider-level
      type_primary_retail_ihs_halfyears definition.
      Refreshed from ncpdp_dataq.exports.pharmacy_year.';
      "
    )
  }
)

DBI::dbExecute(
  con,
  "ANALYZE stage.ncpdp_retail_pharmacy_year;"
)

## Validate annual counts ####

print(DBI::dbGetQuery(
  con,
  "
  SELECT
    data_year,
    COUNT(*) AS geocoded_retail_provider_years,
    COUNT(DISTINCT address_key) AS unique_locations
  FROM stage.ncpdp_retail_pharmacy_year
  GROUP BY data_year
  ORDER BY data_year;
  "
))

DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)
