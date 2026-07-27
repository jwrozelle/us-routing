# Make a central table for zcta_geoid20 ####

## Libraries ####
library(DBI)
library(RPostgres)
library(keyring)
library(tidycensus)
library(dplyr)

## Environment variables ####
source("R/functions/db_functions.R")
tunnel_pid <- start_ssh_tunnel()
con <- set_maindb_conn()

## Get zcta GEOIDs for 2020 ####
# Get ZCTA 2020 shapefile from tigris ####
zcta_2020_tl.df <- tigris::zctas(year = 2020, cb = FALSE, class = "sf") |> sf::st_drop_geometry()
zcta20_geoids.df <- zcta_2020_tl.df %>%
  dplyr::select(GEOID20)

data.table::setnames(zcta20_geoids.df, "GEOID20", "zcta_geoid20")

## Write to database ####

DBI::dbWithTransaction(
  con, {

    DBI::dbExecute(
      con,
      "
      CREATE TABLE IF NOT EXISTS ref.zcta_geoid20 (
        zcta_geoid20 text NOT NULL,
        CONSTRAINT zcta_geoid20_pkey
          PRIMARY KEY (zcta_geoid20),
        CONSTRAINT zcta_geoid20_format_chk
          CHECK (zcta_geoid20 ~ '^[0-9]{5}$')
      );
      "
    )

    DBI::dbWriteTable(
      con,
      name = "zcta_geoid20_import",
      value = zcta20_geoids.df,
      temporary = TRUE,
      overwrite = TRUE,
      row.names = FALSE
    )

    DBI::dbExecute(
      con,
      "
      INSERT INTO ref.zcta_geoid20 (
        zcta_geoid20
      )
      SELECT
        zcta_geoid20::text
      FROM pg_temp.zcta_geoid20_import
      ON CONFLICT (zcta_geoid20) DO NOTHING;
      "
    )

  }
)

DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)


