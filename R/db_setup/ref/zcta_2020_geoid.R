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

# Get ZCTAs represented in 2020 TIGER/Line ####
zcta_2020_tl.df <- tigris::zctas(
  year = 2020,
  cb = FALSE,
  class = "sf"
) |>
  sf::st_drop_geometry()

tiger_zctas <- as.character(zcta_2020_tl.df$GEOID20)


# Get complete 2020 Census ZCTA Gazetteer ####
gazetteer_url <- paste0(
  "https://www2.census.gov/geo/docs/maps-data/data/gazetteer/",
  "2020_Gazetteer/2020_Gaz_zcta_national.zip"
)

gazetteer_zip <- tempfile(fileext = ".zip")
gazetteer_dir <- tempfile()

dir.create(gazetteer_dir)

download.file(
  gazetteer_url,
  destfile = gazetteer_zip,
  mode = "wb"
)

unzip(
  gazetteer_zip,
  exdir = gazetteer_dir
)

gazetteer_txt <- list.files(
  gazetteer_dir,
  pattern = "\\.txt$",
  full.names = TRUE
)

zcta_gazetteer.df <- read.delim(
  gazetteer_txt[1],
  sep = "\t",
  header = TRUE,
  colClasses = "character",
  strip.white = TRUE,
  check.names = FALSE
)


# Construct ZCTA reference table ####
#
# Use the union of:
#   1. Census Gazetteer ZCTAs
#   2. TIGER/Line ZCTAs
#
# This guarantees that existing TIGER ZCTAs are never removed while
# adding any Gazetteer ZCTAs that TIGER/Line does not contain.

zcta20_geoids.df <- data.frame(
  zcta_geoid20 = union(
    zcta_gazetteer.df$GEOID,
    tiger_zctas
  )
) |>
  dplyr::mutate(
    in_tigerlines = as.integer(zcta_geoid20 %in% tiger_zctas)
  )

## Write to database ####

DBI::dbWithTransaction(
  con, {

    # Create reference table if it does not yet exist
    DBI::dbExecute(
      con,
      "
      CREATE TABLE IF NOT EXISTS ref.zcta_geoid20 (
        zcta_geoid20 text NOT NULL,
        in_tigerlines integer,
        CONSTRAINT zcta_geoid20_pkey
          PRIMARY KEY (zcta_geoid20),
        CONSTRAINT zcta_geoid20_format_chk
          CHECK (zcta_geoid20 ~ '^[0-9]{5}$')
      );
      "
    )


    # Add in_tigerlines to an existing reference table
    DBI::dbExecute(
      con,
      "
      ALTER TABLE ref.zcta_geoid20
      ADD COLUMN IF NOT EXISTS in_tigerlines integer;
      "
    )


    # Temporary import table
    DBI::dbWriteTable(
      con,
      name = "zcta_geoid20_import",
      value = zcta20_geoids.df,
      temporary = TRUE,
      overwrite = TRUE,
      row.names = FALSE
    )


    # Insert missing ZCTAs and update TIGER/Line status for existing ZCTAs
    DBI::dbExecute(
      con,
      "
      INSERT INTO ref.zcta_geoid20 (
        zcta_geoid20,
        in_tigerlines
      )
      SELECT
        zcta_geoid20::text,
        in_tigerlines::integer
      FROM pg_temp.zcta_geoid20_import

      ON CONFLICT (zcta_geoid20)
      DO UPDATE SET
        in_tigerlines = EXCLUDED.in_tigerlines;
      "
    )


    # Once every row has been populated, require the flag to be present
    DBI::dbExecute(
      con,
      "
      ALTER TABLE ref.zcta_geoid20
      ALTER COLUMN in_tigerlines SET NOT NULL;
      "
    )

  }
)

DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)


