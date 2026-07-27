# Make a central table for tract_geoid20 ####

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

## Get tract GEOIDs for 2020 ####
tract20_geoids.df <- tidycensus::get_decennial(
  geography = "tract",
  variables = "P1_001N",
  year = 2020,
  sumfile = "pl",
  state = c(state.abb, "DC", "PR"),
  geometry = FALSE,
  output = "wide"
) %>%
  transmute(
    tract_geoid20 = GEOID
  ) %>%
  distinct() %>%
  arrange(tract_geoid20)

# data.table::setnames(tract20_geoids.df, "tract_geoid", "tract_geoid20")

## Write to database ####

DBI::dbWithTransaction(
  con, {

    DBI::dbExecute(
      con,
      "
      CREATE TABLE IF NOT EXISTS ref.tract_geoid20 (
        tract_geoid20 text NOT NULL,
        CONSTRAINT tract_geoid20_pkey
          PRIMARY KEY (tract_geoid20),
        CONSTRAINT tract_geoid20_format_chk
          CHECK (tract_geoid20 ~ '^[0-9]{11}$')
      );
      "
    )

    DBI::dbWriteTable(
      con,
      name = "tract_geoid20_import",
      value = tract20_geoids.df,
      temporary = TRUE,
      overwrite = TRUE,
      row.names = FALSE
    )

    DBI::dbExecute(
      con,
      "
      INSERT INTO ref.tract_geoid20 (
        tract_geoid20
      )
      SELECT
        tract_geoid20::text
      FROM pg_temp.tract_geoid20_import
      ON CONFLICT (tract_geoid20) DO NOTHING;
      "
    )

  }
)

DBI::dbDisconnect(con)
close_ssh_tunnel()


