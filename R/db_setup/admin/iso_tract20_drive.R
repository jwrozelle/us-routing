## Libraries ####
library(DBI)
library(RPostgres)
library(sf)

con <- NULL
tunnel_pid <- NULL

tryCatch({

  ## Environment variables ####
  source("R/functions/db_functions.R")
  tunnel_pid <- start_ssh_tunnel()
  con <- set_maindb_conn()

  ## File locations ####
  scratch_dir <- Sys.getenv("SCRATCH_DIR")

  iso_dir <- file.path(
    scratch_dir,
    "Data", "Geo", "USA",
    "tract_2020_osrm_isochrones_driving_outer"
  )

  iso_minutes <- c(5, 10, 15, 20, 25, 30, 60)
  input_suffix <- "_excluding_failed"

  ## Rebuild database table ####
  DBI::dbWithTransaction(
    con,
    {

      DBI::dbExecute(
        con,
        "
        DROP TABLE IF EXISTS admin.iso_tract20_drive;
        "
      )

      DBI::dbExecute(
        con,
        "
        CREATE TABLE admin.iso_tract20_drive (
          tract_geoid20 text NOT NULL,
          minutes smallint NOT NULL,
          geom geometry(MultiPolygon, 4326) NOT NULL,

          CONSTRAINT iso_tract20_drive_pkey
            PRIMARY KEY (minutes, tract_geoid20),

          CONSTRAINT iso_tract20_drive_tract_fk
            FOREIGN KEY (tract_geoid20)
            REFERENCES ref.tract_geoid20 (tract_geoid20)
        );
        "
      )

      ## Upload isochrones ####
      for (m in iso_minutes) {

        iso.sf <- readRDS(
          file.path(
            iso_dir,
            sprintf(
              "tract_isochrones_driving_outer_%smin%s.rds",
              m,
              input_suffix
            )
          )
        )

        iso.sf <- iso.sf[, c("GEOID", "minutes", "geometry")]

        names(iso.sf) <- c(
          "tract_geoid20",
          "minutes",
          "geom"
        )

        sf::st_geometry(iso.sf) <- "geom"

        iso.sf <- sf::st_transform(iso.sf, 4326)
        iso.sf$geom <- sf::st_cast(
          iso.sf$geom,
          "MULTIPOLYGON"
        )

        sf::st_write(
          obj = iso.sf,
          dsn = con,
          layer = DBI::Id(
            schema = "admin",
            table = "iso_tract20_drive"
          ),
          append = TRUE,
          row.names = FALSE,
          quiet = TRUE
        )
      }

      ## Add spatial index ####
      DBI::dbExecute(
        con,
        "
        CREATE INDEX iso_tract20_drive_geom_gix
          ON admin.iso_tract20_drive
          USING gist (geom);
        "
      )
    }
  )

},
finally = {

  if (!is.null(con) && DBI::dbIsValid(con)) {
    DBI::dbDisconnect(con)
  }

  if (!is.null(tunnel_pid)) {
    close_ssh_tunnel(tunnel_pid)
  }
})