# Upload OSRM driving calcs to Postgres database ####

## Load Environment ####
### Load libraries ####
library(data.table)
library(dplyr)
library(DBI)
library(RPostgres)
library(keyring)
library(janitor)

### Set environment variables ####
scratch_dir <- Sys.getenv("SCRATCH_DIR")
geo_directory <- file.path(scratch_dir, "Data", "Geo", "USA")
network_dir <- file.path(geo_directory, "network_distances")

### Set up database connection ####
source("R/functions/db_functions.R")
tunnel_pid <- start_ssh_tunnel()
con <- set_maindb_conn()

### Load Data ####
# Distance to nearest pharmacy
## Walking
nearest20_foot.df <- readRDS(file.path(network_dir, "tract_nearest20_pharmacies_foot", "tract_nearest20_pharmacies_foot.rds"))

# Clean Names
original_names.vec <- names(nearest20_foot.df)
clean_names.vec <- janitor::make_clean_names(original_names.vec)

clean_names.vec <- ifelse(clean_names.vec %in% "address_key", "addresskey", clean_names.vec)
clean_names.vec <- ifelse(clean_names.vec %in% "geoid", "tract_geoid", clean_names.vec)

data.table::setnames(nearest20_foot.df, old = original_names.vec, new = clean_names.vec)

# submit to database ####
# Ensure identifier columns are written as text
nearest20_foot.df$tract_geoid <- as.character(
  nearest20_foot.df$tract_geoid
)

nearest20_foot.df$addresskey <- as.character(
  nearest20_foot.df$addresskey
)

# Submit to database ####
DBI::dbWithTransaction(
  con, {

    DBI::dbExecute(
      con,
      "
      DROP TABLE IF EXISTS
        admin.tract_eac_pharm20_osrm_foot;
      "
    )

    DBI::dbWriteTable(
      con,
      name = DBI::Id(
        schema = "admin",
        table = "tract_eac_pharm20_osrm_foot"
      ),
      value = nearest20_foot.df,
      row.names = FALSE,
      overwrite = FALSE
    )

    # One row per tract-pharmacy location
    DBI::dbExecute(
      con,
      "
      ALTER TABLE admin.tract_eac_pharm20_osrm_foot
      ADD CONSTRAINT tract_eac_pharm20_osrm_foot_pkey
      PRIMARY KEY (
        tract_geoid,
        addresskey
      );
      "
    )

    # Require each tract GEOID to exist in the canonical 2020 tract table
    DBI::dbExecute(
      con,
      "
      ALTER TABLE admin.tract_eac_pharm20_osrm_foot
      ADD CONSTRAINT tract_eac_pharm20_osrm_foot_tract_fk
      FOREIGN KEY (tract_geoid)
      REFERENCES ref.tract_geoid20 (tract_geoid20)
      ON UPDATE RESTRICT
      ON DELETE RESTRICT;
      "
    )

    DBI::dbExecute(
      con,
      "
      ANALYZE admin.tract_eac_pharm20_osrm_foot;
      "
    )

  }
)

DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)
