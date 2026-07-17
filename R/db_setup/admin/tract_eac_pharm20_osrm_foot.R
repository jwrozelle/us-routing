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
con <- DBI::dbConnect(
  RPostgres::Postgres(),
  host = "localhost",
  port = 5433,
  dbname = "pharmacy",
  user = Sys.getenv("POSTGRES_USER"),
  password = keyring::key_get(
    service = "pharmacy_postgis",
    username = Sys.getenv("POSTGRES_USER")
  )
)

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
      overwrite = TRUE
    )

    # One row per tract-year-pharmacy location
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

    # # Require every tract GEOID to exist in the tract reference table
    # DBI::dbExecute(
    #   con,
    #   "
    #   ALTER TABLE admin.tract_eac_pharm20_osrm_foot
    #   ADD CONSTRAINT tract_eac_pharm20_osrm_foot_tract_fk
    #   FOREIGN KEY (tract_geoid)
    #   REFERENCES raw.tract_2020_tl (geoid)
    #   ON UPDATE CASCADE
    #   ON DELETE RESTRICT;
    #   "
    # )

  }
)


