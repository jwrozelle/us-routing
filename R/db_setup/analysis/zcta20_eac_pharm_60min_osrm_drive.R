library(data.table)
library(DBI)
library(dplyr)

source(file.path("R", "functions", "db_functions.R"))

tunnel_pid <- start_ssh_tunnel()
con <- set_maindb_conn()


csv_file <- file.path(
  Sys.getenv("SCRATCH_DIR"),
  "Data", "Geo", "USA",
  "network_distances",
  "zcta_pharmacies_within60_or_nearest20_driving",
  "zcta_pharmacies_within60_or_nearest20_driving.csv"
)

temp_file <- paste0(csv_file, ".tmp")

# Read only the four fields that should be retained.
routes <- data.table::fread(
  csv_file,
  select = c(
    "zcta_geoid20",
    "AddressKey",
    "distance_driving_meters",
    "time_driving_min"
  ),
  colClasses = list(
    character = c("zcta_geoid20", "AddressKey"),
    numeric = c(
      "distance_driving_meters",
      "time_driving_min"
    )
  )
)

# # get data for missing rows
# zcta_pharm_20_nearest.df <- DBI::dbGetQuery(
#   con,
#   "SELECT * 
#     FROM admin.zcta_eac_pharm20_osrm_drive
#   "
# )

# names(zcta_pharm_20_nearest.df)
data.table::setnames(routes, c("AddressKey"), c("addresskey"))

# drop_tract_geoid.vec <- unique(routes$tract_geoid20)

# tract_pharm_20_nearest.df <- tract_pharm_20_nearest.df[!tract_pharm_20_nearest.df$tract_geoid %in% drop_tract_geoid.vec, ]

# data.table::setnames(tract_pharm_20_nearest.df, "tract_geoid", "tract_geoid20")

# routes <- rbind(routes, tract_pharm_20_nearest.df)

# data.table::fwrite(routes, file = csv_file)


# Write this to the database (overwrite if it already exists) ####
DBI::dbWithTransaction(
  con,
  {
    DBI::dbExecute(
      con,
      "
      DROP TABLE IF EXISTS
        admin.zcta_eac_pharm_60min_osrm_drive
      CASCADE;
      "
    )

    DBI::dbWriteTable(
      con,
      name = DBI::Id(
        schema = "admin",
        table = "zcta_eac_pharm_60min_osrm_drive"
      ),
      value = routes,
      row.names = FALSE,
      overwrite = FALSE
    )

    DBI::dbExecute(
      con,
      "
      ALTER TABLE admin.zcta_eac_pharm_60min_osrm_drive
      ADD CONSTRAINT zcta_eac_pharm_60min_osrm_drive_pkey
      PRIMARY KEY (zcta_geoid20, addresskey);
      "
    )

    DBI::dbExecute(
      con,
      "
      ALTER TABLE admin.zcta_eac_pharm_60min_osrm_drive
      ADD CONSTRAINT zcta_eac_pharm_60min_osrm_drive_tract_fk
      FOREIGN KEY (zcta_geoid20)
      REFERENCES ref.zcta_geoid20 (zcta_geoid20)
      ON UPDATE CASCADE
      ON DELETE RESTRICT;
      "
    )

    DBI::dbExecute(
      con,
      "
      CREATE INDEX zcta_eac_pharm_60min_osrm_drive_addresskey_idx
      ON admin.zcta_eac_pharm_60min_osrm_drive (addresskey);
      "
    )
  }
)



close_ssh_tunnel(tunnel_pid)
DBI::dbDisconnect(con)



