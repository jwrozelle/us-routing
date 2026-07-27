library(tigris)
library(sf)
library(janitor)

# Configure environment ####
# Connect to PostgreSQL/PostGIS
source("R/functions/db_functions.R")
tunnel_pid <- start_ssh_tunnel()
con <- set_maindb_conn()

# scratch directory
scratch_dir <- Sys.getenv("SCRATCH_DIR")


# Get ZCTA 2020 shapefile from tigris ####
zcta_2020_tl.sf <- tigris::zctas(year = 2020, cb = FALSE, class = "sf")

original_names <- names(zcta_2020_tl.sf)
cleaned_names <- janitor::make_clean_names(original_names)
cleaned_names <- ifelse(cleaned_names %in% c("geoid20"), "zcta_geoid20", cleaned_names)

data.table::setnames(zcta_2020_tl.sf, old = original_names, new = cleaned_names)

# Overwrite raw.zcta_2020_tl ####
## DROP existing table (if there is one) ####
if (DBI::dbExistsTable(con, DBI::Id(schema = "raw", table = "zcta_2020_tl"))) {
  DBI::dbExecute(con, "DROP TABLE raw.zcta_2020_tl;")
  cat("\nDropped existing table raw.zcta_2020_tl\n")
}
## Do the actual writing ####
sf::st_write(
  obj = zcta_2020_tl.sf,
  dsn = con,
  layer = DBI::Id(schema = "raw", table = "zcta_2020_tl"),
  quiet = FALSE
)

# Add useful indexes ####
DBI::dbExecute(
  con,
  "CREATE INDEX zcta_2020_tl_geoid_idx
   ON raw.zcta_2020_tl (zcta_geoid20);"
)

DBI::dbExecute(
  con,
  "CREATE INDEX zcta_2020_tl_geom_idx
   ON raw.zcta_2020_tl
   USING GIST (geometry);"
)

DBI::dbExecute(
  con,
  "ANALYZE raw.zcta_2020_tl;"
)

DBI::dbExecute(
  con,
  "
  ALTER TABLE raw.zcta_2020_tl
    ADD CONSTRAINT zcta_2020_tl_pkey
      PRIMARY KEY (zcta_geoid20),
    ADD CONSTRAINT zcta_2020_tl_zcta_fk
      FOREIGN KEY (zcta_geoid20)
      REFERENCES ref.zcta_geoid20 (zcta_geoid20);
  "
)

# # Confirm upload
# DBI::dbGetQuery(con, "
#   SELECT
#     COUNT(*) AS n_rows,
#     COUNT(DISTINCT geoid) AS n_geoids,
#     ST_SRID(geometry) AS srid
#   FROM raw.zcta_2020_tl
#   GROUP BY ST_SRID(geometry);
# ")

DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)

