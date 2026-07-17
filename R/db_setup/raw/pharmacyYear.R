library(dplyr)
library(data.table)
library(openxlsx)
library(RPostgres)
library(DBI)
library(janitor)

scratch_dir <- Sys.getenv("SCRATCH_DIR")
geo_dir <- file.path(scratch_dir, "Data", "Geo", "USA")

pharmacyYear.df <- openxlsx::read.xlsx(
  file.path(geo_dir, "Pharmacies", "geocoded_dedup_retail_10_24_filled_flags_ncpdp.xlsx")
)

names(pharmacyYear.df)

# Clean column names for PostgreSQL
original_names <- names(pharmacyYear.df)
clean_names <- janitor::make_clean_names(original_names)

clean_names <- ifelse(clean_names %in% "ncpdp_provider_id", "ncpdpid", clean_names)
clean_names <- ifelse(clean_names %in% "national_provider_id_npi", "npi", clean_names)
clean_names <- ifelse(clean_names %in% "updt_address_key", "addresskey", clean_names)

name_xwalk.df <- data.frame(
  original_name = original_names,
  clean_name = clean_names
)

data.table::setnames(pharmacyYear.df, original_names, clean_names)

# Make coordinates numeric before writing to PostgreSQL
pharmacyYear.df <- pharmacyYear.df %>%
  mutate(
    latitude = as.numeric(latitude),
    longitude = as.numeric(longitude)
  )

# Optional: make year numeric/integer too, if it is not already
pharmacyYear.df <- pharmacyYear.df %>%
  mutate(
    year = as.integer(year)
  )

# Export to csv backup
write.csv(
  pharmacyYear.df,
  file.path(geo_dir, "Pharmacies", "pharmacyYear_for_db.csv"),
  row.names = FALSE,
  na = ""
)

# # Save name crosswalk
# write.csv(
#   name_xwalk.df,
#   file.path(geo_dir, "Pharmacies", "pharmacyYear_name_crosswalk.csv"),
#   row.names = FALSE,
#   na = ""
# )

# Connect to PostgreSQL
con <- DBI::dbConnect(
  RPostgres::Postgres(),
  host = "localhost",
  port = 5433,
  dbname = "pharmacy",
  user = Sys.getenv("POSTGRES_USER"),
  password = Sys.getenv("POSTGRES_PW")
)

# Drop dependent objects BEFORE overwriting raw.pharmacy_year
DBI::dbExecute(con, "DROP VIEW IF EXISTS admin.v_pharmacy_year_points;")
DBI::dbExecute(con, "DROP TABLE IF EXISTS admin.pharmacy_locations;")

# Overwrite raw.pharmacy_year with R-inferred column types
DBI::dbWriteTable(
  con,
  name = DBI::Id(schema = "raw", table = "pharmacy_year"),
  value = pharmacyYear.df,
  overwrite = TRUE,
  row.names = FALSE
)

# Create one-row-per-addresskey PostGIS point table
DBI::dbExecute(
  con,
  "
  CREATE TABLE admin.pharmacy_locations AS
  SELECT DISTINCT ON (addresskey)
    addresskey,
    longitude,
    latitude,
    ST_SetSRID(
      ST_MakePoint(longitude, latitude),
      4326
    )::geometry(Point, 4326) AS geom
  FROM raw.pharmacy_year
  WHERE addresskey IS NOT NULL
    AND addresskey <> ''
    AND longitude IS NOT NULL
    AND latitude IS NOT NULL
  ORDER BY addresskey, year DESC NULLS LAST;
  "
)

# Add primary key
DBI::dbExecute(
  con,
  "
  ALTER TABLE admin.pharmacy_locations
  ADD CONSTRAINT pharmacy_locations_pkey
  PRIMARY KEY (addresskey);
  "
)

# Add spatial index
DBI::dbExecute(
  con,
  "
  CREATE INDEX pharmacy_locations_geom_idx
  ON admin.pharmacy_locations
  USING GIST (geom);
  "
)

# Add useful indexes to pharmacy-year table
DBI::dbExecute(
  con,
  "
  CREATE INDEX IF NOT EXISTS pharmacy_year_addresskey_idx
  ON raw.pharmacy_year (addresskey);
  "
)

DBI::dbExecute(
  con,
  "
  CREATE INDEX IF NOT EXISTS pharmacy_year_year_idx
  ON raw.pharmacy_year (year);
  "
)

DBI::dbExecute(
  con,
  "
  CREATE INDEX IF NOT EXISTS pharmacy_year_ncpdpid_idx
  ON raw.pharmacy_year (ncpdpid);
  "
)

# Create a spatial pharmacy-year view for QGIS/app use
DBI::dbExecute(
  con,
  "
  CREATE OR REPLACE VIEW admin.v_pharmacy_year_points AS
  SELECT
    py.*,
    loc.geom
  FROM raw.pharmacy_year py
  LEFT JOIN admin.pharmacy_locations loc
    ON py.addresskey = loc.addresskey;
  "
)

# # Row-count checks
# DBI::dbGetQuery(
#   con,
#   "
#   SELECT COUNT(*) AS n_pharmacy_year_rows
#   FROM raw.pharmacy_year;
#   "
# )

# DBI::dbGetQuery(
#   con,
#   "
#   SELECT COUNT(*) AS n_pharmacy_locations
#   FROM admin.pharmacy_locations;
#   "
# )

# DBI::dbGetQuery(
#   con,
#   "
#   SELECT COUNT(DISTINCT addresskey) AS n_unique_addresskeys
#   FROM raw.pharmacy_year
#   WHERE addresskey IS NOT NULL
#     AND addresskey <> '';
#   "
# )

# # Inspect PostgreSQL column types
# DBI::dbGetQuery(
#   con,
#   "
#   SELECT
#     column_name,
#     data_type
#   FROM information_schema.columns
#   WHERE table_schema = 'raw'
#     AND table_name = 'pharmacy_year'
#   ORDER BY ordinal_position;
#   "
# )

DBI::dbDisconnect(con)