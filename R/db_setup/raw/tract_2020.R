library(sf)
library(dplyr)
library(data.table)
library(DBI)
library(RPostgres)

scratch_dir <- Sys.getenv("SCRATCH_DIR")

tract_dir <- file.path(
  scratch_dir,
  "Data", "Geo", "USA", "tracts", "tract_2020"
)

# Find all state/DC TIGER tract shapefiles
tract_shp_paths <- list.files(
  tract_dir,
  pattern = "^tl_2020_[0-9]{2}_tract\\.shp$",
  recursive = TRUE,
  full.names = TRUE
)

length(tract_shp_paths)
tract_shp_paths

# Should be 51: 50 states + DC
stopifnot(length(tract_shp_paths) >= 51)

# Read and combine
tract_2020_tl.list <- lapply(tract_shp_paths, function(path_i) {
  message("Reading: ", path_i)

  x <- sf::st_read(path_i, quiet = TRUE)

  x$source_statefp <- sub(
    ".*tl_2020_([0-9]{2})_tract\\.shp$",
    "\\1",
    path_i
  )

  x
})

tract_2020_tl.sf <- do.call(rbind, tract_2020_tl.list)

# Keep TIGER raw-ish, but make PostgreSQL-friendly lowercase names
names(tract_2020_tl.sf) <- janitor::make_clean_names(names(tract_2020_tl.sf))

# Make sure key IDs stay character
tract_2020_tl.sf <- tract_2020_tl.sf |>
  mutate(
    statefp = as.character(statefp),
    countyfp = as.character(countyfp),
    tractce = as.character(tractce),
    geoid = as.character(geoid),
    source_statefp = as.character(source_statefp)
  )

# TIGER/Line shapefiles should be NAD83 / EPSG:4269
sf::st_crs(tract_2020_tl.sf)

# # Optional sanity checks
# nrow(tract_2020_tl.sf)
# length(unique(tract_2020_tl.sf$geoid))
# table(duplicated(tract_2020_tl.sf$geoid))

# stopifnot(nrow(tract_2020_tl.sf) == length(unique(tract_2020_tl.sf$geoid)))

# Connect to PostgreSQL/PostGIS
con <- DBI::dbConnect(
  RPostgres::Postgres(),
  host = "localhost",
  port = 5433,
  dbname = "pharmacy",
  user = Sys.getenv("POSTGRES_USER"),
  password = Sys.getenv("POSTGRES_PW")
)

# Overwrite raw.tract_2020_tl ####
## DROP existing table (if there is one) ####
if (DBI::dbExistsTable(con, DBI::Id(schema = "raw", table = "tract_2020_tl"))) {
  DBI::dbExecute(con, "DROP TABLE raw.tract_2020_tl;")
  cat("\nDropped existing table raw.tract_2020_tl\n")
}
## Do the actual writing ####
sf::st_write(
  obj = tract_2020_tl.sf,
  dsn = con,
  layer = DBI::Id(schema = "raw", table = "tract_2020_tl"),
  quiet = FALSE
)

# Add useful indexes ####
DBI::dbExecute(
  con,
  "CREATE INDEX tract_2020_tl_geoid_idx
   ON raw.tract_2020_tl (geoid);"
)

DBI::dbExecute(
  con,
  "CREATE INDEX tract_2020_tl_geom_idx
   ON raw.tract_2020_tl
   USING GIST (geometry);"
)

DBI::dbExecute(
  con,
  "ANALYZE raw.tract_2020_tl;"
)

# Confirm upload
DBI::dbGetQuery(con, "
  SELECT
    COUNT(*) AS n_rows,
    COUNT(DISTINCT geoid) AS n_geoids,
    ST_SRID(geometry) AS srid
  FROM raw.tract_2020_tl
  GROUP BY ST_SRID(geometry);
")

DBI::dbDisconnect(con)