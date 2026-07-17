# First run R/pw_centroids/pwc_tract_2020.R to generate tract_pw_centroids.sf

library(sf)
library(dplyr)
library(DBI)
library(RPostgres)


scratch_dir <- Sys.getenv("SCRATCH_DIR")

# Get data
tract_pw_centroids.sf <- readRDS(file.path(scratch_dir, "Data", "Geo", "USA", "tract_2020_enviroatlas_centroids", "tract_2020_centroids_enviroatlas.rds"))

# -------------------------------------------------------------------------
# 1. Connect to pharmacy database
# -------------------------------------------------------------------------

con <- DBI::dbConnect(
  RPostgres::Postgres(),
  host = Sys.getenv("PGHOST"),
  port = as.integer(Sys.getenv("PGPORT", unset = "5432")),
  dbname = "pharmacy",
  user = Sys.getenv("PGUSER"),
  password = Sys.getenv("PGPASSWORD")
)

# -------------------------------------------------------------------------
# 2. Prepare lean upload table
# -------------------------------------------------------------------------
# Important:
# Extract lon/lat from the final geometry, not from pw_lon / pw_lat.
# The fallback tracts have valid point geometries but may have NA pw_lon/pw_lat.

tract_centroids_upload.sf <- tract_pw_centroids.sf |>
  sf::st_transform(4269)

xy <- sf::st_coordinates(tract_centroids_upload.sf)

tract_centroids_upload.sf <- tract_centroids_upload.sf |>
  mutate(
    geoid = as.character(GEOID),
    centroid_lon = as.numeric(xy[, "X"]),
    centroid_lat = as.numeric(xy[, "Y"])
  ) |>
  select(
    geoid,
    centroid_lon,
    centroid_lat,
    geometry
  )

# Rename geometry column to geom
names(tract_centroids_upload.sf)[
  names(tract_centroids_upload.sf) == attr(tract_centroids_upload.sf, "sf_column")
] <- "geom"

sf::st_geometry(tract_centroids_upload.sf) <- "geom"

# Sanity checks
stopifnot(!anyDuplicated(tract_centroids_upload.sf$geoid))
stopifnot(all(nchar(tract_centroids_upload.sf$geoid) == 11))
stopifnot(sf::st_crs(tract_centroids_upload.sf)$epsg == 4269)
stopifnot(sf::st_geometry_type(tract_centroids_upload.sf, by_geometry = FALSE) == "POINT")

# -------------------------------------------------------------------------
# 4. Overwrite table
# -------------------------------------------------------------------------

sf::st_write(
  obj = tract_centroids_upload.sf,
  dsn = con,
  layer = DBI::Id(
    schema = "admin",
    table = "tract_2020_enviroatlas_centroids"
  ),
  delete_layer = TRUE
)

# -------------------------------------------------------------------------
# 5. Add constraints and indexes
# -------------------------------------------------------------------------

DBI::dbExecute(con, "
  ALTER TABLE admin.tract_2020_enviroatlas_centroids
  ADD CONSTRAINT tract_2020_enviroatlas_centroids_pkey
  PRIMARY KEY (geoid);
")

DBI::dbExecute(con, "
  ALTER TABLE admin.tract_2020_enviroatlas_centroids
  ADD CONSTRAINT tract_2020_enviroatlas_centroids_geoid_len_chk
  CHECK (length(geoid) = 11);
")

DBI::dbExecute(con, "
  ALTER TABLE admin.tract_2020_enviroatlas_centroids
  ADD CONSTRAINT tract_2020_enviroatlas_centroids_geom_point_chk
  CHECK (
    ST_SRID(geom) = 4269
    AND GeometryType(geom) = 'POINT'
  );
")

DBI::dbExecute(con, "
  CREATE INDEX tract_2020_enviroatlas_centroids_geom_gix
  ON admin.tract_2020_enviroatlas_centroids
  USING GIST (geom);
")

# -------------------------------------------------------------------------
# 6. Optional view with derived state/county FIPS
# -------------------------------------------------------------------------


DBI::dbExecute(con, "
  CREATE OR REPLACE VIEW admin.v_tract_2020_enviroatlas_centroids AS
  SELECT
    geoid,
    substring(geoid from 1 for 2) AS statefp,
    substring(geoid from 3 for 3) AS countyfp,
    substring(geoid from 6 for 6) AS tractce,
    centroid_lon,
    centroid_lat,
    geom
  FROM admin.tract_2020_enviroatlas_centroids;
")


DBI::dbDisconnect(con)