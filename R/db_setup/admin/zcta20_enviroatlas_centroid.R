# First run R/pw_centroids/pwc_tract_2020.R to generate tract_pw_centroids.sf

library(sf)
library(dplyr)
library(DBI)
library(RPostgres)
library(janitor)


scratch_dir <- Sys.getenv("SCRATCH_DIR")

# Start SSH connection to contabo
source("R/functions/db_functions.R")
tunnel_pid <- start_ssh_tunnel()

# Get data
zcta_centroids_upload.sf <- readRDS(file.path(scratch_dir, "Data", "Geo", "USA", "zcta_2020_enviroatlas_centroids", "zcta_2020_centroids_enviroatlas.rds"))

# -------------------------------------------------------------------------
# 1. Connect to pharmacy database
# -------------------------------------------------------------------------

con <- set_maindb_conn()

# -------------------------------------------------------------------------
# 2. Prepare lean upload table
# -------------------------------------------------------------------------
# Important:
# Extract lon/lat from the final geometry, not from pw_lon / pw_lat.
# The fallback zctas have valid point geometries but may have NA pw_lon/pw_lat.

xy <- sf::st_coordinates(zcta_centroids_upload.sf)

zcta_centroids_upload.sf <- zcta_centroids_upload.sf |>
  mutate(
    centroid_lon = as.numeric(xy[, "X"]),
    centroid_lat = as.numeric(xy[, "Y"])
  ) |>
  select(
    zcta_geoid20,
    centroid_lon,
    centroid_lat,
    geometry
  )

# Rename geometry column to geom
names(zcta_centroids_upload.sf)[
  names(zcta_centroids_upload.sf) == attr(zcta_centroids_upload.sf, "sf_column")
] <- "geom"

sf::st_geometry(zcta_centroids_upload.sf) <- "geom"

# -------------------------------------------------------------------------
# 4. Overwrite table
# -------------------------------------------------------------------------

sf::st_write(
  obj = zcta_centroids_upload.sf,
  dsn = con,
  layer = DBI::Id(
    schema = "admin",
    table = "zcta_2020_enviroatlas_centroids"
  ),
  delete_layer = TRUE
)

# -------------------------------------------------------------------------
# 5. Add constraints and indexes
# -------------------------------------------------------------------------

DBI::dbExecute(con, "
  ALTER TABLE admin.zcta_2020_enviroatlas_centroids
  ADD CONSTRAINT zcta_2020_enviroatlas_centroids_pkey
  PRIMARY KEY (zcta_geoid20);
")

DBI::dbExecute(con, "
  ALTER TABLE admin.zcta_2020_enviroatlas_centroids
  ADD CONSTRAINT zcta_2020_enviroatlas_centroids_geoid_len_chk
  CHECK (length(geoid) = 11);
")

DBI::dbExecute(con, "
  ALTER TABLE admin.zcta_2020_enviroatlas_centroids
  ADD CONSTRAINT zcta_2020_enviroatlas_centroids_geom_point_chk
  CHECK (
    ST_SRID(geom) = 4269
    AND GeometryType(geom) = 'POINT'
  );
")

DBI::dbExecute(con, "
  CREATE INDEX zcta_2020_enviroatlas_centroids_geom_gix
  ON admin.zcta_2020_enviroatlas_centroids
  USING GIST (geom);
")



DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)


