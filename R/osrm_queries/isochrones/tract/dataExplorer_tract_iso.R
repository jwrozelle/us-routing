library(sf)
library(tmap)
library(osrm)

scratch_dir <- Sys.getenv("SCRATCH_DIR")

tract_iso_5.sf <- readRDS(file.path(scratch_dir, "Data", "Geo", "USA", "tract_2020_osrm_isochrones_driving_outer", "tract_isochrones_driving_outer_5min.rds"))
tract_iso_60.sf <- readRDS(file.path(scratch_dir, "Data", "Geo", "USA", "tract_2020_osrm_isochrones_driving_outer", "tract_isochrones_driving_outer_60min.rds"))

options(
  osrm.server = "http://127.0.0.1:5000/",
  osrm.profile = "driving"
)


# missing test
centroid_file <- file.path(
  scratch_dir,
  "Data", "Geo", "USA",
  "tract_2020_enviroatlas_centroids",
  "tract_2020_centroids_enviroatlas.rds"
)
tract_centroids.sf <- readRDS(centroid_file)

missing_centroids.sf <- dplyr::filter(tract_centroids.sf, !GEOID %in% tract_iso_5.sf$GEOID)


nrow(missing_centroids.sf)

one_centroid.sf <- missing_centroids.sf[1, ]

one_iso.sf <- osrm::osrmIsochrone(
  loc = one_centroid.sf,
  breaks = c(0, 5, 10, 15, 20, 25, 30, 60),
  n = 500,
  smooth = FALSE
)

tmap::tmap_mode("view")
tm_shape(one_iso.sf) +
  tm_polygons()


