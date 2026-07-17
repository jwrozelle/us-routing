library(terra)
library(fs)

scratch_dir <- Sys.getenv("SCRATCH_DIR")
enviroatlas_dir <- file.path(scratch_dir, "Data", "Geo", "USA", "enviroatlas")

dasy_dir <- file.path(
  enviroatlas_dir,
  "2020_Dasymetric_Population_CONUS_V1_1"
)

raster_file <- file.path(
  dasy_dir,
  "2020_Dasymetric_Population_CONUS_V1_1.tif"
)

file_exists(raster_file)



pop <- rast(raster_file)

pop
crs(pop)
res(pop)
ext(pop)


library(tigris)
library(sf)

options(tigris_use_cache = TRUE)

tracts_ca <- tracts(state = "CA", year = 2020, cb = TRUE)
tracts_ca <- st_transform(tracts_ca, crs(pop))

pop_ca <- crop(pop, vect(tracts_ca), mask = TRUE)

writeRaster(
  pop_ca,
  filename = file.path(enviroatlas_dir, "dasy2020_ca.tif"),
  overwrite = TRUE,
  wopt = list(gdal = c("COMPRESS=LZW"))
)

library(tmap)
sf::st_read(file.path(scratch_dir))


tmap_mode("view")

stateFIPS <- c(
  "01",
  "02",
  "04",
  "05",
  "06",
  "08",
  "09",
  "10",
  "11",
  "12",
  "13",
  "15",
  "16",
  "17",
  "18",
  "19",
  "20",
  "21",
  "22",
  "23",
  "24",
  "25",
  "26",
  "27",
  "28",
  "29",
  "30",
  "31",
  "32",
  "33",
  "34",
  "35",
  "36",
  "37",
  "38",
  "39",
  "40",
  "41",
  "42",
  "44",
  "45",
  "46",
  "47",
  "48",
  "49",
  "50",
  "51",
  "53",
  "54",
  "55",
  "56"
)

ca_tracts_2020.sf <- st_read(file.path(scratch_dir, "Data", "Geo", "USA", "tracts", "tract_2020", "tl_2020_06_tract", "tl_2020_06_tract.shp"))
ca_tracts_2020.sf <- sf::st_transform(ca_tracts_2020.sf, crs(pop_ca))

ca_pop_tracts.tm <- tm_shape(pop_ca) + 
  tm_raster(
    col.scale = tm_scale_intervals(
      n = 7,
      style = "fisher"
    )
  ) + 
  tm_shape(ca_tracts_2020.sf) +
  tm_polygons(
    fill_alpha = 0,
    col = "black"
  )

ca_pop_tracts.tm


tmap_mode("view")

ca_pop_tracts.tm <- tm_shape(pop_ca) + 
  tm_raster(
    col = names(pop_ca)[1],
    col.scale = tm_scale_intervals(
      n = 7,
      style = "fisher"
    )
  ) + 
  tm_shape(ca_tracts_2020.sf) +
  tm_borders(
    col = "black",
    lwd = 0.1
  )

ca_pop_tracts.tm



library(sf)
library(terra)
library(tmap)

tmap_mode("view")

# Downsample raster for interactive viewing
pop_ca_view <- terra::aggregate(pop_ca, fact = 10, fun = "sum", na.rm = TRUE)

# Simplify tracts for interactive viewing
ca_tracts_view.sf <- ca_tracts_2020.sf |>
  st_make_valid() |>
  st_simplify(dTolerance = 100, preserveTopology = TRUE)

ca_tracts_view.sf <- ca_tracts_2020.sf |>
  st_transform(3310) |>
  st_simplify(dTolerance = 100, preserveTopology = TRUE) |>
  st_transform(4326)

tm_shape(ca_tracts_view.sf) +
  tm_borders()

tm_shape(pop_ca_view) + 
  tm_raster(
    col = names(pop_ca_view)[1],
    col.scale = tm_scale_intervals(
      n = 7,
      style = "fisher"
    )
  ) + 
  tm_shape(ca_tracts_view.sf) +
  tm_borders(
    col = "black",
    lwd = 1
  )


# Los Angeles test
library(sf)
library(terra)
library(tmap)
library(dplyr)

# LA county tract centroids
tract_pw_centroids.sf <- readRDS(file.path(scratch_dir, "Data", "Geo", "USA", "tract_2020_enviroatlas_centroids", "tract_2020_centroids_enviroatlas.rds"))
la_tract_centroids <- dplyr::filter(tract_pw_centroids.sf, COUNTYFP == "037")

# LA County tracts: COUNTYFP 037
la_tracts_2020.sf <- ca_tracts_2020.sf |>
  filter(COUNTYFP == "037")

# Make sure tracts match raster CRS
la_tracts_2020.sf <- st_transform(
  la_tracts_2020.sf,
  sf::st_crs(terra::crs(pop_ca))
)

# Create one LA County boundary from tract geometries
la_county_boundary.sf <- la_tracts_2020.sf |>
  st_union() |>
  st_as_sf()

# Convert to terra vector for raster operations
la_county_boundary.v <- terra::vect(la_county_boundary.sf)

# Crop raster to LA County bounding box, then mask to LA County shape
pop_la <- terra::crop(pop_ca, la_county_boundary.v)
pop_la <- terra::mask(pop_la, la_county_boundary.v)

# Check that original resolution is preserved
terra::res(pop_ca)
terra::res(pop_la)

# Make the object
library(sf)
library(terra)
library(tmap)
library(dplyr)

tmap_mode("view")

tmap_options(raster.max_cells = Inf)

m_la <- tm_shape(pop_la) + 
  tm_raster(
    col = names(pop_la)[1],
    col.scale = tm_scale_intervals(
      n = 7,
      style = "fisher"
    )
  ) + 
  tm_shape(la_tracts_2020.sf) +
  tm_borders(
    col = "black",
    lwd = 1
  ) + 
  tm_shape(la_tract_centroids) +
  tm_dots(
    fill = "red"
  )
 
  
out_file <- file.path(getwd(), "la_pop_tracts.html")

tmap_save(
  m_la,
  filename = out_file,
  selfcontained = TRUE
)

out_file