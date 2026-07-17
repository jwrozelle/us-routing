library(terra)
library(sf)
library(dplyr)
library(iotools)

scratch_dir <- Sys.getenv("SCRATCH_DIR")
enviroatlas_dir <- file.path(scratch_dir, "Data", "Geo", "USA", "enviroatlas")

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

tract_dir <- file.path(
  scratch_dir, "Data", "Geo", "USA", "tracts", "tract_2020"
)

tract_shps <- file.path(
  tract_dir,
  paste0("tl_2020_", stateFIPS, "_tract"),
  paste0("tl_2020_", stateFIPS, "_tract.shp")
)

read_one <- function(shp) {
  sf::st_read(
    shp,
    quiet = TRUE,
    stringsAsFactors = FALSE,
    promote_to_multi = TRUE
  )
}

# Serial:
# tract_2020.list <- lapply(tract_shps, read_one)

# Parallel; tune workers downward if reading from a network drive or slow disk
future::plan(future::multisession, workers = min(4L, length(tract_shps)))
tract_2020.list <- future.apply::future_lapply(tract_shps, read_one)
future::plan(future::sequential)

# Check CRS consistency
crs0 <- sf::st_crs(tract_2020.list[[1]])

same_crs <- vapply(
  tract_2020.list,
  function(x) identical(sf::st_crs(x), crs0),
  logical(1)
)

if (!all(same_crs)) {
  stop("Not all tract shapefiles have the same CRS.")
}

# Bind attributes fast, without geometry
tract_attrs <- data.table::rbindlist(
  lapply(tract_2020.list, function(x) {
    data.table::as.data.table(sf::st_drop_geometry(x))
  }),
  use.names = TRUE,
  fill = TRUE
)

# Convert data.table back to plain data.frame by reference
data.table::setDF(tract_attrs)

# Bind geometries as an sfc column
tract_geom <- do.call(c, lapply(tract_2020.list, sf::st_geometry))

# Rebuild sf object
tract_2020.sf <- sf::st_sf(
  tract_attrs,
  geometry = tract_geom,
  crs = crs0
)

# Sensible default for TIGER/Line national storage/joining:
# Census TIGER/Line shapefiles are GCS NAD83.
tract_2020.sf <- sf::st_transform(tract_2020.sf, 4269L)


enviroatlas_pop_conus.sf <- rast(file.path(enviroatlas_dir, "2020_Dasymetric_Population_CONUS_V1_1", "2020_Dasymetric_Population_CONUS_V1_1.tif"))
enviroatlas_pop_ak.sf <- rast(file.path(enviroatlas_dir, "Dasymetric_Population_AK_2020_V1.tif"))
enviroatlas_pop_hi.sf <- rast(file.path(enviroatlas_dir, "Dasymetric_Population_HI_2020_V1.tif"))




# Population weighted centroids
library(terra)
library(sf)
library(data.table)

# Use GEOID as the final tract identifier, but use an integer ID internally.
# This avoids trying to store 11-character GEOIDs directly in a raster.
tract_2020.sf$zone_id <- seq_len(nrow(tract_2020.sf))

tract_key <- data.table(
  zone_id = tract_2020.sf$zone_id,
  GEOID = tract_2020.sf$GEOID
)

process_one_state_zonal <- function(statefp) {

  message("Processing state FIPS ", statefp)

  # -------------------------------------------------------------------------
  # 1. Subset tracts for this state
  # -------------------------------------------------------------------------
  # Keep only the fields needed for rasterization and joining.
  tr <- tract_2020.sf[
    tract_2020.sf$STATEFP == statefp,
    c("zone_id", "GEOID")
  ]

  if (nrow(tr) == 0) {
    return(data.table())
  }

  # -------------------------------------------------------------------------
  # 2. Select the correct population raster
  # -------------------------------------------------------------------------
  # get_pop_raster() should return the CONUS, AK, or HI raster depending on FIPS.
  pop <- get_pop_raster(statefp)[[1]]
  names(pop) <- "pop"

  # -------------------------------------------------------------------------
  # 3. Transform tract polygons to the raster CRS
  # -------------------------------------------------------------------------
  # Weighted centroid coordinates are calculated in the raster CRS first.
  tr_r <- sf::st_transform(tr, terra::crs(pop))
  v <- terra::vect(tr_r)

  # -------------------------------------------------------------------------
  # 4. Crop population raster to the state extent
  # -------------------------------------------------------------------------
  # This prevents processing the full national raster for every state.
  pop_crop <- terra::crop(
    pop,
    terra::ext(v),
    snap = "out"
  )

  # -------------------------------------------------------------------------
  # 5. Rasterize tract IDs onto the population raster grid
  # -------------------------------------------------------------------------
  # Each cell in zone gets the integer zone_id of the tract containing
  # that cell center.
  zone_file <- file.path(
    terra::terraOptions()$tempdir,
    paste0("tract_zone_", statefp, "_", Sys.getpid(), ".tif")
  )

  zone <- terra::rasterize(
    x = v,
    y = pop_crop,
    field = "zone_id",
    touches = FALSE,
    filename = zone_file,
    overwrite = TRUE,
    wopt = list(datatype = "INT4S")
  )

  # -------------------------------------------------------------------------
  # 6. Keep only positive-population cells
  # -------------------------------------------------------------------------
  # Zero-population cells do not affect a weighted centroid, so set them to NA.
  # This also makes the cell count reflect cells actually used.
  pop_pos <- terra::ifel(pop_crop > 0, pop_crop, NA)

  # -------------------------------------------------------------------------
  # 7. Create x and y coordinate rasters
  # -------------------------------------------------------------------------
  # x_coord gives the center x-coordinate of each raster cell.
  # y_coord gives the center y-coordinate of each raster cell.
  x_coord <- terra::init(pop_crop, "x")
  y_coord <- terra::init(pop_crop, "y")

  # -------------------------------------------------------------------------
  # 8. Create rasters needed for weighted centroid components
  # -------------------------------------------------------------------------
  # For each tract, we need:
  #   sum(pop)
  #   sum(pop * x)
  #   sum(pop * y)
  #   count of positive-pop cells
  pop_x <- pop_pos * x_coord
  pop_y <- pop_pos * y_coord
  cell_count <- terra::ifel(pop_crop > 0, 1, NA)

  vals <- c(pop_pos, pop_x, pop_y, cell_count)

  names(vals) <- c(
    "pw_pop_sum",
    "pw_x_sum",
    "pw_y_sum",
    "pw_n_cells"
  )

  # -------------------------------------------------------------------------
  # 9. Zonal sums by tract zone_id
  # -------------------------------------------------------------------------
  # terra::zonal() summarizes raster values by a zone raster.
  #
  # This is the main simplification relative to the manual chunking function.
  # It lets terra handle the raster-side block processing.
  zsum <- terra::zonal(
    x = vals,
    z = zone,
    fun = "sum",
    na.rm = TRUE
  )

  zsum <- as.data.table(zsum)

  # terra usually names the first column after the zone raster, but make the
  # code robust by renaming columns positionally.
  setnames(
    zsum,
    old = names(zsum),
    new = c(
      "zone_id",
      "pw_pop_sum",
      "pw_x_sum",
      "pw_y_sum",
      "pw_n_cells"
    )
  )

  # Drop zones with no positive population.
  zsum <- zsum[!is.na(pw_pop_sum) & pw_pop_sum > 0]

  if (nrow(zsum) == 0) {
    return(data.table())
  }

  # -------------------------------------------------------------------------
  # 10. Compute weighted x/y coordinates in the raster CRS
  # -------------------------------------------------------------------------
  zsum[
    ,
    `:=`(
      pw_x = pw_x_sum / pw_pop_sum,
      pw_y = pw_y_sum / pw_pop_sum
    )
  ]

  # -------------------------------------------------------------------------
  # 11. Convert weighted coordinates to lon/lat
  # -------------------------------------------------------------------------
  pts_r <- sf::st_as_sf(
    as.data.frame(zsum),
    coords = c("pw_x", "pw_y"),
    crs = sf::st_crs(terra::crs(pop))
  )

  pts_ll <- sf::st_transform(pts_r, 4269)

  xy <- sf::st_coordinates(pts_ll)

  zsum[
    ,
    `:=`(
      pw_lon = xy[, 1],
      pw_lat = xy[, 2]
    )
  ]

  # -------------------------------------------------------------------------
  # 12. Attach GEOID and drop intermediate fields
  # -------------------------------------------------------------------------
  zsum <- merge(
    zsum,
    tract_key,
    by = "zone_id",
    all.x = TRUE
  )

  zsum[
    ,
    c("pw_x_sum", "pw_y_sum", "pw_x", "pw_y") := NULL
  ]

  zsum[]
}

pw_dt <- rbindlist(
  lapply(stateFIPS, process_one_state_zonal),
  use.names = TRUE,
  fill = TRUE
)

tract_attrs <- as.data.table(sf::st_drop_geometry(tract_2020.sf))

tract_attrs <- merge(
  tract_attrs,
  pw_dt[, .(GEOID, pw_pop_sum, pw_n_cells, pw_lon, pw_lat)],
  by = "GEOID",
  all.x = TRUE,
  sort = FALSE
)

tract_attrs <- tract_attrs[
  match(tract_2020.sf$GEOID, tract_attrs$GEOID)
]

has_pw <- !is.na(tract_attrs$pw_lon) &
  !is.na(tract_attrs$pw_lat) &
  !is.na(tract_attrs$pw_pop_sum) &
  tract_attrs$pw_pop_sum > 0

# Fallback for tracts with no positive EnviroAtlas population cells.
old_s2 <- sf::sf_use_s2()
sf::sf_use_s2(FALSE)
fallback_pts <- sf::st_point_on_surface(tract_2020.sf)
sf::sf_use_s2(old_s2)

geom <- sf::st_geometry(fallback_pts)

pw_geom <- sf::st_sfc(
  lapply(
    which(has_pw),
    function(i) {
      sf::st_point(c(
        tract_attrs$pw_lon[i],
        tract_attrs$pw_lat[i]
      ))
    }
  ),
  crs = 4269
)

geom[has_pw] <- pw_geom

tract_pw_centroids.sf <- sf::st_sf(
  tract_attrs,
  geometry = geom,
  crs = 4269
)

tract_pw_centroids.sf$pw_used_fallback <- !has_pw


saveRDS(tract_pw_centroids.sf, file.path(scratch_dir, "Data", "Geo", "USA", "tract_2020_enviroatlas_centroids", "tract_2020_centroids_enviroatlas.rds"))

