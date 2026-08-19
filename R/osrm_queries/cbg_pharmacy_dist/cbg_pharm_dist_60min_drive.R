# =============================================================================
# This gets distance from a census block group PW centroid to all pharmacies in
# 60 minutes from the centroid of its containing tract
#
# =============================================================================


# Set environment ####

library(data.table)
library(openxlsx)
library(sf)
library(osrm)
library(future)
library(future.apply)


sf::sf_use_s2(TRUE)

## Get environment variables
scratch_dir <- Sys.getenv("SCRATCH_DIR")
repoDir <- Sys.getenv("REPO_DIR")

## Get external functions
source(file.path(repoDir, "R", "functions", "db_functions.R"))

## Set up connections ####
### File paths ####
geo_dir <- file.path(scratch_dir, "Data", "Geo", "USA")

# output directory
out_dir <- file.path(
  geo_dir,
  "network_distances",
  "cbg_pharmacies_within60_or_nearest20_driving"
)

if(!dir.exists(out_dir)) {
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
}

### OSRM server ####
options(
  osrm.server = "http://127.0.0.1:5000/",
  osrm.profile = "driving"
)

### Geo database ####
tunnel_pid <- start_ssh_tunnel()
con <- set_maindb_conn()


## Load in Data ####
### tract-pharmacy data
tractPharm_in60mins.dt <- data.table::fread(
  file.path(geo_dir, "network_distances", "tract_pharmacies_within60_or_nearest20_driving", "tract_pharmacies_within60_or_nearest20_driving.csv"),
  colClasses = list(
    character = c("tract_geoid20", "addresskey")
  )
)

### CBG population centroid data ####
cbg_2020_popCentroid.sf <- readRDS(file = file.path(scratch_dir, "Data", "repoData", "medicareDStructuralRacism", "cbg", "cbg_2020_popCentroid_sf_final.rds"))

### Pharmacy Locations ####
pharmacy_locations.sf <- sf::st_read(
  con,
  query = "
    SELECT *
    FROM admin.pharmacy_locations
  ",
  quiet = TRUE
)

### Close db connection ####
close_ssh_tunnel(tunnel_pid)
DBI::dbDisconnect(con)


# # Filter to Cook County, IL (GEOID 17031) ####
# ## Tracts data ####
# tractPharm_in60mins.dt <- dplyr::filter(tractPharm_in60mins.dt, substr(tract_geoid20, 1, 5) %in% "17031")
# ## Relevant Pharmacies ####
# pharmacy_locations.sf <- dplyr::filter(pharmacy_locations.sf, addresskey %in% unique(tractPharm_in60mins.dt$addresskey))
# ## CBG centroids ####
# cbg_2020_popCentroid.sf <- dplyr::filter(cbg_2020_popCentroid.sf, substr(cbg_GEOID,1,5) %in% "17031")

# Filter to IL (GEOID 17) ####
## Tracts data ####
tractPharm_in60mins.dt <- dplyr::filter(tractPharm_in60mins.dt, substr(tract_geoid20, 1, 2) %in% "17")
## Relevant Pharmacies ####
pharmacy_locations.sf <- dplyr::filter(pharmacy_locations.sf, addresskey %in% unique(tractPharm_in60mins.dt$addresskey))
## CBG centroids ####
cbg_2020_popCentroid.sf <- dplyr::filter(cbg_2020_popCentroid.sf, substr(cbg_GEOID,1,2) %in% "17")


# =============================================================================
# Route Cook County CBGs to candidate pharmacies
#
# Each CBG inherits all candidate pharmacies from its parent census tract.
# OSRM then calculates driving distance and time from the CBG centroid to each
# candidate pharmacy.
# =============================================================================


# Prepare routing data ####

## CBG centroids ####

cbg_2020_popCentroid.sf <- sf::st_transform(
  cbg_2020_popCentroid.sf,
  4326
)

cbg_xy <- sf::st_coordinates(cbg_2020_popCentroid.sf)

cbg_route.dt <- data.table::data.table(
  cbg_geoid = cbg_2020_popCentroid.sf$cbg_GEOID,
  tract_geoid20 = substr(cbg_2020_popCentroid.sf$cbg_GEOID, 1, 11),
  lon = cbg_xy[, 1],
  lat = cbg_xy[, 2]
)


## Pharmacy locations ####

pharmacy_locations.sf <- sf::st_transform(
  pharmacy_locations.sf,
  4326
)

pharm_xy <- sf::st_coordinates(pharmacy_locations.sf)

pharmacy_route.dt <- data.table::data.table(
  addresskey = pharmacy_locations.sf$addresskey,
  lon = pharm_xy[, 1],
  lat = pharm_xy[, 2]
)

# One coordinate per pharmacy location
pharmacy_route.dt <- unique(
  pharmacy_route.dt,
  by = "addresskey"
)


# Parallel processing ####

future::plan(
  future::multisession,
  workers = 12
)

# Matches --max-table-size on the local OSRM server
max_table_locations <- 10000L


# Function to route one tract ####

route_tract <- function(tract_id) {

  ## CBGs in this tract ####

  cbg_i <- cbg_route.dt[
    tract_geoid20 == tract_id
  ]


  ## Candidate pharmacies for this tract ####

  pharm_ids <- tractPharm_in60mins.dt[
    tract_geoid20 == tract_id,
    unique(addresskey)
  ]

  pharm_i <- pharmacy_route.dt[
    addresskey %in% pharm_ids
  ]


  ## Skip if nothing to route ####

  if (nrow(cbg_i) == 0 || nrow(pharm_i) == 0) {
    return(NULL)
  }

  message(
    tract_id,
    ": ",
    nrow(cbg_i),
    " CBGs × ",
    nrow(pharm_i),
    " pharmacies"
  )


  ## Create OSRM inputs ####

  cbg.df <- data.frame(
    lon = cbg_i$lon,
    lat = cbg_i$lat,
    row.names = cbg_i$cbg_geoid
  )

  pharm.df <- data.frame(
    lon = pharm_i$lon,
    lat = pharm_i$lat,
    row.names = pharm_i$addresskey
  )


  ## Split large requests if necessary ####

  batch_size <- max_table_locations - nrow(cbg.df)

  batches <- split(
    seq_len(nrow(pharm.df)),
    ceiling(seq_len(nrow(pharm.df)) / batch_size)
  )


  ## Route pharmacy batches ####

  result.list <- lapply(
    batches,
    function(ii) {

      pharm_batch.df <- pharm.df[ii, , drop = FALSE]

      x <- osrm::osrmTable(
        src = cbg.df,
        dst = pharm_batch.df,
        measure = c("duration", "distance"),
        osrm.server = "http://127.0.0.1:5000/",
        osrm.profile = "driving"
      )


      ## Convert matrices to CBG-pharmacy rows ####

      idx <- data.table::CJ(
        i = seq_len(nrow(cbg.df)),
        j = seq_len(nrow(pharm_batch.df))
      )

      idx[
        ,
        `:=`(
          cbg_geoid = rownames(cbg.df)[i],
          addresskey = rownames(pharm_batch.df)[j],
          distance_driving_meters = x$distances[cbind(i, j)],
          time_driving_min = x$durations[cbind(i, j)]
        )
      ]

      idx[
        ,
        .(
          cbg_geoid,
          tract_geoid20 = tract_id,
          addresskey,
          distance_driving_meters,
          time_driving_min
        )
      ]
    }
  )

  data.table::rbindlist(result.list)
}


# Route all Cook County tracts ####

tracts <- intersect(
  unique(cbg_route.dt$tract_geoid20),
  unique(tractPharm_in60mins.dt$tract_geoid20)
)

message("Tracts to route: ", length(tracts))

cbgPharm.list <- future.apply::future_lapply(
  tracts,
  route_tract
)


# Combine results ####

cbgPharm_driving.dt <- data.table::rbindlist(
  cbgPharm.list,
  use.names = TRUE
)

message(
  "Finished: ",
  format(nrow(cbgPharm_driving.dt), big.mark = ","),
  " CBG-pharmacy pairs"
)


# Return to sequential processing ####

future::plan(future::sequential)

saveRDS(cbgPharm_driving.dt, file.path(out_dir, "cbg_pharmacies_within60_or_nearest20_driving.rds"))








