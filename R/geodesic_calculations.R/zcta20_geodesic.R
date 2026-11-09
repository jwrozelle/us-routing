# ZCTA to pharmacy geodesic distances ####

# This file gets geodesic distance for ZCTAs to pharmacies. I start with the same
# ZCTA / Pharmacy pairs as I generated using the OSRM server.

# If using the saved version of the ZCTA:Pharm pairs, need to first run 
# R/osrm_queries/distance/zcta_pharmacy_dist/zcta_pharm_dist_60min_drive.R

## Set up environment ####
### Libraries ####
t0 <- Sys.time()
library(sf)
library(geodist)
library(DBI)
library(data.table)

### Connections ####
source(file.path("R", "functions", "db_functions.R"))
tunnel_pid <- start_ssh_tunnel()
con <- set_maindb_conn()

### Environment Variables ####
scratch_dir <- Sys.getenv("SCRATCH_DIR")
geo_dir <- file.path(scratch_dir, "Data", "Geo", "USA")

## Get Data ####
### ZCTA:Pharmacy pairs ####
# #### From the database ####
# zcta_pharm_id_pairs.dt <- DBI::dbGetQuery(
#   con,
#   "SELECT zcta_geoid20, addresskey FROM admin.zcta_eac_pharm_60min_osrm_drive"
# )
#### From a previously calculated file ####
# Read only the four fields that should be retained.
zcta_pharm_id_pairs.dt <- data.table::fread(
  file.path(
    geo_dir,
    "network_distances",
    "zcta_pharmacies_within60_or_nearest20_driving",
    "zcta_pharmacies_within60_or_nearest20_driving.csv"
  ),
  select = c(
    "zcta_geoid20",
    "AddressKey"
  ),
  colClasses = list(
    character = c("zcta_geoid20", "AddressKey")
  )
)
data.table::setnames(zcta_pharm_id_pairs.dt, "AddressKey", "addresskey")

### ZCTA centroids Lat/Lon ####
# DBI::dbListFields(con, Id(schema = "admin", table = "zcta_2020_enviroatlas_centroids"))
zcta_ea_pw_centroids.dt <- DBI::dbGetQuery(
  con,
  "
  SELECT zcta_geoid20, centroid_lon AS zcta_lon, centroid_lat AS zcta_lat
  FROM admin.zcta_2020_enviroatlas_centroids
  "
) |> as.data.table()

### Pharmacy locations ####
# DBI::dbListFields(con, Id(schema = "ref", table = "pharmacy_locations"))
pharm_locations.dt <- DBI::dbGetQuery(
  con,
  "
  SELECT addresskey, longitude AS pharm_lon, latitude AS pharm_lat
  FROM admin.pharmacy_locations
  "
) |> as.data.table()

# pharm_locations.dt <- openxlsx::read.xlsx(
#   file.path(
#     geo_dir,
#     "Pharmacies",
#     "PharmacyLocation",
#     "Addresses_With_Lat_Long.xlsx"
#   )
# ) |>
#   as.data.table()

# data.table::setnames(pharm_locations.dt, c("AddressKey", "longitude", "latitude"), c("addresskey", "pharm_lon", "pharm_lat"))
# pharm_locations.dt$unique_key <- NULL

## Data processing ####
### Merge in centroid lat/lon ####
zcta_pharm_pairs.dt <- merge(
  zcta_pharm_id_pairs.dt, zcta_ea_pw_centroids.dt,
  by = "zcta_geoid20",
  all.x = T, all.y = F
)
### Merge in pharmacy lat/lon ####
zcta_pharm_pairs.dt <- merge(
  zcta_pharm_pairs.dt, pharm_locations.dt,
  by = "addresskey",
  all.x = T, all.y = F
)

## Calculate geodesic distances ####
t1 <- Sys.time()
zcta_pharm_pairs.dt[, zcta_pharm_gd_dist_meters := geodist::geodist_vec(
  zcta_lon,
  zcta_lat,
  pharm_lon,
  pharm_lat,
  paired = TRUE,
  measure = "geodesic"
)]
t2 <- Sys.time()

calc_duration <- t2 - t1
overall_duration <- t2 - t0


## Results messages ####
cat(paste0("\nCalculation duration: ", round(calc_duration, 1), " seconds\n\n"))

cat(paste0("\nOverall duration: ", round(overall_duration, 1), " seconds\n"))

nrow(zcta_pharm_pairs.dt)
cat("\n\nSummary of missing distance (true == Missing)\n")
table(is.na(zcta_pharm_pairs.dt$distance_m))

cat("\n\nSummary of missing pharmacy lat/lon (true == Missing)\n")
table(is.na(zcta_pharm_pairs.dt$pharm_lat) | is.na(zcta_pharm_pairs.dt$pharm_lon))

## Cleanup and save ####
# names(zcta_pharm_pairs.dt)
zcta_pharm_pairs.dt[, c("zcta_lon", "zcta_lat", "pharm_lon", "pharm_lat")] <- NULL

saveRDS(zcta_pharm_pairs.dt, file.path(Sys.getenv("REPO_DIR"), "zcta_pharmacy_geodesic.rds"))

## Submit to Database ####



## Close connection tunnel ####
DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)

