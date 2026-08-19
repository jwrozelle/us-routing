# Set environment ####
library(data.table)
library(openxlsx)
library(sf)
library(osrm)
library(future)
library(future.apply)
library(dplyr)


## Get environment variables
scratch_dir <- Sys.getenv("SCRATCH_DIR")
repoDir <- Sys.getenv("REPO_DIR")

## Get external functions
source(file.path(repoDir, "R", "functions", "db_functions.R"))

## Set up connections ####
### File paths ####
geo_dir <- file.path(scratch_dir, "Data", "Geo", "USA")



tractPharm_in60mins.dt <- data.table::fread(
  file.path(geo_dir, "network_distances", "tract_pharmacies_within60_or_nearest20_driving", "tract_pharmacies_within60_or_nearest20_driving.csv"),
  colClasses = list(
    character = c("tract_geoid20", "addresskey")
  )
)

dist_50to60.dt <- dplyr::filter(tractPharm_in60mins.dt, time_driving_min > 50 & time_driving_min < 60 & is.finite(time_driving_min) & is.finite(distance_driving_meters))
# names(dist_50to60.dt)

range(dist_50to60.dt$distance_driving_meters / 1609.34)

table(dist_50to60.dt$distance_driving_meters / 1609.34 < 15)

# tract_lvl.dt <- tractPharm_in60mins.dt %>%
#   group_by(tract_geoid20) %>%
#   summarise(
#     min_dist_meters = min(distance_driving_meters, na.rm = T),
#     count_in_10mi = sum(ifelse(distance_driving_meters < (10*1609.34), 1, 0), na.rm = T)
#   )

tract_lvl.dt <- tractPharm_in60mins.dt[
  ,
  .(
    min_dist_meters = min(distance_driving_meters, na.rm = TRUE),
    min_time_mins = min(time_driving_min, na.rm = TRUE),
    count_in_10mi = sum(distance_driving_meters < (10 * 1609.34), na.rm = TRUE),
    count_in_12mi = sum(distance_driving_meters < (12 * 1609.34), na.rm = TRUE)
  ),
  by = tract_geoid20
]

table(tract_lvl.dt$min_dist_meters < (15 * 1609.34))
table(tract_lvl.dt$min_time_mins < (15))

rm(tractPharm_in60mins.dt)
rm(dist_50to60.dt)

