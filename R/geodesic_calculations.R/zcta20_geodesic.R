# ZCTA to pharmacy geodesic distances ####

# This file gets geodesic distance for ZCTAs to pharmacies. I start with the same
# ZCTA / Pharmacy pairs as I generated using the OSRM server.

## Set up environment ####
### Libraries ####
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
DBI::dbGetQuery(
  con,
  "SELECT * FROM "
)

