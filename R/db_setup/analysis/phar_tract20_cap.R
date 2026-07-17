library(data.table)
library(dplyr)
library(DBI)
library(RPostgres)
library(keyring)


con <- DBI::dbConnect(
  RPostgres::Postgres(),
  host = "localhost",
  port = 5433,
  dbname = "pharmacy",
  user = Sys.getenv("POSTGRES_USER"),
  password = keyring::key_get(
    service = "pharmacy_postgis",
    username = Sys.getenv("POSTGRES_USER")
  )
)


# # Created in the OG medicare repo: R/pharmacy/pharmacy_criticalYear_analysis.R
# distanceToNearest_years.list <- readRDS(file.path(Sys.getenv("OG_MEDICARE_REPO_DIR"), "Pharmacy", "distanceToNearest_years.rds"))

years <- 2023:2024
names(years) <- paste0("y", years)


pharmacy_criticalYears.list <- lapply(years, function(focalYear) {
  
  # focalYear <- years[[2]]
  
  # read in the data
  cbgPharmacy_minDist_loo.list <- readRDS(file.path(Sys.getenv("OG_MEDICARE_REPO_DIR"), "tract", paste0("cbgPharm_loo_", focalYear, ".rds")))
  
  # put pharmacies into a single data.table
  pharmacy.list <- lapply(cbgPharmacy_minDist_loo.list, function(x) as.data.table(x$single_pharmacy))
  pharmacy.dt <- rbindlist(pharmacy.list)
  
  # put tracts with new shortage areas into a single data.table
  tract_new_shortage.dt <- lapply(cbgPharmacy_minDist_loo.list, function(x) as.data.table(x$tract_new_shortage))
  tract_new_shortage.dt <- rbindlist(tract_new_shortage.dt)
  
  # put tracts with worsening shortage areas into a single data.table
  tract_worse_shortage.dt <- lapply(cbgPharmacy_minDist_loo.list, function(x) as.data.table(x$tract_worse_shortage))
  tract_worse_shortage.dt <- rbindlist(tract_worse_shortage.dt)
  
  
  return(list(
    pharmacy.dt = pharmacy.dt,
    tract_new_shortage.dt = tract_new_shortage.dt,
    tract_worse_shortage.dt = tract_worse_shortage.dt
  ))
  
})

# pharmacy Location ID to NCPDP crosswalk ####
## 2023 ####
pharmacy_loc_ncpdp_cw_2023.dt <- pharmacy_criticalYears.list$y2023$pharmacy.dt %>%
  select(
    NCPDP_ID,
    pharmacyID
  )
pharmacy_loc_ncpdp_cw_2023.dt$year <- 2023
## 2024 ####
pharmacy_loc_ncpdp_cw_2024.dt <- pharmacy_criticalYears.list$y2024$pharmacy.dt %>%
  select(
    NCPDP_ID,
    pharmacyID
  )
pharmacy_loc_ncpdp_cw_2024.dt$year <- 2024

pharmacy_loc_ncpdp_cw.dt <- rbind(pharmacy_loc_ncpdp_cw_2023.dt, pharmacy_loc_ncpdp_cw_2024.dt)

# new shortage areas ####
## 2023 ####
tract_new_shortage_2023.dt <- pharmacy_criticalYears.list$y2023$tract_new_shortage.dt
tract_new_shortage_2023.dt$year <- 2023
## 2024 ####
tract_new_shortage_2024.dt <- pharmacy_criticalYears.list$y2024$tract_new_shortage.dt
tract_new_shortage_2024.dt$year <- 2024

tract_new_shortage.dt <- rbind(tract_new_shortage_2023.dt, tract_new_shortage_2024.dt)

# worse shortage areas ####
## 2023 ####
tract_worse_shortage_2023.dt <- pharmacy_criticalYears.list$y2023$tract_worse_shortage.dt
tract_worse_shortage_2023.dt$year <- 2023
## 2024 ####
tract_worse_shortage_2024.dt <- pharmacy_criticalYears.list$y2024$tract_worse_shortage.dt
tract_worse_shortage_2024.dt$year <- 2024

tract_worse_shortage.dt <- rbind(tract_worse_shortage_2023.dt, tract_worse_shortage_2024.dt)

names(tract_new_shortage.dt) <- tolower(names(tract_new_shortage.dt))
names(tract_worse_shortage.dt) <- tolower(names(tract_worse_shortage.dt))

# Write this to the database (overwrite if it already exists) ####
DBI::dbWithTransaction( # safety wrapper: either everything is run, or nothing.
  con, {
    DBI::dbExecute(con, "DROP TABLE IF EXISTS analysis.phar_tract20_worse_psa CASCADE;")
    DBI::dbExecute(con, "DROP TABLE IF EXISTS analysis.phar_tract20_new_psa CASCADE;")

    DBI::dbWriteTable(
      con,
      name = DBI::Id(schema = "analysis", table = "phar_tract20_worse_psa"),
      value = tract_worse_shortage.dt,
      row.names = FALSE,
      overwrite = TRUE
    )

    DBI::dbWriteTable(
      con,
      name = DBI::Id(schema = "analysis", table = "phar_tract20_new_psa"),
      value = tract_new_shortage.dt,
      row.names = FALSE,
      overwrite = TRUE
    )

    # set primary key to geoid, ncpdp_id, year combined
    DBI::dbExecute(
      con,
      '
      ALTER TABLE analysis.phar_tract20_worse_psa
      ADD CONSTRAINT phar_tract20_worse_psa_pkey
      PRIMARY KEY (geoid, ncpdp_id, year);
      '
    )

    
    DBI::dbExecute(
      con,
      '
      ALTER TABLE analysis.phar_tract20_new_psa
      ADD CONSTRAINT phar_tract20_new_psa_pkey
      PRIMARY KEY (geoid, ncpdp_id, year);
      '
    )

  })

