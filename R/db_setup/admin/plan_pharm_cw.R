library(data.table)
library(dplyr)
library(DBI)
library(RPostgres)
library(keyring)

file <- "/mnt/truenas/pro/Data/MedicareDProject/RawData/Preferred Pharmacy/2023 Q4/pharmacy networks file  PPUF_2023Q4 part 2.txt"
readLines(file, n = 10)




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



# Plan:Pharmacy level ####
## File paths for plan:pharmacy crosswalk
getData_planPharmacy_cw_paths.list <- function() {
  
  planPharmacy_cw_paths.list <- lapply(years, function(year) {
    
    # year <- years[[4]]
    
    # read in plan pharmacy crosswalk for year of interest
    filePath <- file.path(projectData_dir, "Preprocessed", "PreferredPharmacy", paste0("plan_to_pharmacy_crosswalk_", year, ".csv"))
    
    return(filePath)
  })
  
  message("Read in `planPharmacy_cw_paths.list`")
  
  return(planPharmacy_cw_paths.list)
  
}

## plan:pharmacy crosswalk by year ####
getData_planPharmacy_cw_plans.list <- function() {
  
  require(future)
  require(future.apply)
  
  
  if(!exists("planPharmacy_cw_paths.list")) {
    planPharmacy_cw_paths.list <- getData_planPharmacy_cw_paths.list()
  }
  
  if(!exists("planID")) {
    planID <- "CON_PL_SEG_key"
  }
  
  # unique pharmacy plans by year
  planPharmacy_cw_plans.list <-  future_lapply(years, function(year) {
    
    # year <- 2022
    
    # year <- years[[3]]
    yearName <- names(years)[which(years == year)]
    
    # read in plan pharmacy crosswalk for year of interest
    planPharmacy_cw.dt <- data.table::fread(planPharmacy_cw_paths.list[[yearName]])
    
    # get unique plan IDs
    plans.vec <- unique(planPharmacy_cw.dt[[planID]])
    
    rm(planPharmacy_cw.dt)
    
    return(plans.vec)
    
  })
  
  gc()
  
  message("Read in `planPharmacy_cw_plans.list`\n")
  
  return(planPharmacy_cw_plans.list)
  
  
}

