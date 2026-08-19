library(dplyr)
library(data.table)

scratch_dir <- Sys.getenv("SCRATCH_DIR")
geo_dir <- file.path(scratch_dir, "Data", "Geo", "USA")

nearest20.dt <- readRDS(file.path(out_dir, "tract_nearest20_pharmacies_driving.rds")) |> as.data.table()

pharmacyYear.dt <- openxlsx::read.xlsx(file.path(geo_directory, "Pharmacies", "geocoded_dedup_retail_10_24_filled_flags_ncpdp.xlsx")) # new I guess?
setnames(pharmacyYear.dt, "NCPDP.Provider.ID", "NCPDPID")

years.vec <- 2010:2024
names(years.vec) <- paste0("y", years.vec)


# filter to the pharmacies that are open within a given year
nearest20_years.list <- lapply(years.vec, function(year_i) {

  pharmacyYear_i.dt <- dplyr::filter(pharmacyYear.dt, year == year_i)

  nearest20_yeari.dt <- dplyr::filter(nearest20.dt, AddressKey %in% pharmacyYear_i.dt$Updt_AddressKey)

  return(nearest20_yeari.dt)

})


# For each year, select the nearest open pharmacy to each tract by driving time.
# Tie-breaking:
#   1. shortest driving time
#   2. shortest driving distance
#   3. lowest numeric NCPDPID
#
# NCPDPID is preserved as character in the final output, but converted to
# numeric temporarily so values like "0001234" sort as the number 1234.
nearestTime_years.list <- lapply(years.vec, function(year_i) {

  # Keep only pharmacies open/active in the given year.
  # Rename Updt_AddressKey to AddressKey so it matches nearest20.dt.
  pharmacyYear_i.dt <- as.data.table(pharmacyYear.dt)[
    year == year_i,
    .(
      AddressKey = Updt_AddressKey,
      NCPDPID
    )
  ]

  # Pull the tract-pharmacy driving records for this year.
  # This was already filtered to pharmacies open in the year above.
  nYear_i.dt <- as.data.table(
    nearest20_years.list[[paste0("y", year_i)]]
  )

  # Add NCPDPID to the tract-pharmacy table.
  nYear_i.dt <- merge(
    nYear_i.dt,
    pharmacyYear_i.dt,
    by = "AddressKey",
    allow.cartesian = TRUE
  )

  # Numeric version used only for tie-breaking.
  nYear_i.dt[, NCPDPID_sort := suppressWarnings(as.numeric(NCPDPID))]

  # Put missing/non-numeric NCPDPIDs last.
  nYear_i.dt[is.na(NCPDPID_sort), NCPDPID_sort := Inf]

  # Sort so the preferred pharmacy is first within each tract:
  # shortest time, then shortest distance, then lowest numeric NCPDPID.
  setorder(
    nYear_i.dt,
    GEOID,
    time_driving_min,
    distance_driving_miles,
    NCPDPID_sort
  )

  # Keep the single best pharmacy for each tract.
  nYear_i.dt <- nYear_i.dt[
    ,
    .SD[1],
    by = GEOID
  ]

  # Return only the relevant output columns.
  nYear_i.dt[
    ,
    .(
      GEOID,
      AddressKey,
      NCPDPID,
      time_driving_min,
      distance_driving_miles
    )
  ]

})

table(nearestTime_years.list$y2024$time_driving_min <= 15)

tract_2020.df <- readRDS(
  file = file.path(repoData, "tract", "tract_2020_processedACS.rds")
)












  

