library(data.table)
library(DBI)
library(dplyr)

scratch_dir <- Sys.getenv("SCRATCH_DIR")

source(file.path("R", "functions", "db_functions.R"))

tunnel_pid <- start_ssh_tunnel()
con <- set_maindb_conn()


csv_file <- file.path(
  Sys.getenv("SCRATCH_DIR"),
  "Data", "Geo", "USA",
  "network_distances",
  "tract_pharmacies_within60_or_nearest20_driving",
  "tract_pharmacies_within60_or_nearest20_driving.csv"
)

temp_file <- paste0(csv_file, ".tmp")

# Read only the four fields that should be retained.
routes <- data.table::fread(
  csv_file,
  select = c(
    "tract_geoid20",
    "addresskey",
    "distance_driving_meters",
    "time_driving_min"
  ),
  colClasses = list(
    character = c("tract_geoid20", "addresskey"),
    numeric = c(
      "distance_driving_meters",
      "time_driving_min"
    )
  )
)

# Add an index to routes for addresskey
data.table::setindex(routes, tract_geoid20)
data.table::setindex(routes, addresskey)


tract_attributes.df <- DBI::dbGetQuery(
  con,
  'SELECT 
  "GEOID", 
  total_estimate AS pop, 
  nh_white_estimate AS white_pop,
  nh_black_estimate AS black_pop,
  hispanic_estimate AS hisp_pop,
  nh_asian_estimate AS asian_pop,
  "nh_nativeHawaiian_estimate" AS hawaiian_pop, 
  nh_native_estimate AS native_pop,
  hh_pvty_below_50_estimate,
  hh_pvty_below_99_estimate,
  public_insurance_total_count,
  "privateIns_total_count" AS private_insurance_total_count,
  medicare_total_count,
  medicaid_total_count,
  dev_class, 
  "popDens_sqmi", 
  hhsize_vehicle_total_estimate AS hh_count 
  FROM admin.tract_attributes_acs5_18to22'
)

tract_attributes.df$nativeComb_pop <- tract_attributes.df$hawaiian_pop + tract_attributes.df$native_pop

tract_attributes.df$other_pop <- tract_attributes.df$pop - (
  tract_attributes.df$white_pop +
    tract_attributes.df$black_pop +
    tract_attributes.df$hisp_pop +
    tract_attributes.df$asian_pop +
    tract_attributes.df$nativeComb_pop
)

tract_attributes.df$low_income_pop <- tract_attributes.df$hh_pvty_below_50_estimate + tract_attributes.df$hh_pvty_below_99_estimate


# RUCA info
tract_ruca.df <- DBI::dbGetQuery(con, "SELECT tract_fips20, secondary_ruca FROM raw.tract_23_ruca")

tract_attributes.df <- merge(
  tract_attributes.df, tract_ruca.df,
  by.x = "GEOID", by.y ="tract_fips20",
  all.x = T, all.y = F
)

tract_attributes.df <- dplyr::filter(tract_attributes.df, pop >= 1000 & hh_count > 0) # there are 770 of 83359 tracts with population & hhcount > 0 which are excluded because they have a population below 1000
tract_attributes.df <- dplyr::filter(tract_attributes.df, !is.na(secondary_ruca)) # this should drop an additional 869 for a total of 81720 tracts.

# Better urbanicity definition (<1000 / 1000–5000 / >5000)
tract_attributes.df$comp_urban_5k <- NA
tract_attributes.df$comp_urban_5k <- ifelse(tract_attributes.df$popDens_sqmi > 5000 & tract_attributes.df$secondary_ruca %in% c(1.0), "urban", tract_attributes.df$comp_urban_5k)
tract_attributes.df$comp_urban_5k <- ifelse(tract_attributes.df$popDens_sqmi <= 5000 & tract_attributes.df$secondary_ruca %in% c(1.0), "suburban", tract_attributes.df$comp_urban_5k)
tract_attributes.df$comp_urban_5k <- ifelse(tract_attributes.df$secondary_ruca %in% c(1.1), "suburban", tract_attributes.df$comp_urban_5k)
tract_attributes.df$comp_urban_5k <- ifelse(tract_attributes.df$popDens_sqmi >= 1000 & tract_attributes.df$secondary_ruca %in% c(2.0, 3.0), "suburban", tract_attributes.df$comp_urban_5k)
tract_attributes.df$comp_urban_5k <- ifelse(tract_attributes.df$secondary_ruca %in% c(4.0, 4.1, 7.0, 7.1, 7.2), "suburban", tract_attributes.df$comp_urban_5k)
tract_attributes.df$comp_urban_5k <- ifelse(tract_attributes.df$popDens_sqmi >= 1000 & tract_attributes.df$popDens_sqmi <= 5000 & tract_attributes.df$secondary_ruca %in% c(10.0), "suburban", tract_attributes.df$comp_urban_5k)
tract_attributes.df$comp_urban_5k <- ifelse(tract_attributes.df$popDens_sqmi < 1000 & tract_attributes.df$secondary_ruca %in% c(2.0, 3.0, 8.1, 8.2), "rural", tract_attributes.df$comp_urban_5k)
tract_attributes.df$comp_urban_5k <- ifelse(tract_attributes.df$secondary_ruca %in% c(2.1, 5.0, 5.1, 6.0, 8.0, 9.0, 10.1, 10.2, 10.3), "rural", tract_attributes.df$comp_urban_5k)
tract_attributes.df$comp_urban_5k <- ifelse((tract_attributes.df$popDens_sqmi < 1000 | tract_attributes.df$popDens_sqmi > 5000) & tract_attributes.df$secondary_ruca %in% c(10.0), "rural", tract_attributes.df$comp_urban_5k)



pharmacy_year.df <- DBI::dbGetQuery(
  con,
  'SELECT ncpdpid, year, addresskey FROM raw.pharmacy_year'
)

setDT(tract_attributes.df)
setDT(pharmacy_year.df)

focal_year <- 2024

years <- 2010:2024
names(years) <- paste0("y", years)

tractAcc_years.list <- lapply(years, function(focal_year) {
  ## --- setup -------------------------------------------------------------
  pharmacy_focalYear.dt <- pharmacy_year.df[year == focal_year]

  d0_map <- c(urban = 0.66, suburban = 1.25, rural = 5.16)   # CMS anchor distances (miles)

  dt <- copy(routes)
  dt[, miles := distance_driving_meters / 1609.344]
  dt[tract_attributes.df, comp_urban_5k := i.comp_urban_5k, on = .(tract_geoid20 = GEOID)]


  dt <- dt[!is.na(comp_urban_5k)]
  dt <- dt[addresskey %in% pharmacy_focalYear.dt$addresskey]

  dt[, d0 := d0_map[comp_urban_5k]]
  dt[, w  := exp(-log(2) * (miles / d0)^2)]

  dt <- dt[w >= 0.001]                          #
  # Normalization
  dt[, Wi := w / sum(w), by = tract_geoid20]    # re-run normalizations AFTER filtering
  dt[, Wj := w / sum(w), by = addresskey]

  # ## Normalizations ####
  # dt[, Wi := w / sum(w), by = tract_geoid20]   # share of tract i's demand going to pharmacy j
  # dt[, Wj := w / sum(w), by = addresskey]      # share of pharmacy j's capacity going to tract i

  ## Expected demand and supply ratio
  dt[tract_attributes.df, pop := i.pop, on = .(tract_geoid20 = GEOID)]

  pharm <- dt[, .(D_j = sum(Wi * pop)), by = addresskey]
  pharm[, S_j := 1]                                    # swap in capacity vector if/when you have one
  pharm[, R_j := S_j / D_j]

  ## Accessibility (tract_level) #### 
  dt[pharm, R_j := i.R_j, on = "addresskey"]
  access <- dt[, .(A = sum(Wj * R_j)), by = tract_geoid20]

  ## tracts with zero pharmacies within 60 min never appear in `routes`:
  access <- merge(tract_attributes.df, access,
                  by.x = "GEOID", by.y = "tract_geoid20", all.x = TRUE)
  access[is.na(A), A := 0]

  ## Pharmacy Level ####

  race_cols <- c("white_pop", "black_pop", "hisp_pop",
                 "asian_pop", "nativeComb_pop", "other_pop")
  ses_cols  <- c("low_income_pop",
                 "public_insurance_total_count", "private_insurance_total_count",
                 "medicare_total_count", "medicaid_total_count")
  alloc_cols <- c("pop", race_cols, ses_cols)

  # bring tract-level counts onto the tract-pharmacy pairs
  dt[tract_attributes.df,
     (setdiff(alloc_cols, "pop")) := mget(paste0("i.", setdiff(alloc_cols, "pop"))),
     on = .(tract_geoid20 = GEOID)]

  # expected users of pharmacy j: total, by race, and by income/insurance
  pharm_pop <- dt[, lapply(.SD, function(p) sum(Wi * p)),
                  by = addresskey, .SDcols = alloc_cols]

  setnames(pharm_pop, alloc_cols, paste0("exp_", alloc_cols))
  pharm_pop[pharm, `:=`(D_j = i.D_j, R_j = i.R_j), on = "addresskey"]

  return(list(tract = access, pharmacy = pharm_pop))

})

saveRDS(tractAcc_years.list, file.path(scratch_dir, "Data", "repoData", "pharmacy-osrm", "tractAcc_years_list.rds"))


summaryStats.list <- lapply(1:length(tractAcc_years.list), function(year_i) {
  
  yearName <- names(tractAcc_years.list)[year_i]
  year <- tractAcc_years.list[[year_i]][["tract"]]


  summary_year.df <- year %>% dplyr::summarize(
    focalYear = yearName,
    overall = matrixStats::weightedMedian(A * 1e4, w = pop, na.rm = T),
    urban = matrixStats::weightedMedian(ifelse(comp_urban_5k == "urban", A, NA) * 1e4, w = pop, na.rm = T),
    suburban = matrixStats::weightedMedian(ifelse(comp_urban_5k == "suburban", A, NA) * 1e4, w = pop, na.rm = T),
    rural = matrixStats::weightedMedian(ifelse(comp_urban_5k == "rural", A, NA) * 1e4, w = pop, na.rm = T),
    pctl_5 = Hmisc::wtd.quantile(A*1e4, weights = pop, probs = 0.05),
    pctl_10 = Hmisc::wtd.quantile(A*1e4, weights = pop, probs = 0.1)
  )

  # if (this_year > 2010) {
  #   rbind(summary_year.df, summary.df)
  # } else {
  #   summary.df <- summary_year.df
  # }
  
})

(summary.df <- iotools::fdrbind(summaryStats.list))

## MAP THIS ####
library(tmap)
tmap_mode("view")
# tmap_mode("plot")


# Use sf package to get tracts from the database
tracts_tl.sf <- sf::st_read(
  dsn = con,
  query = '
    SELECT "geoid_20" AS tract_geoid20, geometry FROM raw.tract22_cb_5m
  '
)

close_ssh_tunnel(tunnel_pid)
DBI::dbDisconnect(con)

# names(access)
# names(tracts.sf)

tracts.sf <- merge(
  tracts_tl.sf, access,
  by = "tract_geoid20",
  all.x = T, all.y = F
)

tracts.sf <- merge(
  tracts.sf, tract_attributes.df,
  by.x = "tract_geoid20", by.y = "GEOID",
  all.x = T, all.y = F
)

tracts.sf <- tigris::shift_geometry(tracts.sf)
tracts.sf$access <- ifelse(tracts.sf$A > 0.002, 0.002, tracts.sf$A)

tracts.sf$pharm_per10k <- tracts.sf$access * 1e4

# state_tracts.sf <- dplyr::filter(tracts.sf, substr(tract_geoid20, 1, 2) %in% "36")
state_tracts.sf <- tracts.sf

state_tracts.sf$A <- ifelse(state_tracts.sf$A > 0.01, 0.01, state_tracts.sf$A)

tract_map <- tm_shape(state_tracts.sf) +
  tm_polygons(
    fill = "pharm_per10k",
    fill.scale = tm_scale_intervals(
      style = "fisher",
      n = 10
    ),
    fill.legend = tm_legend(
      title = "pharm_per10k"
    ),
    col = "white",
    lwd = 0.1
  ) +
  tm_layout(
    frame = FALSE
  ) +
  tm_view(use_WebGL = FALSE)

tract_map

tmap_save(tract_map, file.path("Reports", "pharmacy_access_map.html"))



