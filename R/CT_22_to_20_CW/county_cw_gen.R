library(httr)
library(curl)
library(fs)
library(tidyverse)
library(tidycensus)
library(data.table)

scratch_dir <- Sys.getenv("SCRATCH_DIR")
CT_2022_cw_dir <- file.path(scratch_dir, "Data", "Geo", "USA", "CT_2022_cw")

url <- "https://www2.census.gov/geo/docs/maps-data/data/rel2022/acs22_cousub22_blkgrp20_st09.txt"
dl_file <- file.path(CT_2022_cw_dir, basename(url))

curl::curl_download(
  url = url,
  destfile = dl_file,
  quiet = FALSE
)

csub22_to_bgroup20.dt <- data.table::fread(
  dl_file,
  sep = "|",
  colClasses = c(
    OID_COUSUB_22   = "character",
    GEOID_COUSUB_22 = "character",
    OID_BLKGRP_20   = "character",
    GEOID_BLKGRP_20 = "character"
  )
)


# Make sure the expected area-overlap field exists.
# We use this only to split the very small number of block groups that cross
# more than one 2022 planning-region/county-equivalent GEOID.
if (!"AREALAND_PART" %in% names(csub22_to_bgroup20.dt)) {
  stop("Expected column AREALAND_PART not found in relationship file.")
}

# Extract:
# - 2022 county-equivalent/planning-region GEOID from 2022 county subdivision GEOID
# - 2020 legacy county GEOID from 2020 block group GEOID
csub22_to_bgroup20.dt[
  ,
  `:=`(
    GEOID_COUNTY_22 = substr(GEOID_COUSUB_22, 1, 5),
    GEOID_COUNTY_20 = substr(GEOID_BLKGRP_20, 1, 5)
  )
]


## PULL 2020 BLOCK-GROUP POPULATION DATA ####

# Optional, if not already set:
# census_api_key(Sys.getenv("CENSUS_API_KEY"), install = TRUE, overwrite = TRUE)

# Load 2020 Decennial DHC variable list.
# Useful for inspecting/selecting variables.
dhc_vars <- load_variables(
  year = 2020,
  dataset = "dhc",
  cache = TRUE
)

# Uncomment if you want to inspect interactively.
# View(dhc_vars)

# 2020 DHC P12: Sex by Age for Selected Age Categories
vars <- c(
  total_pop        = "P12_001N",
  male_total       = "P12_002N",
  female_total     = "P12_026N",
  female_15_to_17  = "P12_030N",
  female_18_to_19  = "P12_031N",
  female_20        = "P12_032N",
  female_21        = "P12_033N",
  female_22_to_24  = "P12_034N",
  female_25_to_29  = "P12_035N",
  female_30_to_34  = "P12_036N",
  female_35_to_39  = "P12_037N",
  female_40_to_44  = "P12_038N",
  female_45_to_49  = "P12_039N"
)

# ct_bg <- get_decennial(
  # geography = "block group",
ct_b <- get_decennial(
  geography = "block",
  variables = vars,
  year = 2020,
  sumfile = "dhc",
  state = "CT",
  output = "wide",
  geometry = FALSE
) %>%
  mutate(
    female_15_to_49 = female_15_to_17 +
      female_18_to_19 +
      female_20 +
      female_21 +
      female_22_to_24 +
      female_25_to_29 +
      female_30_to_34 +
      female_35_to_39 +
      female_40_to_44 +
      female_45_to_49
  )

setDT(ct_b)


## CHECK RELATIONSHIP FILE DUPLICATES ####

# Check whether 2020 block groups appear more than once in the relationship file.
# This can happen because a block group intersects multiple 2022 county subdivisions.
bg_dup_check <- csub22_to_bgroup20.dt[
  ,
  .(
    n_rows = .N,
    n_cousub22 = uniqueN(GEOID_COUSUB_22),
    n_county22 = uniqueN(GEOID_COUNTY_22),
    county22s = paste(sort(unique(GEOID_COUNTY_22)), collapse = ", ")
  ),
  by = GEOID_BLKGRP_20
][n_rows > 1]

bg_dup_check[]

# Summary of duplicate block groups.
bg_dup_summary <- bg_dup_check[
  ,
  .(
    n_dup_bgs = .N,
    n_cross_county22 = sum(n_county22 > 1),
    max_county22_per_bg = max(n_county22)
  )
]

bg_dup_summary[]

# Block groups that cross more than one 2022 planning-region/county-equivalent GEOID.
cross_county22_bgs <- bg_dup_check[n_county22 > 1]

cross_county22_bgs[]

# Add population to the true cross-planning-region block groups.
# This tells you whether those ambiguous cases matter for population weighting.
problem_bgs_pop <- merge(
  cross_county22_bgs[, .(GEOID_BLKGRP_20)],
  ct_b[, .(GEOID, total_pop, female_15_to_49)],
  by.x = "GEOID_BLKGRP_20",
  by.y = "GEOID",
  all.x = TRUE,
  all.y = FALSE
)

problem_bgs_pop[]


## BUILD BG20 TO COUNTY22 / PLANNING-REGION CROSSWALK ####

# Collapse county-subdivision rows to unique:
# 2020 block group x 2022 planning-region/county-equivalent.
#
# This removes duplicate county-subdivision rows that are within the same
# 2022 planning region, while preserving the rare cases where one 2020 block
# group crosses two 2022 planning-region/county-equivalent GEOIDs.
bg20_to_county22.dt <- csub22_to_bgroup20.dt[
  ,
  .(
    arealand_part = sum(AREALAND_PART, na.rm = TRUE)
  ),
  by = .(
    GEOID_BLKGRP_20,
    GEOID_COUNTY_20,
    GEOID_COUNTY_22
  )
]

# For block groups that map to more than one 2022 planning region, allocate
# block-group population proportional to the land area of the overlap.
#
# For block groups that map to only one 2022 planning region, this weight is 1.
bg20_to_county22.dt[
  ,
  `:=`(
    bg_arealand_total = sum(arealand_part, na.rm = TRUE),
    n_county22 = .N
  ),
  by = GEOID_BLKGRP_20
]

bg20_to_county22.dt[
  ,
  bg_to_county22_wt := fifelse(
    bg_arealand_total > 0,
    arealand_part / bg_arealand_total,
    1 / n_county22
  )
]

# Sanity check: allocation weights should sum to 1 within each 2020 block group.
bg_weight_check <- bg20_to_county22.dt[
  ,
  .(
    sum_bg_to_county22_wt = sum(bg_to_county22_wt, na.rm = TRUE),
    n_county22 = .N
  ),
  by = GEOID_BLKGRP_20
][
  abs(sum_bg_to_county22_wt - 1) > 0.000001
]

bg_weight_check[]


## MERGE POPULATION ONTO BG20 TO COUNTY22 CROSSWALK ####

bg20_to_county22.dt <- merge(
  bg20_to_county22.dt,
  ct_b[, .(GEOID, total_pop, female_total, female_15_to_49)],
  by.x = "GEOID_BLKGRP_20",
  by.y = "GEOID",
  all.x = TRUE,
  all.y = FALSE
)

# Apply the within-block-group allocation weight.
# This only changes the few block groups that cross 2022 planning regions.
bg20_to_county22.dt[
  ,
  `:=`(
    total_pop_part = total_pop * bg_to_county22_wt,
    women_15to49_part = female_15_to_49 * bg_to_county22_wt
  )
]


## CALCULATE 2020 COUNTY TO 2022 COUNTY-EQUIVALENT WEIGHTS ####

# Numerator:
# For each 2020 legacy county x 2022 planning-region/county-equivalent pair,
# sum the allocated 2020 block-group population.
county_20_to_22_cw.dt <- bg20_to_county22.dt[
  ,
  .(
    total_population = sum(total_pop_part, na.rm = TRUE),
    women_15to49 = sum(women_15to49_part, na.rm = TRUE)
  ),
  by = .(
    GEOID_COUNTY_20,
    GEOID_COUNTY_22
  )
]

# Denominator:
# Total 2020 block-group population within each 2020 legacy county.
county_2020.dt <- county_20_to_22_cw.dt[
  ,
  .(
    total_pop_2020county = sum(total_population, na.rm = TRUE),
    total_women_15to49_2020county = sum(women_15to49, na.rm = TRUE)
  ),
  by = GEOID_COUNTY_20
]

county_20_to_22_cw.dt <- merge(
  county_20_to_22_cw.dt,
  county_2020.dt,
  by = "GEOID_COUNTY_20",
  all.x = TRUE,
  all.y = FALSE
)

# Final weights:
# These translate 2020 legacy county values to 2022 CT county-equivalent /
# planning-region geography using 2020 block-group population.
county_20_to_22_cw.dt[
  ,
  `:=`(
    c20_to_c22_total_pop_weights =
      total_population / total_pop_2020county,
    
    c20_to_c22_women15to49_weights =
      women_15to49 / total_women_15to49_2020county
  )
]

data.table::fwrite(
  county_20_to_22_cw.dt,
  file = file.path(CT_2022_cw_dir, "county_20_to_22_cw.csv"),
  sep = ",",
  na = "",
  quote = TRUE
)


## FINAL CHECKS ####

# Within each 2020 county, weights should sum to 1.
county_weight_check <- county_20_to_22_cw.dt[
  ,
  .(
    sum_total_pop_wt = sum(c20_to_c22_total_pop_weights, na.rm = TRUE),
    sum_women15to49_wt = sum(c20_to_c22_women15to49_weights, na.rm = TRUE)
  ),
  by = GEOID_COUNTY_20
]

county_weight_check[]

# Show any problematic county-level weights.
county_weight_check[
  abs(sum_total_pop_wt - 1) > 0.000001 |
    abs(sum_women15to49_wt - 1) > 0.000001
]





