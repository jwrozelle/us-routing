library(httr)
library(curl)
library(fs)
library(tidyverse)
library(tidycensus)
library(data.table)

## SETUP ####

scratch_dir <- Sys.getenv("SCRATCH_DIR")
CT_2022_cw_dir <- file.path(scratch_dir, "Data", "Geo", "USA", "CT_2022_cw")

fs::dir_create(CT_2022_cw_dir)

# Census Connecticut County to County Subdivision Crosswalk
# This file maps each Connecticut town/county subdivision from its old county
# to its new county-equivalent / planning region.
url <- "https://www2.census.gov/geo/docs/reference/ct_change/ct_cou_to_cousub_crosswalk.txt"
dl_file <- file.path(CT_2022_cw_dir, basename(url))

curl::curl_download(
  url = url,
  destfile = dl_file,
  quiet = FALSE
)


## READ COUNTY SUBDIVISION CROSSWALK ####

# The Census text file has a glossary after the data table.
# This reads only the actual data rows to avoid fread() warnings.
xwalk_lines <- readLines(dl_file)

glossary_start <- grep("^GLOSSARY", xwalk_lines)

if (length(glossary_start) > 0) {
  xwalk_lines <- xwalk_lines[seq_len(glossary_start[1] - 1)]
}

xwalk_lines <- xwalk_lines[nzchar(trimws(xwalk_lines))]

csub20_to_csub22.dt <- data.table::fread(
  text = paste(xwalk_lines, collapse = "\n"),
  sep = "|",
  colClasses = "character"
)

setDT(csub20_to_csub22.dt)

# Clean Census column names
names(csub20_to_csub22.dt) <- names(csub20_to_csub22.dt) %>%
  stringr::str_replace_all('"', "") %>%
  stringr::str_replace_all("\\s*\\(.*?\\)", "") %>%
  stringr::str_replace_all("\\s+", "_")

# Create 2020 legacy county GEOID and 2022 county-equivalent/planning region GEOID
csub20_to_csub22.dt[
  ,
  `:=`(
    GEOID_COUNTY_20 = paste0(STATEFP, OLD_COUNTYFP),
    GEOID_COUNTY_22 = paste0(STATEFP, NEW_COUNTYFP)
  )
]

# Remove residual "county subdivisions not defined" records.
# These have zero population in the 2020 DHC county subdivision data.
csub20_to_csub22.dt <- csub20_to_csub22.dt[
  COUSUBFP != "00000"
]

# Quick check: each real 2020 county subdivision should appear once.
csub_dup_check <- csub20_to_csub22.dt[
  ,
  .N,
  by = OLD_COUSUB_GEOID
][N > 1]

if (nrow(csub_dup_check) > 0) {
  stop("Some OLD_COUSUB_GEOID values appear more than once.")
}


## PULL 2020 COUNTY SUBDIVISION POPULATION DATA ####

# Optional, if not already set:
# census_api_key(Sys.getenv("CENSUS_API_KEY"), install = TRUE, overwrite = TRUE)

# 2020 Decennial DHC P12: Sex by Age for Selected Age Categories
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

ct_csub <- get_decennial(
  geography = "county subdivision",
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

setDT(ct_csub)

# Extract county subdivision FIPS for checking/removing residual 00000 rows.
ct_csub[
  ,
  COUSUBFP := substr(GEOID, 6, 10)
]

ct_csub <- ct_csub[
  COUSUBFP != "00000"
]


## MERGE POPULATION ONTO COUNTY SUBDIVISION CROSSWALK ####

csub20_to_csub22.dt <- merge(
  csub20_to_csub22.dt,
  ct_csub[
    ,
    .(
      GEOID,
      NAME,
      total_pop,
      male_total,
      female_total,
      female_15_to_49
    )
  ],
  by.x = "OLD_COUSUB_GEOID",
  by.y = "GEOID",
  all.x = TRUE,
  all.y = FALSE
)

# Make sure every town/county subdivision received population data.
missing_csub_pop_check <- csub20_to_csub22.dt[
  is.na(total_pop)
]

if (nrow(missing_csub_pop_check) > 0) {
  stop("Some county subdivisions did not merge to 2020 DHC population data.")
}


## CALCULATION ####

# Aggregate 2020 town/county-subdivision population from old counties
# to 2022 county-equivalent planning regions.
county_20_to_22_cw.dt <- csub20_to_csub22.dt[
  ,
  .(
    total_population = sum(total_pop, na.rm = TRUE),
    women_15to49 = sum(female_15_to_49, na.rm = TRUE)
  ),
  by = .(
    GEOID_COUNTY_20,
    GEOID_COUNTY_22
  )
]

# Calculate total 2020 population denominators within each legacy county.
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

# Total population and women 15-49 weights.
# These names match the original script.
county_20_to_22_cw.dt[
  ,
  `:=`(
    c20_to_c22_total_pop_weights =
      total_population / total_pop_2020county,
    
    c20_to_c22_women15to49_weights =
      women_15to49 / total_women_15to49_2020county
  )
]

setorder(county_20_to_22_cw.dt, GEOID_COUNTY_20, GEOID_COUNTY_22)


## BASIC CHECKS ####

# Pull direct 2020 county totals to confirm no population was lost by using
# county subdivisions as the intermediate geography.
ct_county <- get_decennial(
  geography = "county",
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

setDT(ct_county)

county_pop_check <- merge(
  ct_county[
    ,
    .(
      GEOID_COUNTY_20 = GEOID,
      total_pop_direct = total_pop,
      women_15to49_direct = female_15_to_49
    )
  ],
  county_2020.dt,
  by = "GEOID_COUNTY_20",
  all = TRUE
)

county_pop_check[
  ,
  `:=`(
    total_pop_diff = total_pop_2020county - total_pop_direct,
    women_15to49_diff = total_women_15to49_2020county - women_15to49_direct
  )
]

if (nrow(county_pop_check[total_pop_diff != 0 | women_15to49_diff != 0]) > 0) {
  stop("County subdivision totals do not match direct county totals.")
}

# Confirm weights sum to 1 within each 2020 legacy county.
county_weight_check <- county_20_to_22_cw.dt[
  ,
  .(
    sum_total_pop_wt = sum(c20_to_c22_total_pop_weights, na.rm = TRUE),
    sum_women15to49_wt = sum(c20_to_c22_women15to49_weights, na.rm = TRUE)
  ),
  by = GEOID_COUNTY_20
]

if (
  nrow(
    county_weight_check[
      abs(sum_total_pop_wt - 1) > 0.000001 |
        abs(sum_women15to49_wt - 1) > 0.000001
    ]
  ) > 0
) {
  stop("Crosswalk weights do not sum to 1 within each 2020 county.")
}


## SAVE OUTPUT ####

saveRDS(
  county_20_to_22_cw.dt,
  file.path(
    CT_2022_cw_dir,
    "county_2020_to_ct_planning_region_2022_weights.rds"
  )
)

data.table::fwrite(
  county_20_to_22_cw.dt,
  file.path(
    CT_2022_cw_dir,
    "county_2020_to_ct_planning_region_2022_weights.csv"
  )
)

county_20_to_22_cw.dt