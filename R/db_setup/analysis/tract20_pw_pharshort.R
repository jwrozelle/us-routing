
# Calculate population-weighted tract pharmacy shortage ####
#
# PURPOSE
# -------
# Calculate annual population-weighted distance to the
# nearest operating retail pharmacy for 2020 Census tracts.
#
# Years: 2010-2026
#
# INPUTS (pharmacy database)
# --------------------------
# analysis.cbg20_nearest_retail_pharmacy_by_year
# admin.cbg_attributes_acs5_18to22
# admin.tract_attributes_acs5_18to22
# raw.tract_2020_tl
# raw.tract_20to22_ctdata (if Connecticut correction needed)
#
# OUTPUT
# ------
# analysis.tract20_pw_pharshort_by_year
#
# One row per eligible 2020 Census tract x year.
#
# Distance:
#   CBG nearest-pharmacy geodesic distance, in miles,
#   averaged using CBG ACS total_estimate as weights.
#
# Missing CBG distance:
#   Substitute 20 miles in weighted average.
#
# Shortage thresholds:
#   Urban (>3000 people/sq mi):       >1 mile
#   Suburban (1000-3000):             >2 miles
#   Rural (<1000):                    >10 miles
#   Low income AND low vehicle:       >0.5 mile
#
# Tract eligibility:
#   total_estimate > 0
#   hhsize_vehicle_total_estimate > 0
#
# ACS attributes are fixed across 2010-2026.


## Load environment ####

library(DBI)
library(RPostgres)
library(dplyr)
library(tidyr)

source(file.path("R", "functions", "db_functions.R"))


## Settings ####

years <- 2010:2026
meters_per_mile <- 1609.344
missing_distance_mi <- 20


## Connect to database ####

tunnel_pid <- start_ssh_tunnel()
con <- set_conn("pharmacy")


## Validate source tables ####

required_tables <- c(
  "analysis.cbg20_nearest_retail_pharmacy_by_year",
  "admin.cbg_2020_enviroatlas_centroids",
  "admin.cbg_attributes_acs5_18to22",
  "admin.tract_attributes_acs5_18to22",
  "raw.tract_2020_tl"
)

for (table_name in required_tables) {

  parts <- strsplit(table_name, ".", fixed = TRUE)[[1]]

  if (!DBI::dbExistsTable(
    con,
    DBI::Id(schema = parts[1], table = parts[2])
  )) {
    stop("Missing required table: ", table_name)
  }
}


## Download CBG population weights ####

message("Downloading CBG population weights...")

cbg_pop.df <- DBI::dbGetQuery(
  con,
  "
  SELECT
    cbg_geoid20,
    total_estimate
  FROM admin.cbg_attributes_acs5_18to22;
  "
)

if (
  anyNA(cbg_pop.df$cbg_geoid20) ||
  anyDuplicated(cbg_pop.df$cbg_geoid20)
) {
  stop("Invalid CBG population table.")
}


## Download expected CBG identifiers ####

cbg_ids <- DBI::dbGetQuery(
  con,
  "
  SELECT cbg_geoid20
  FROM admin.cbg_2020_enviroatlas_centroids;
  "
)$cbg_geoid20

if (anyDuplicated(cbg_ids)) {
  stop("Duplicate CBGs in centroid table.")
}

missing_population_cbgs <- setdiff(
  cbg_ids,
  cbg_pop.df$cbg_geoid20
)

if (length(missing_population_cbgs) > 0L) {
  warning(
    length(missing_population_cbgs),
    " CBGs have no ACS population record. ",
    "They cannot contribute to weighted distances."
  )
}


## Download nearest-pharmacy distances ####

message("Downloading CBG-year nearest-pharmacy distances...")

cbg_nearest.df <- DBI::dbGetQuery(
  con,
  "
  SELECT
    cbg_geoid20,
    data_year,
    ncpdp_provider_id,
    distance_geodesic_m
  FROM analysis.cbg20_nearest_retail_pharmacy_by_year
  WHERE data_year BETWEEN 2010 AND 2026;
  "
)


## Validate nearest-pharmacy coverage ####

coverage.df <- cbg_nearest.df %>%
  count(data_year, name = "n_cbgs") %>%
  arrange(data_year)

print(coverage.df)

if (
  !identical(as.integer(coverage.df$data_year), as.integer(years)) ||
  any(coverage.df$n_cbgs != length(cbg_ids))
) {
  stop(
    "Incomplete CBG-year nearest-pharmacy data. ",
    "All years must have the complete CBG universe."
  )
}

if (anyDuplicated(
  cbg_nearest.df[c("cbg_geoid20", "data_year")]
)) {
  stop("Duplicate CBG-year records.")
}

if (!setequal(
  unique(cbg_nearest.df$cbg_geoid20),
  cbg_ids
)) {
  stop("CBG-year identifiers do not match the centroid universe.")
}

if (any(
  cbg_nearest.df$distance_geodesic_m < 0 |
    cbg_nearest.df$distance_geodesic_m > 20 * meters_per_mile,
  na.rm = TRUE
)) {
  stop("CBG distances are outside the expected 0-20 mile range.")
}


## Download tract attributes ####

message("Downloading tract ACS attributes...")

tract_attr.df <- DBI::dbGetQuery(
  con,
  '
  SELECT
    "GEOID"::text AS tract_geoid_acs,
    total_estimate,
    hhsize_vehicle_total_estimate,
    hhsize_vehicle_none_estimate,
    hh_pvty_total_jenny_estimate,
    hh_pvty_below_50_estimate,
    hh_pvty_below_99_estimate
  FROM admin.tract_attributes_acs5_18to22;
  '
)


## Download 2020 tract land area ####

tract_geom.df <- DBI::dbGetQuery(
  con,
  "
  SELECT
    geoid::text AS tract_geoid,
    aland::double precision AS land_area_m2
  FROM raw.tract_2020_tl;
  "
)

if (anyDuplicated(tract_geom.df$tract_geoid)) {
  stop("Duplicate 2020 tract GEOIDs.")
}




## Align Connecticut tract GEOIDs to 2020 ####

ct_cw.df <- DBI::dbGetQuery(con, "
  SELECT DISTINCT
    tract_fips_2022 AS geoid22,
    tract_fips_2020 AS geoid20
  FROM raw.tract_20to22_ctdata;
")

# A simple substitution requires one 2020 ID per 2022 ID.
if (anyDuplicated(ct_cw.df$geoid22)) {
  stop("Connecticut crosswalk is not one-to-one.")
}

tract_attr.df <- tract_attr.df %>%
  left_join(
    ct_cw.df,
    by = c("tract_geoid_acs" = "geoid22")
  ) %>%
  mutate(
    tract_geoid = coalesce(geoid20, tract_geoid_acs)
  ) %>%
  select(-geoid20)

# Confirm eligible tracts match the 2020 CBG geography.
unmatched <- tract_attr.df %>%
  filter(
    total_estimate > 0,
    hhsize_vehicle_total_estimate > 0,
    !tract_geoid %in% substr(cbg_ids, 1, 11)
  )

if (nrow(unmatched) > 0) {
  print(unmatched)
  stop("Unmatched tract GEOIDs remain.")
}

stopifnot(!anyDuplicated(tract_attr.df$tract_geoid))



## Calculate tract characteristics ####

tract.df <- tract_attr.df %>%
  left_join(
    tract_geom.df,
    by = "tract_geoid"
  ) %>%

  # Keep populated tracts with at least one household.
  filter(
    !is.na(total_estimate),
    total_estimate > 0,
    !is.na(hhsize_vehicle_total_estimate),
    hhsize_vehicle_total_estimate > 0
  ) %>%

  mutate(

    # 2020 land area in square miles.
    area_sqmi = land_area_m2 / 2589988.11,

    # Population density from fixed ACS population.
    population_density_sqmi = if_else(
      area_sqmi > 0,
      total_estimate / area_sqmi,
      NA_real_
    ),

    # Same urbanicity thresholds as earlier code.
    urbanicity = case_when(
      population_density_sqmi > 3000 ~ "urban",
      population_density_sqmi >= 1000 &
        population_density_sqmi <= 3000 ~ "suburban",
      population_density_sqmi < 1000 ~ "rural",
      TRUE ~ NA_character_
    ),

    # Households below 100% of poverty threshold.
    poverty_prop = if_else(
      !is.na(hh_pvty_total_jenny_estimate) &
        hh_pvty_total_jenny_estimate > 0,
      (
        hh_pvty_below_50_estimate +
        hh_pvty_below_99_estimate
      ) / hh_pvty_total_jenny_estimate,
      NA_real_
    ),

    low_income = poverty_prop >= 0.20,

    # At least 100 households have no vehicle.
    low_vehicle = hhsize_vehicle_none_estimate >= 100,

    # Initial threshold based on population density.
    base_threshold_mi = case_when(
      urbanicity == "urban" ~ 1,
      urbanicity == "suburban" ~ 2,
      urbanicity == "rural" ~ 10,
      TRUE ~ NA_real_
    ),

    # Low-income AND low-vehicle override.
    shortage_threshold_mi = if_else(
      low_income & low_vehicle,
      0.5,
      base_threshold_mi
    )
  )

message(
  "Eligible tracts: ",
  format(nrow(tract.df), big.mark = ",")
)

print(
  tract.df %>%
    count(urbanicity, name = "n_tracts")
)


## Join CBG population and nearest distances ####

message("Joining population weights and distances...")

cbg_year.df <- cbg_nearest.df %>%
  left_join(
    cbg_pop.df,
    by = "cbg_geoid20"
  ) %>%
  mutate(

    # 12-digit CBG GEOID -> 11-digit tract GEOID.
    tract_geoid = substr(cbg_geoid20, 1, 11),

    # Exclude missing/nonpositive CBG populations
    # from weighted calculations.
    population_weight = if_else(
      !is.na(total_estimate) & total_estimate > 0,
      as.numeric(total_estimate),
      0
    ),

    # Actual geodesic distance, in miles.
    nearest_distance_mi = distance_geodesic_m /
      meters_per_mile,

    # Replace missing nearest-pharmacy distances
    # with 20 miles for population weighting.
    distance_for_weight_mi = coalesce(
      nearest_distance_mi,
      missing_distance_mi
    ),

    missing_nearest = is.na(distance_geodesic_m)
  )


## Calculate population-weighted distances ####

message("Calculating tract-year weighted distances...")

tract_dist.df <- cbg_year.df %>%
  group_by(
    tract_geoid,
    data_year
  ) %>%
  summarise(

    n_cbgs = n(),

    n_cbgs_with_population = sum(
      population_weight > 0
    ),

    n_cbgs_missing_nearest = sum(
      missing_nearest & population_weight > 0
    ),

    cbg_population_sum = sum(population_weight),

    # Weighted mean distance to nearest pharmacy.
    # All missing nearest distances contribute 20 miles.
    pharmDist_popWeight = if (
      sum(population_weight) > 0
    ) {
      sum(
        distance_for_weight_mi * population_weight
      ) / sum(population_weight)
    } else {
      NA_real_
    },

    .groups = "drop"
  )


## Combine distances with tract characteristics ####

# Keep every eligible tract in every year, including
# cases where no usable CBG population weights exist.

tract_year.df <- tidyr::expand_grid(
  tract_geoid = tract.df$tract_geoid,
  data_year = years
) %>%
  left_join(
    tract.df %>%
      select(
        tract_geoid,
        total_estimate,
        hhsize_vehicle_total_estimate,
        population_density_sqmi,
        urbanicity,
        low_income,
        low_vehicle,
        shortage_threshold_mi
      ),
    by = "tract_geoid"
  ) %>%
  left_join(
    tract_dist.df,
    by = c("tract_geoid", "data_year")
  ) %>%
  mutate(

    all_cbgs_missing_nearest =
      !is.na(n_cbgs_with_population) &
      n_cbgs_with_population > 0 &
      n_cbgs_missing_nearest == n_cbgs_with_population,

    # A shortage requires a distance STRICTLY greater
    # than the tract's applicable threshold.
    #
    # When all populated CBGs have no nearest pharmacy,
    # classify the tract as a shortage area.
    #
    # No usable CBG population => undefined classification.

    pw_pharShort = case_when(

      is.na(n_cbgs_with_population) |
        n_cbgs_with_population == 0 ~ NA,

      all_cbgs_missing_nearest ~ TRUE,

      is.na(shortage_threshold_mi) |
        is.na(pharmDist_popWeight) ~ NA,

      TRUE ~ pharmDist_popWeight > shortage_threshold_mi
    )
  ) %>%
  select(
    tract_geoid,
    data_year,
    total_estimate,
    hhsize_vehicle_total_estimate,
    population_density_sqmi,
    urbanicity,
    low_income,
    low_vehicle,
    shortage_threshold_mi,
    n_cbgs,
    n_cbgs_with_population,
    n_cbgs_missing_nearest,
    cbg_population_sum,
    pharmDist_popWeight,
    all_cbgs_missing_nearest,
    pw_pharShort
  ) %>%
  arrange(
    tract_geoid,
    data_year
  )


## Validate tract-year output ####

expected_rows <- nrow(tract.df) * length(years)

if (
  nrow(tract_year.df) != expected_rows ||
  anyDuplicated(
    tract_year.df[c("tract_geoid", "data_year")]
  )
) {
  stop("Tract-year output cardinality mismatch.")
}

if (any(
  tract_year.df$pharmDist_popWeight < 0 |
    tract_year.df$pharmDist_popWeight > missing_distance_mi,
  na.rm = TRUE
)) {
  stop("Invalid weighted distance.")
}

# Check that all tracts with missing nearest pharmacies
# received the 20-mile substitution.

all_missing_check <- tract_year.df %>%
  filter(all_cbgs_missing_nearest) %>%
  filter(
    is.na(pharmDist_popWeight) |
      abs(pharmDist_popWeight - missing_distance_mi) > 1e-8 |
      !pw_pharShort
  )

if (nrow(all_missing_check) > 0L) {
  stop("All-missing CBG tracts were not classified correctly.")
}


## Summarize results before upload ####

summary.df <- tract_year.df %>%
  group_by(data_year) %>%
  summarise(
    n_tracts = n(),
    n_shortage = sum(pw_pharShort, na.rm = TRUE),
    n_nonshortage = sum(!pw_pharShort, na.rm = TRUE),
    n_unclassified = sum(is.na(pw_pharShort)),
    n_all_cbgs_missing = sum(
      all_cbgs_missing_nearest,
      na.rm = TRUE
    ),
    mean_weighted_distance_mi = mean(
      pharmDist_popWeight,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

print(summary.df)


## Upload tract-year table ####

# Upload to a build table first.
# Publish atomically so failed uploads cannot replace
# the existing completed results.

DBI::dbWithTransaction(
  con,
  {

    DBI::dbExecute(
      con,
      "CREATE SCHEMA IF NOT EXISTS analysis;"
    )

    DBI::dbExecute(
      con,
      "
      DROP TABLE IF EXISTS
      analysis.tract20_pw_pharshort_by_year_build;
      "
    )

    DBI::dbWriteTable(
      con,
      name = DBI::Id(
        schema = "analysis",
        table = "tract20_pw_pharshort_by_year_build"
      ),
      value = as.data.frame(tract_year.df),
      row.names = FALSE
    )

    DBI::dbExecute(
      con,
      '
      ALTER TABLE analysis.tract20_pw_pharshort_by_year_build
      ADD CONSTRAINT tract20_pw_pharshort_by_year_build_pkey
      PRIMARY KEY (tract_geoid, data_year);
      '
    )

    uploaded_rows <- DBI::dbGetQuery(
      con,
      "
      SELECT COUNT(*) AS n
      FROM analysis.tract20_pw_pharshort_by_year_build;
      "
    )$n[[1]]

    if (uploaded_rows != expected_rows) {
      stop("Uploaded tract-year row count mismatch.")
    }

    # No CASCADE: prevent accidental deletion
    # of dependent database objects.

    DBI::dbExecute(
      con,
      "
      DROP TABLE IF EXISTS
      analysis.tract20_pw_pharshort_by_year;
      "
    )

    DBI::dbExecute(
      con,
      "
      ALTER TABLE analysis.tract20_pw_pharshort_by_year_build
      RENAME TO tract20_pw_pharshort_by_year;
      "
    )

    DBI::dbExecute(
      con,
      "
      ALTER TABLE analysis.tract20_pw_pharshort_by_year
      RENAME CONSTRAINT tract20_pw_pharshort_by_year_build_pkey
      TO tract20_pw_pharshort_by_year_pkey;
      "
    )

    DBI::dbExecute(
      con,
      "
      CREATE INDEX tract20_pw_pharshort_year_idx
      ON analysis.tract20_pw_pharshort_by_year (data_year);
      "
    )

    DBI::dbExecute(
      con,
      "
      COMMENT ON TABLE analysis.tract20_pw_pharshort_by_year IS
      'Annual population-weighted nearest retail pharmacy
      distance and pharmacy shortage status for eligible
      2020 Census tracts, 2010-2026.

      CBG distances are WGS84 geodesic miles and weighted
      using 2018-2022 ACS CBG total population estimates.

      Missing CBG nearest-pharmacy distances contribute
      20 miles to the weighted mean.

      Density thresholds: urban >1 mile, suburban >2 miles,
      rural >10 miles. Low income plus low vehicle ownership
      overrides the threshold to >0.5 miles.

      ACS population, poverty, vehicle ownership, and tract
      urbanicity remain fixed across all study years.';
      "
    )
  }
)


## Update database statistics ####

DBI::dbExecute(
  con,
  "ANALYZE analysis.tract20_pw_pharshort_by_year;"
)


## Validate published output ####

print(
  DBI::dbGetQuery(
    con,
    '
    SELECT
      data_year,
      COUNT(*) AS n_tracts,

      COUNT(*) FILTER (
        WHERE "pw_pharShort" IS TRUE
      ) AS n_shortage,

      COUNT(*) FILTER (
        WHERE "pw_pharShort" IS NULL
      ) AS n_unclassified

    FROM analysis.tract20_pw_pharshort_by_year

    GROUP BY data_year
    ORDER BY data_year;
    '
  )
)


## Close connection ####

DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)

message("\nCreated analysis.tract20_pw_pharshort_by_year.")
