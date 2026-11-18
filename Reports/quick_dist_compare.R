
## Load Environment ####
library(DBI)
library(RPostgres)
library(dplyr)
library(openxlsx)

source("R/functions/db_functions.R")

tunnel_pid <- start_ssh_tunnel()
con <- set_conn("pharmacy")


## Get nearest pharmacy distances per tract ####
# Restrict to pharmacies operating in 2024.
# Driving, walking, and geodesic distances are independently
# calculated to the nearest pharmacy for each measure.

tract_distances.df <- DBI::dbGetQuery(con, "
  WITH pharmacies_2024 AS MATERIALIZED (
    SELECT DISTINCT addresskey
    FROM raw.pharmacy_year
    WHERE year = 2024
      AND addresskey IS NOT NULL
  ),

  driving AS (
    SELECT
      d.tract_geoid,
      MIN(d.distance_driving_meters) / 1609.344
        AS driving_mi
    FROM admin.tract_eac_pharm20_osrm_drive d
    INNER JOIN pharmacies_2024 p
      ON d.addresskey = p.addresskey
    WHERE d.distance_driving_meters >= 0
      AND d.distance_driving_meters < 'Infinity'::float8
    GROUP BY d.tract_geoid
  ),

  walking AS (
    SELECT
      w.tract_geoid,
      MIN(w.distance_walking_meters) / 1609.344
        AS walking_mi
    FROM admin.tract_eac_pharm20_osrm_foot w
    INNER JOIN pharmacies_2024 p
      ON w.addresskey = p.addresskey
    WHERE w.distance_walking_meters >= 0
      AND w.distance_walking_meters < 'Infinity'::float8
    GROUP BY w.tract_geoid
  ),

  geodesic AS (
    SELECT
      tract_geoid,
      distance_miles AS geodesic_mi
    FROM analysis.tract_2020_nearest_pharmacy_by_year
    WHERE year = 2024
  )

  SELECT
    a.\"GEOID\" AS tract_geoid,
    a.dev_class,
    d.driving_mi,
    w.walking_mi,
    g.geodesic_mi

  FROM admin.tract_attributes_acs5_18to22 a

  LEFT JOIN driving d
    ON a.\"GEOID\" = d.tract_geoid

  LEFT JOIN walking w
    ON a.\"GEOID\" = w.tract_geoid

  LEFT JOIN geodesic g
    ON a.\"GEOID\" = g.tract_geoid

  WHERE LOWER(a.dev_class)
    IN ('urban', 'suburban', 'rural')
")


## Calculate tract-level differences and multipliers ####

tract_distances.df <- tract_distances.df %>%
  mutate(
    dev_class = tolower(dev_class),

    # Absolute difference in miles
    difference_mi = driving_mi - geodesic_mi,

    # Driving distance / geodesic distance
    # Exclude missing, infinite, and zero denominators
    multiplier = if_else(
      is.finite(driving_mi) &
        is.finite(geodesic_mi) &
        geodesic_mi > 0,
      driving_mi / geodesic_mi,
      NA_real_
    )
  )


## Summary functions ####

safe_mean <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) NA_real_ else mean(x)
}

safe_median <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) NA_real_ else median(x)
}


## Summarize at tract level ####

summarize_distances <- function(data) {
  data %>%
    summarise(
      n_tracts = n(),

      # Absolute difference: driving minus geodesic
      n_paired = sum(is.finite(difference_mi)),
      mean_difference_mi = safe_mean(difference_mi),
      median_difference_mi = safe_median(difference_mi),

      # Tract-level driving / geodesic multiplier
      n_multiplier = sum(is.finite(multiplier)),
      mean_multiplier = safe_mean(multiplier),
      median_multiplier = safe_median(multiplier),

      # Nearest pharmacy by driving
      n_driving = sum(is.finite(driving_mi)),
      mean_driving_mi = safe_mean(driving_mi),
      median_driving_mi = safe_median(driving_mi),

      # Nearest pharmacy by walking
      n_walking = sum(is.finite(walking_mi)),
      mean_walking_mi = safe_mean(walking_mi),
      median_walking_mi = safe_median(walking_mi),

      # Nearest pharmacy by geodesic distance
      n_geodesic = sum(is.finite(geodesic_mi)),
      mean_geodesic_mi = safe_mean(geodesic_mi),
      median_geodesic_mi = safe_median(geodesic_mi),

      .groups = "drop"
    )
}


## Overall and urbanicity summaries ####

summary.df <- bind_rows(

  # Overall
  summarize_distances(tract_distances.df) %>%
    mutate(dev_class = "Overall", .before = 1),

  # Urban, suburban, rural
  tract_distances.df %>%
    group_by(dev_class) %>%
    summarize_distances() %>%
    mutate(
      dev_class = tools::toTitleCase(dev_class)
    )

) %>%
  mutate(
    dev_class = factor(
      dev_class,
      levels = c(
        "Overall",
        "Urban",
        "Suburban",
        "Rural"
      )
    )
  ) %>%
  arrange(dev_class) %>%
  mutate(
    dev_class = as.character(dev_class),

    # Round statistics, but not observation counts
    across(
      -c(
        dev_class,
        n_tracts,
        n_paired,
        n_multiplier,
        n_driving,
        n_walking,
        n_geodesic
      ),
      ~round(.x, 2)
    )
  )


## Print summary ####

print(summary.df, width = Inf)


## Export Excel ####

output_file <- "tract_nearest_pharmacy_distances_2024.xlsx"

openxlsx::write.xlsx(
  list(
    "Summary" = summary.df,
    "Tract-level" = tract_distances.df
  ),
  file = output_file,
  overwrite = TRUE,
  asTable = TRUE,
  freezePane = TRUE
)

message(
  "Saved: ",
  normalizePath(output_file)
)


## Close database connection ####

DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)
