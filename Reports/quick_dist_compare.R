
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


## 8. Load Medicare monthly prescription data from Box ####

# Same source and method as db_analysis/medicare/mc_ncpdp_characteristics.R.
# The file is accessed through a shared link, so the shared-link context is
# passed in the BoxApi header alongside the boxr OAuth token.
#
# box_auth() uses BOX_CLIENT_ID / BOX_CLIENT_SECRET from .Renviron and caches
# the token in ~/.boxr-oauth after the first browser authorization.

library(boxr)
library(httr)
library(openxlsx)

### Authenticate ####
boxr::box_auth()


### Download ####
medicare_box_url <- "https://app.box.com/s/1alou6kpdjts6hrld05igucn1euvmwfr"
medicare_file_id <- "2498216913194"

medicare_tmp <- tempfile(fileext = ".xlsx")

medicare_response <- httr::GET(
  paste0(
    "https://api.box.com/2.0/files/",
    medicare_file_id,
    "/content"
  ),
  httr::config(
    token = getOption("boxr.token")
  ),
  httr::add_headers(
    BoxApi = paste0("shared_link=", medicare_box_url)
  ),
  httr::write_disk(
    medicare_tmp,
    overwrite = TRUE
  )
)

httr::stop_for_status(medicare_response, task = "download Medicare file from Box")


### Read ####
all_ncpdp_month_0929.df <- openxlsx::read.xlsx(medicare_tmp)

unlink(medicare_tmp)


### Standardize NCPDP IDs ####

# NCPDP IDs are 7-character text. Excel may store them as numbers and drop
# leading zeros, so pad back to 7 before joining to retail_ncpdp.dt.

all_ncpdp_month_0929.df$NCPDP_ID <- {
  x <- all_ncpdp_month_0929.df$NCPDP_ID
  out <- if (is.numeric(x)) sprintf("%.0f", x) else trimws(as.character(x))
  out[is.na(x)] <- NA_character_
  short <- !is.na(out) & nchar(out) < 7
  out[short] <- paste0(strrep("0", 7 - nchar(out[short])), out[short])
  out
}

if (anyDuplicated(all_ncpdp_month_0929.df$NCPDP_ID)) {
  warning("Duplicate NCPDP_ID values in Medicare monthly file.")
}

message(
  "Loaded all_ncpdp_month_0929.df: ",
  format(nrow(all_ncpdp_month_0929.df), big.mark = ","), " NCPDP IDs",
  if (exists("retail_ncpdp.dt")) {
    paste0(
      "; ",
      sum(all_ncpdp_month_0929.df$NCPDP_ID %in% retail_ncpdp.dt$ncpdp_provider_id),
      " match retail_ncpdp.dt."
    )
  } else {
    " (retail_ncpdp.dt not loaded; match check skipped)."
  }
)

# process the data using updated rules
message(paste0("There are a total of ", nrow(all_ncpdp_month_0929.df)), " ncpdp IDs in the medicare data.")

## 9. Merge retail definitions into Medicare monthly data ####

# Left join: keep every row of all_ncpdp_month_0929.df; Medicare NCPDP IDs
# absent from Provider Information get NA retail definitions.

if (!exists("retail_ncpdp.dt")) {
  stop("retail_ncpdp.dt not found. Run sections 1-6 first.")
}

mc_retail_cols <- grep("^type_", names(retail_ncpdp.dt), value = TRUE)

mc_retail.df <- merge(
  all_ncpdp_month_0929.df,
  as.data.frame(retail_ncpdp.dt)[, c("ncpdp_provider_id", mc_retail_cols)],
  by.x = "NCPDP_ID",
  by.y = "ncpdp_provider_id",
  all.x = TRUE,
  all.y = FALSE,
  sort = FALSE
)


### Validate ####
if (nrow(mc_retail.df) != nrow(all_ncpdp_month_0929.df)) {
  stop(
    "Merge changed Medicare row count: ",
    nrow(all_ncpdp_month_0929.df), " -> ", nrow(mc_retail.df), "."
  )
}

n_unmatched <- sum(is.na(mc_retail.df[[mc_retail_cols[1]]]))

message(
  "Merged ", length(mc_retail_cols), " retail definitions into ",
  format(nrow(mc_retail.df), big.mark = ","), " Medicare rows; ",
  n_unmatched, " NCPDP IDs have no retail classification."
)






