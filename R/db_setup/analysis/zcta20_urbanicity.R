# ZCTA urbanicity categories ####
#
# PURPOSE
# -------
# Assign every 2020 ZCTA to an urbanicity category: urban, suburban,
# or rural. Categories are built from "cells", which are combinations
# of secondary RUCA code and population-density band. Cells are
# grouped by how similar their pharmacy access is, weighting each
# cell by the number of people who live in it.
#
# METHOD
# ------
# 1. Secondary RUCA code for each ZCTA
#    USDA ERS publishes 2020 RUCA codes for ZIP codes, not ZCTAs.
#    ZIPs are linked to ZCTAs with the UDS ZIP-to-ZCTA crosswalk
#    (raw.zcta20_zip_years_cw, crosswalk_year), which matches the
#    June 2024 ZIP boundaries ERS used. Each ZCTA takes the code of
#    the ZIP Code Area it is named after (the crosswalk row where
#    zip_code = zcta). ERS codes ZIP Code Areas by population share.
#    Point ZIPs (PO boxes, large-volume customers) just take the code
#    of the tract they sit in, which is often a town center, so they
#    are not used when the ZCTA has its own ZIP. ZCTAs with no
#    matching ZIP fall back to the most urban (lowest) code among
#    the ZIPs that crosswalk to them. RUCA 99 (not coded) is treated
#    as missing.
#
# 2. Population-density bands
#    ACS 2020-2024 total population / 2020 TIGER land area:
#    <1000, 1000-3000, and >3000 people per square mile.
#
# 3. Cells
#    Secondary RUCA code x density band. Every band of a cell needs
#    at least min_zctas_per_cell ZCTAs in the clustering sample, so
#    its median is stable. For each RUCA code, use the finest split
#    that meets that minimum:
#      a. three bands: <1000 / 1000-3000 / >3000
#      b. two bands:   <1000 / >=1000
#      c. no split:    "<code>: all densities"
#
# 4. Pharmacy access, measured from the EnviroAtlas
#    population-weighted ZCTA centroid
#    2024 retail/IHS pharmacies (stage.ncpdp_retail_pharmacy_year),
#    WGS84 geodesic distance:
#      a. distance to the nearest pharmacy (miles)
#      b. number of pharmacies (NCPDP IDs) within buffer_miles
#    Each measure is log1p()-transformed and converted to a robust
#    z-score (population-weighted median and MAD), using the ZCTAs
#    in the clustering sample. The count is sign-flipped, so a
#    higher z always means worse access.
#
# 5. Cell profiles
#    Each cell is summarized by the population-weighted MEDIAN of
#    both z-scores, so a few outlying ZCTAs cannot pull a cell's
#    profile.
#
# 6. Clustering
#    Ward's minimum-variance hierarchical clustering of the cell
#    profiles, with each cell weighted by its population
#    (ClustGeo::hclustgeo with no spatial constraint), cut at 3
#    groups. Each cell is one point located at its median profile,
#    so Ward minimizes the population-weighted spread of the cell
#    medians around their group centers. Fit is reported on that
#    same scale: the share of that spread ("inertia") explained by
#    the 3 groups (ClustGeo::withindiss and ClustGeo::inertdiss).
#
# 7. Labels
#    Groups are named urban, suburban, and rural, from the lowest to
#    the highest population-weighted mean access burden (the average
#    of the two z-scores across the group's cells).
#
# 8. Checks printed to the console
#    - ZCTAs that used the RUCA fallback
#    - cell assignments and a category summary
#    - explained inertia
#    - sensitivity: the same clustering using cell MEANS instead of
#      medians, with any cells that change category listed
#
# Every ZCTA in a clustered cell gets that cell's category. This
# includes ZCTAs with no population and ZCTAs outside the clustering
# sample (for example, those with no EnviroAtlas centroid).
#
# INPUTS
# ------
# ref.zcta_geoid20
# raw.zcta_23_ruca                      2020 RUCA codes by ZIP
# raw.zcta20_zip_years_cw               UDS ZIP-to-ZCTA crosswalk
# admin.zcta_attributes_acs5_20to24     population and density
# admin.zcta_2020_enviroatlas_centroids
# analysis.zcta20_ncpdp_geodesic_pairs
# stage.ncpdp_retail_pharmacy_year
# stage.ncpdp_locations
#
# OUTPUTS
# -------
# Console: the checks listed in step 8 above.
# Viewer:  the RUCA x density table, colored by category.
#
# Only if write_to_db = TRUE (transactional):
# analysis.zcta20_urbanicity
#   zcta_geoid20
#   ruca_density_cell
#   urbanicity_dens_ruca_gd24_3cat


## Libraries ####

library(DBI)
library(RPostgres)
library(dplyr)
library(tidyr)
library(matrixStats)
library(geodist)
library(ClustGeo)
library(gt)

source(file.path("R", "functions", "db_functions.R"))


## Settings ####

pharmacy_year <- 2024L
crosswalk_year <- 2024L
buffer_miles <- 10
n_categories <- 3L
min_zctas_per_cell <- 20L

category_labels <- c("urban", "suburban", "rural")

category_colors <- c(
  urban = "#F8766D",
  suburban = "#00BA38",
  rural = "#619CFF"
)

# FALSE: run and review only. TRUE: also write analysis.zcta20_urbanicity.
write_to_db <- TRUE

meters_per_mile <- 1609.344


## Helper functions ####

# Robust z-score of log1p(x): population-weighted median and MAD
robust_z <- function(x, w) {
  x <- log1p(x)

  center <- matrixStats::weightedMedian(x, w)
  spread <- matrixStats::weightedMad(x, w, center = center)

  stopifnot(is.finite(spread), spread > 0)

  (x - center) / spread
}

# Population-weighted Ward clustering of cell profiles.
# Returns one category label per cell, ordered from best to worst
# access by population-weighted mean access burden.
cluster_cells <- function(nearest_z, scarcity_z, population) {
  ward_tree <- ClustGeo::hclustgeo(
    dist(cbind(nearest_z, scarcity_z)),
    wt = population
  )

  cluster <- cutree(ward_tree, k = n_categories)

  burden <- (nearest_z + scarcity_z) / 2

  cluster_burden <- sapply(seq_len(n_categories), function(k) {
    weighted.mean(burden[cluster == k], population[cluster == k])
  })

  category_labels[rank(cluster_burden)][cluster]
}

# Geodesic distance to the nearest 2024 retail pharmacy, for ZCTAs
# with no retail pharmacy in the pairs table. Ranks every location
# by fast haversine distance, then takes the exact geodesic minimum
# among the closest 25.
nearest_geodesic_m <- function(lon, lat) {
  haversine_m <- geodist::geodist_vec(
    x1 = lon,
    y1 = lat,
    x2 = retail_locations.df$longitude,
    y2 = retail_locations.df$latitude,
    measure = "haversine"
  )

  closest <- order(haversine_m)[1:25]

  min(geodist::geodist_vec(
    x1 = lon,
    y1 = lat,
    x2 = retail_locations.df$longitude[closest],
    y2 = retail_locations.df$latitude[closest],
    measure = "geodesic"
  ))
}


## 1. Download inputs ####
#
# The geodesic pairs table holds every NCPDP location within 20
# miles of each ZCTA centroid, and at least the nearest 10 overall.
# So the 10-mile count is complete, and the nearest retail pharmacy
# is exact whenever one appears among a ZCTA's pairs. ZCTAs with no
# retail pharmacy among their pairs get nearest_m = NULL here and are
# filled in step 2.

message("Downloading ZCTA inputs...")

tunnel_pid <- start_ssh_tunnel()
con <- set_conn("pharmacy")

zcta_inputs.df <- DBI::dbGetQuery(
  con,
  sprintf(
    "
    WITH retail AS (
      SELECT
        address_key,
        ncpdp_provider_id
      FROM stage.ncpdp_retail_pharmacy_year
      WHERE data_year = %d
    ),

    zcta_access AS (
      SELECT
        gp.zcta_geoid20,

        MIN(gp.distance_geodesic_m) AS nearest_m,

        COUNT(DISTINCT r.ncpdp_provider_id) FILTER (
          WHERE gp.distance_geodesic_m <= %f
        )::integer AS count_in_buffer

      FROM analysis.zcta20_ncpdp_geodesic_pairs AS gp
      INNER JOIN retail AS r
        ON r.address_key = gp.address_key
      GROUP BY gp.zcta_geoid20
    ),

    -- ZIP-level RUCA codes linked to ZCTAs through the crosswalk
    zip_ruca AS (
      SELECT
        LPAD(cw.zip_code::text, 5, '0') AS zip_code,
        cw.zcta,
        NULLIF(r.secondary_ruca::numeric, 99) AS secondary_ruca
      FROM raw.zcta20_zip_years_cw AS cw
      INNER JOIN raw.zcta_23_ruca AS r
        ON LPAD(r.zip_code::text, 5, '0') = LPAD(cw.zip_code::text, 5, '0')
      WHERE cw.year = %d
        AND cw.zcta IS NOT NULL
    ),

    -- The ZIP Code Area each ZCTA is named after
    ruca_own_zip AS (
      SELECT
        zcta AS zcta_geoid20,
        secondary_ruca
      FROM zip_ruca
      WHERE zip_code = zcta
    ),

    -- Fallback: the most urban code among all ZIPs in the ZCTA
    ruca_fallback AS (
      SELECT
        zcta AS zcta_geoid20,
        MIN(secondary_ruca) AS secondary_ruca
      FROM zip_ruca
      GROUP BY zcta
    )

    SELECT
      z.zcta_geoid20,

      COALESCE(own.secondary_ruca, fb.secondary_ruca)::double precision
        AS secondary_ruca,

      (own.secondary_ruca IS NULL AND fb.secondary_ruca IS NOT NULL)
        AS ruca_fallback,

      acs.total_estimate AS population,
      acs.pop_dens_sqmi,
      c.centroid_lon,
      c.centroid_lat,
      za.nearest_m,
      za.count_in_buffer

    FROM ref.zcta_geoid20 AS z

    LEFT JOIN ruca_own_zip AS own
      ON own.zcta_geoid20 = z.zcta_geoid20

    LEFT JOIN ruca_fallback AS fb
      ON fb.zcta_geoid20 = z.zcta_geoid20

    LEFT JOIN admin.zcta_attributes_acs5_20to24 AS acs
      ON acs.zcta_geoid20 = z.zcta_geoid20

    LEFT JOIN admin.zcta_2020_enviroatlas_centroids AS c
      ON c.zcta_geoid20 = z.zcta_geoid20

    LEFT JOIN zcta_access AS za
      ON za.zcta_geoid20 = z.zcta_geoid20

    ORDER BY z.zcta_geoid20;
    ",
    pharmacy_year,
    buffer_miles * meters_per_mile,
    crosswalk_year
  )
)

retail_locations.df <- DBI::dbGetQuery(
  con,
  sprintf(
    "
    SELECT DISTINCT
      l.address_key,
      l.longitude,
      l.latitude
    FROM stage.ncpdp_retail_pharmacy_year AS p
    INNER JOIN stage.ncpdp_locations AS l
      ON l.address_key = p.address_key
    WHERE p.data_year = %d;
    ",
    pharmacy_year
  )
)

DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)

stopifnot(
  nrow(zcta_inputs.df) > 0,
  !anyDuplicated(zcta_inputs.df$zcta_geoid20),
  nrow(retail_locations.df) > 0,
  !anyNA(retail_locations.df)
)


## 2. Fill nearest distance for ZCTAs with no retail pairs ####
#
# No retail pharmacy among the pairs means none within 20 miles,
# so the 10-mile count is 0.

has_centroid <- !is.na(zcta_inputs.df$centroid_lon) &
  !is.na(zcta_inputs.df$centroid_lat)

needs_fill <- has_centroid & is.na(zcta_inputs.df$nearest_m)

message(
  "ZCTAs needing a nearest-pharmacy fill: ",
  format(sum(needs_fill), big.mark = ",")
)

for (i in which(needs_fill)) {
  zcta_inputs.df$nearest_m[i] <- nearest_geodesic_m(
    zcta_inputs.df$centroid_lon[i],
    zcta_inputs.df$centroid_lat[i]
  )
}

zcta_inputs.df$count_in_buffer[
  has_centroid & is.na(zcta_inputs.df$count_in_buffer)
] <- 0L


## 3. Build secondary RUCA x density cells ####

zctas.df <- zcta_inputs.df %>%
  mutate(
    ruca_code = if_else(
      is.na(secondary_ruca),
      NA_character_,
      sprintf("%.1f", secondary_ruca)
    ),

    density_band = case_when(
      pop_dens_sqmi < 1000 ~ "<1000",
      pop_dens_sqmi <= 3000 ~ "1000-3000",
      pop_dens_sqmi > 3000 ~ ">3000"
    ),

    nearest_miles = nearest_m / meters_per_mile,

    in_clustering = !is.na(ruca_code) &
      !is.na(density_band) &
      !is.na(population) & population > 0 &
      !is.na(nearest_miles) &
      !is.na(count_in_buffer)
  )

# For each RUCA code, use the finest density split in which every
# band that has any ZCTAs also has at least min_zctas_per_cell
# ZCTAs in the clustering sample.
density_split.df <- zctas.df %>%
  filter(!is.na(ruca_code), !is.na(density_band)) %>%
  group_by(ruca_code) %>%
  summarise(
    low_ok = !any(density_band == "<1000") ||
      sum(in_clustering & density_band == "<1000") >= min_zctas_per_cell,

    mid_ok = !any(density_band == "1000-3000") ||
      sum(in_clustering & density_band == "1000-3000") >= min_zctas_per_cell,

    high_ok = !any(density_band == ">3000") ||
      sum(in_clustering & density_band == ">3000") >= min_zctas_per_cell,

    at_least_1000_ok = !any(density_band != "<1000") ||
      sum(in_clustering & density_band != "<1000") >= min_zctas_per_cell,

    .groups = "drop"
  ) %>%
  mutate(
    density_split = case_when(
      low_ok & mid_ok & high_ok ~ "3 bands",
      low_ok & at_least_1000_ok ~ "2 bands",
      TRUE ~ "none"
    )
  ) %>%
  select(ruca_code, density_split)

zctas.df <- zctas.df %>%
  left_join(density_split.df, by = "ruca_code") %>%
  mutate(
    ruca_density_cell = case_when(
      is.na(ruca_code) | is.na(density_band) ~ NA_character_,

      density_split == "3 bands" ~
        paste0(ruca_code, ": PD ", density_band),

      density_split == "2 bands" & density_band == "<1000" ~
        paste0(ruca_code, ": PD <1000"),

      density_split == "2 bands" ~
        paste0(ruca_code, ": PD >=1000"),

      TRUE ~ paste0(ruca_code, ": all densities")
    )
  )


## 4. Standardize access measures ####

clustered.df <- zctas.df %>%
  filter(in_clustering) %>%
  mutate(
    # Farther nearest pharmacy = worse access
    nearest_z = robust_z(nearest_miles, population),

    # Fewer pharmacies in the buffer = worse access
    scarcity_z = -robust_z(count_in_buffer, population)
  )


## 5. Summarize each cell ####
#
# Medians are the cell profiles used for clustering. Means are kept
# only for the sensitivity check in step 7.

cells.df <- clustered.df %>%
  group_by(ruca_density_cell, ruca_code) %>%
  summarise(
    n_zctas = n(),
    cell_population = sum(population),

    median_nearest_miles = weightedMedian(nearest_miles, population),
    median_count_in_buffer = weightedMedian(count_in_buffer, population),

    median_nearest_z = weightedMedian(nearest_z, population),
    median_scarcity_z = weightedMedian(scarcity_z, population),

    mean_nearest_z = weighted.mean(nearest_z, population),
    mean_scarcity_z = weighted.mean(scarcity_z, population),

    .groups = "drop"
  ) %>%
  arrange(as.numeric(ruca_code), ruca_density_cell)

stopifnot(nrow(cells.df) >= n_categories)


## 6. Cluster the cells (population-weighted Ward on medians) ####

cells.df$category <- cluster_cells(
  cells.df$median_nearest_z,
  cells.df$median_scarcity_z,
  cells.df$cell_population
)

# Share of the population-weighted spread of cell medians explained
# by the groups. This is the quantity Ward's method works on.
cell_dist <- dist(cbind(cells.df$median_nearest_z, cells.df$median_scarcity_z))

explained_inertia <- 1 -
  ClustGeo::withindiss(
    cell_dist,
    match(cells.df$category, category_labels),
    wt = cells.df$cell_population
  ) /
  ClustGeo::inertdiss(cell_dist, wt = cells.df$cell_population)


## 7. Sensitivity check: cluster on cell means ####

cells.df$category_if_means <- cluster_cells(
  cells.df$mean_nearest_z,
  cells.df$mean_scarcity_z,
  cells.df$cell_population
)


## 8. Assign categories to all ZCTAs ####

zctas.df <- zctas.df %>%
  left_join(
    cells.df %>% select(ruca_density_cell, category),
    by = "ruca_density_cell"
  )

output.df <- zctas.df %>%
  transmute(
    zcta_geoid20,
    ruca_density_cell,
    urbanicity_dens_ruca_gd24_3cat = category
  )

stopifnot(
  nrow(output.df) == nrow(zcta_inputs.df),
  !anyDuplicated(output.df$zcta_geoid20)
)


## 9. Review results ####

message(
  "\nZCTAs with RUCA from the fallback (no matching ZIP Code Area): ",
  format(sum(zctas.df$ruca_fallback), big.mark = ",")
)

message("\nCell assignments:")
print(
  cells.df %>%
    arrange(factor(category, levels = category_labels), median_nearest_miles) %>%
    select(
      ruca_density_cell,
      category,
      n_zctas,
      cell_population,
      median_nearest_miles,
      median_count_in_buffer
    ),
  n = Inf
)

message("\nCategory summary:")
print(
  zctas.df %>%
    filter(in_clustering) %>%
    group_by(category) %>%
    summarise(
      n_cells = n_distinct(ruca_density_cell),
      n_zctas = n(),
      median_nearest_miles = weightedMedian(nearest_miles, population),
      median_count_in_buffer = weightedMedian(count_in_buffer, population),
      population = sum(population),
      .groups = "drop"
    ) %>%
    mutate(population_share = population / sum(population)) %>%
    arrange(factor(category, levels = category_labels))
)

message(
  "\nExplained inertia (share of the population-weighted spread of ",
  "cell medians explained by the ", n_categories, " groups): ",
  round(explained_inertia, 3)
)

message("\nSensitivity: medians (rows) vs. means (columns):")
print(table(
  medians = factor(cells.df$category, levels = category_labels),
  means = factor(cells.df$category_if_means, levels = category_labels)
))

changed_cells.df <- cells.df %>%
  filter(category != category_if_means) %>%
  select(ruca_density_cell, n_zctas, cell_population, category, category_if_means)

if (nrow(changed_cells.df) > 0) {
  message("Cells whose category depends on medians vs. means:")
  print(changed_cells.df, n = Inf)
}

small_cells.df <- cells.df %>%
  filter(n_zctas < min_zctas_per_cell) %>%
  select(ruca_density_cell, n_zctas, cell_population, category)

if (nrow(small_cells.df) > 0) {
  message(
    "\nCells with fewer than ", min_zctas_per_cell,
    " ZCTAs even without a density split (labels are less certain):"
  )
  print(small_cells.df, n = Inf)
}

message(
  "\nZCTAs without a category: ",
  format(sum(is.na(output.df$urbanicity_dens_ruca_gd24_3cat)), big.mark = ",")
)


## 10. RUCA x density table ####
#
# Rows are secondary RUCA codes; columns are density bands. Each
# value is the number of ZCTAs, and the fill color is the category
# that RUCA x density combination was assigned.

band_keys <- c(">3000" = "high", "1000-3000" = "middle", "<1000" = "low")

table.df <- zctas.df %>%
  filter(!is.na(ruca_density_cell)) %>%
  mutate(band = unname(band_keys[density_band])) %>%
  group_by(ruca_code, density_split, band) %>%
  summarise(
    n_zctas = n(),
    category = first(category),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = band,
    values_from = c(n_zctas, category)
  ) %>%
  arrange(as.numeric(ruca_code)) %>%
  mutate(
    ruca_label = case_when(
      density_split == "2 bands" ~ paste0(ruca_code, " *"),
      density_split == "none" ~ paste0(ruca_code, " **"),
      TRUE ~ ruca_code
    )
  ) %>%
  select(
    ruca_label,
    n_zctas_high, n_zctas_middle, n_zctas_low,
    category_high, category_middle, category_low
  )

legend_html <- paste0(
  "<span style='background:", category_colors[["urban"]],
  "; padding:3px 10px; margin-right:8px; font-weight:bold;'>Urban</span>",
  "<span style='background:", category_colors[["suburban"]],
  "; padding:3px 10px; margin-right:8px; font-weight:bold;'>Suburban</span>",
  "<span style='background:", category_colors[["rural"]],
  "; padding:3px 10px; font-weight:bold;'>Rural</span>"
)

cell_table <- table.df %>%
  gt(rowname_col = "ruca_label") %>%
  tab_header(
    title = "ZCTA urbanicity: secondary RUCA x population density",
    subtitle = paste0(
      "Values are numbers of ZCTAs; colors show the assigned category. ",
      "Explained inertia = ", round(explained_inertia, 3), "."
    )
  ) %>%
  tab_stubhead(label = "Secondary RUCA") %>%
  cols_label(
    n_zctas_high = ">3,000 ppsm",
    n_zctas_middle = "1,000-3,000 ppsm",
    n_zctas_low = "<1,000 ppsm"
  ) %>%
  cols_hide(columns = starts_with("category_")) %>%
  fmt_number(columns = starts_with("n_zctas_"), decimals = 0) %>%
  sub_missing(columns = starts_with("n_zctas_"), missing_text = "") %>%
  cols_align(align = "center", columns = starts_with("n_zctas_")) %>%
  tab_style(style = cell_text(weight = "bold"), locations = cells_stub()) %>%
  tab_source_note(
    source_note = paste0(
      "* 1,000-3,000 and >3,000 combined into one cell (>=1,000); ",
      "** all density bands combined into one cell. ",
      "Combined when a band had fewer than ", min_zctas_per_cell,
      " ZCTAs in the clustering sample."
    )
  ) %>%
  tab_source_note(source_note = html(legend_html)) %>%
  tab_options(
    table.width = pct(70),
    table.font.size = px(11),
    data_row.padding = px(4)
  )

for (band in c("high", "middle", "low")) {
  for (category_name in category_labels) {
    rows_in_category <- which(table.df[[paste0("category_", band)]] == category_name)

    if (length(rows_in_category) > 0) {
      cell_table <- cell_table %>%
        tab_style(
          style = list(
            cell_fill(color = category_colors[[category_name]]),
            cell_text(color = "black", weight = "bold")
          ),
          locations = cells_body(
            columns = all_of(paste0("n_zctas_", band)),
            rows = rows_in_category
          )
        )
    }
  }
}

print(cell_table)


## 11. Write table (only if write_to_db = TRUE) ####

if (write_to_db) {

tunnel_pid <- start_ssh_tunnel()
con <- set_conn("pharmacy")

DBI::dbWithTransaction(
  con,
  {
    DBI::dbExecute(con, "DROP TABLE IF EXISTS analysis.zcta20_urbanicity;")

    DBI::dbExecute(
      con,
      "
      CREATE TABLE analysis.zcta20_urbanicity (
        zcta_geoid20 TEXT NOT NULL,
        ruca_density_cell TEXT,
        urbanicity_dens_ruca_gd24_3cat TEXT,

        CONSTRAINT zcta20_urbanicity_pkey
          PRIMARY KEY (zcta_geoid20),

        CONSTRAINT zcta20_urbanicity_zcta_fk
          FOREIGN KEY (zcta_geoid20)
          REFERENCES ref.zcta_geoid20 (zcta_geoid20),

        CONSTRAINT zcta20_urbanicity_dens_ruca_gd24_3cat_chk
          CHECK (urbanicity_dens_ruca_gd24_3cat IN ('urban', 'suburban', 'rural'))
      );
      "
    )

    n_inserted <- DBI::dbAppendTable(
      con,
      DBI::Id(schema = "analysis", table = "zcta20_urbanicity"),
      as.data.frame(output.df)
    )

    if (n_inserted != nrow(output.df)) {
      stop("Insert count mismatch.")
    }

    DBI::dbExecute(
      con,
      "
      COMMENT ON TABLE analysis.zcta20_urbanicity IS
      'Urbanicity categories for 2020 ZCTAs.
      Built by R/db_setup/analysis/zcta20_urbanicity.R.';
      "
    )

    DBI::dbExecute(
      con,
      sprintf(
        "
        COMMENT ON COLUMN analysis.zcta20_urbanicity.urbanicity_dens_ruca_gd24_3cat IS
        'Three-category urbanicity (urban/suburban/rural).
        Cells of secondary RUCA (2020 ZIP codes linked by the %d UDS ZIP-to-ZCTA
        crosswalk; each ZCTA takes its own ZIP Code Area)
        x population density (<1000 / 1000-3000 / >3000 per sq mi; ACS 2020-2024),
        with density bands combined (to >=1000, then all) when a band has < %d ZCTAs,
        grouped by population-weighted Ward clustering (ClustGeo::hclustgeo) of
        cell population-weighted medians of robust z-scores of log1p geodesic
        distance to the nearest %d retail/IHS pharmacy and log1p count of such
        pharmacies within %s geodesic miles of the EnviroAtlas ZCTA centroid.
        NULL = missing RUCA (or RUCA 99) or missing density.';
        ",
        crosswalk_year,
        min_zctas_per_cell,
        pharmacy_year,
        format(buffer_miles)
      )
    )

    DBI::dbExecute(
      con,
      "
      COMMENT ON COLUMN analysis.zcta20_urbanicity.ruca_density_cell IS
      'Secondary RUCA x density cell the category was assigned from.';
      "
    )
  }
)

DBI::dbExecute(con, "ANALYZE analysis.zcta20_urbanicity;")

print(DBI::dbGetQuery(
  con,
  "
  SELECT urbanicity_dens_ruca_gd24_3cat, COUNT(*) AS n_zctas
  FROM analysis.zcta20_urbanicity
  GROUP BY urbanicity_dens_ruca_gd24_3cat
  ORDER BY urbanicity_dens_ruca_gd24_3cat;
  "
))

DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)

}


# comparison
compare.df <- clustered.df %>%
  left_join(cells.df %>% select(ruca_density_cell, category), by = "ruca_density_cell") %>%
  mutate(
    ruca_only = case_when(
      as.numeric(ruca_code) < 4 ~ "metro",
      as.numeric(ruca_code) < 10 ~ "micro / small town",
      TRUE ~ "rural"
    )
  )

# Population-weighted share of ZCTA-level variation in both z-scores
# explained by a grouping (multivariate R-squared)
weighted_r2 <- function(group) {
  x <- as.matrix(compare.df[, c("nearest_z", "scarcity_z")])
  w <- compare.df$population
  total <- sum(w * rowSums(sweep(x, 2, colSums(x * w) / sum(w))^2))
  within <- sum(sapply(split(seq_len(nrow(x)), group), function(i) {
    xi <- x[i, , drop = FALSE]
    sum(w[i] * rowSums(sweep(xi, 2, colSums(xi * w[i]) / sum(w[i]))^2))
  }))
  1 - within / total
}

round(c(
  new_urbanicity = weighted_r2(compare.df$category),
  density_only = weighted_r2(compare.df$density_band),
  ruca_only = weighted_r2(compare.df$ruca_only)
), 3)