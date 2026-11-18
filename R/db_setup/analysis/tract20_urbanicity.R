# Tract urbanicity categories ####
#
# PURPOSE
# -------
# Assign every 2020 census tract to an urbanicity category.
# Categories are built from cells of secondary RUCA code x
# population density band. The cells are grouped by how similar
# their pharmacy access is.
#
# CURRENT DEFINITIONS
# -------------------
# urbanicity_dens_ruca_gd24_3cat
#   Cells:    secondary RUCA x density (<1000 / 1000-3000 / >3000 ppsm),
#             with sparse RUCA codes collapsed across density.
#   Access:   2024 retail/IHS pharmacies
#             (type_primary_retail_ihs_halfyears = TRUE), measured from
#             the EnviroAtlas tract centroid with WGS84 geodesic distance:
#               a. distance to the nearest pharmacy
#               b. number of pharmacies within buffer_miles
#   Method:   1. log1p() each measure and convert it to a robust z-score
#                (population-weighted median and MAD). The count is
#                sign-flipped, so higher always means worse access.
#             2. Summarize each cell by the population-weighted median
#                of both z-scores.
#             3. Group the cells with population-weighted Ward
#                clustering (ClustGeo::hclustgeo) and cut at 3 groups.
#             4. Label the groups urban / suburban / rural, ordered by
#                population-weighted mean access burden.
#   Every tract in a clustered cell gets that cell's category,
#   including tracts with no population.
#
# INPUTS
# ------
# ref.tract_geoid20
# raw.tract_23_ruca
# admin.tract_attributes_acs5_18to22
# admin.tract_2020_enviroatlas_centroids
# analysis.tract20_ncpdp_geodesic_pairs
# stage.ncpdp_retail_pharmacy_year
# stage.ncpdp_locations
#
# OUTPUT
# ------
# analysis.tract20_urbanicity
#
#   tract_geoid20
#   urbanicity_dens_ruca_gd24_3cat
#
# All database writes are transactional.


## Libraries ####

library(DBI)
library(RPostgres)
library(dplyr)
library(matrixStats)
library(geodist)
library(ClustGeo)

source(file.path("R", "functions", "db_functions.R"))


## Settings ####

data_year <- 2024L
buffer_miles <- 10
n_categories <- 3L

category_labels <- c("urban", "suburban", "rural")

meters_per_mile <- 1609.344

# Secondary RUCA codes that are too sparse to split by density.
# All 8.x codes and 9.0 are also collapsed (see the cell definition below).
collapse_across_density <- c(
  "2.1",
  "5.0", "5.1",
  "6.0",
  "7.1", "7.2",
  "10.1", "10.2", "10.3"
)


## Connect ####

tunnel_pid <- start_ssh_tunnel()
con <- set_conn("pharmacy")

tryCatch({

  ## Download tract inputs ####
  #
  # The geodesic pairs table holds every NCPDP location within
  # 20 miles of each tract centroid, and at least the nearest 10
  # locations overall. Because of that:
  #   - the buffer count is complete for any buffer up to 20 miles
  #   - the nearest retail pharmacy is exact whenever one is present
  #     among a tract's pairs
  # Tracts with no retail pharmacy among their pairs get
  # nearest_m = NULL here and are filled in below.

  message("Downloading tract inputs...")

  tract_inputs.df <- DBI::dbGetQuery(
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

      tract_access AS (
        SELECT
          gp.tract_geoid AS tract_geoid20,

          MIN(gp.distance_geodesic_m) AS nearest_m,

          COUNT(DISTINCT r.ncpdp_provider_id) FILTER (
            WHERE gp.distance_geodesic_m <= %f
          )::integer AS count_in_buffer

        FROM analysis.tract20_ncpdp_geodesic_pairs AS gp
        INNER JOIN retail AS r
          ON r.address_key = gp.address_key
        GROUP BY gp.tract_geoid
      )

      SELECT
        t.tract_geoid20,
        ruca.secondary_ruca,
        attr.\"popDens_sqmi\" AS pop_density_sqmi,
        attr.total_estimate AS population,
        c.centroid_lon,
        c.centroid_lat,
        ta.nearest_m,
        ta.count_in_buffer

      FROM ref.tract_geoid20 AS t

      LEFT JOIN raw.tract_23_ruca AS ruca
        ON ruca.tract_fips20 = t.tract_geoid20

      LEFT JOIN admin.tract_attributes_acs5_18to22 AS attr
        ON attr.\"GEOID\" = t.tract_geoid20

      LEFT JOIN admin.tract_2020_enviroatlas_centroids AS c
        ON c.geoid = t.tract_geoid20

      LEFT JOIN tract_access AS ta
        ON ta.tract_geoid20 = t.tract_geoid20

      ORDER BY t.tract_geoid20;
      ",
      data_year,
      buffer_miles * meters_per_mile
    )
  )

  stopifnot(
    nrow(tract_inputs.df) > 0,
    !anyDuplicated(tract_inputs.df$tract_geoid20)
  )


  ## Download retail pharmacy locations ####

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
      data_year
    )
  )

  stopifnot(
    nrow(retail_locations.df) > 0,
    !anyNA(retail_locations.df)
  )


  ## Fill nearest distance for tracts with no retail pairs ####
  #
  # Rank every 2024 retail location by fast haversine distance,
  # then take the exact geodesic minimum among the closest 25.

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

  has_centroid <- !is.na(tract_inputs.df$centroid_lon) &
    !is.na(tract_inputs.df$centroid_lat)

  needs_fill <- has_centroid & is.na(tract_inputs.df$nearest_m)

  message(
    "Tracts needing a nearest-pharmacy fill: ",
    format(sum(needs_fill), big.mark = ",")
  )

  for (i in which(needs_fill)) {
    tract_inputs.df$nearest_m[i] <- nearest_geodesic_m(
      tract_inputs.df$centroid_lon[i],
      tract_inputs.df$centroid_lat[i]
    )
  }

  # No retail pharmacy among the pairs means none within 20 miles.
  tract_inputs.df$count_in_buffer[has_centroid &
    is.na(tract_inputs.df$count_in_buffer)] <- 0


  ## Build secondary RUCA x density cells ####

  tracts.df <- tract_inputs.df %>%
    mutate(
      ruca_code = if_else(
        is.na(secondary_ruca) | secondary_ruca == 99,
        NA_character_,
        sprintf("%.1f", secondary_ruca)
      ),

      density_band = case_when(
        pop_density_sqmi < 1000 ~ "<1000",
        pop_density_sqmi <= 3000 ~ "1000-3000",
        pop_density_sqmi > 3000 ~ ">3000"
      ),

      ruca_density_cell = case_when(
        is.na(ruca_code) ~ NA_character_,
        startsWith(ruca_code, "8.") ~ "8: all densities",
        ruca_code == "9.0" ~ "9: all densities",
        ruca_code %in% collapse_across_density ~
          paste0(ruca_code, ": all densities"),
        !is.na(density_band) ~
          paste0(ruca_code, ": PD ", density_band)
      ),

      nearest_miles = nearest_m / meters_per_mile,

      in_clustering = !is.na(ruca_density_cell) &
        is.finite(population) & population > 0 &
        is.finite(nearest_miles) &
        is.finite(count_in_buffer)
    )


  ## Standardize access measures ####
  #
  # Robust z-score of log1p(x): population-weighted median and
  # population-weighted MAD (scaled by 1.4826).

  weighted_robust_z <- function(x, w) {
    x <- log1p(x)

    center <- matrixStats::weightedMedian(x, w)
    spread <- matrixStats::weightedMad(x, w, center = center)

    stopifnot(is.finite(spread), spread > 0)

    (x - center) / spread
  }

  clustered_tracts.df <- tracts.df %>%
    filter(in_clustering) %>%
    mutate(
      # Farther nearest pharmacy = worse access
      nearest_z = weighted_robust_z(nearest_miles, population),

      # Fewer pharmacies in the buffer = worse access
      scarcity_z = -weighted_robust_z(count_in_buffer, population),

      access_burden = (nearest_z + scarcity_z) / 2
    )


  ## Summarize each cell ####

  cells.df <- clustered_tracts.df %>%
    group_by(ruca_density_cell) %>%
    summarise(
      n_tracts = n(),
      median_nearest_miles =
        matrixStats::weightedMedian(nearest_miles, population),
      median_count_in_buffer =
        matrixStats::weightedMedian(count_in_buffer, population),
      nearest_z = matrixStats::weightedMedian(nearest_z, population),
      scarcity_z = matrixStats::weightedMedian(scarcity_z, population),
      # Must come last: later summaries would otherwise see the total
      population = sum(population),
      .groups = "drop"
    )

  stopifnot(nrow(cells.df) >= n_categories)


  ## Population-weighted Ward clustering of cells ####

  ward_tree <- ClustGeo::hclustgeo(
    dist(cells.df[, c("nearest_z", "scarcity_z")]),
    wt = cells.df$population
  )

  cells.df$cluster <- cutree(ward_tree, k = n_categories)


  ## Label clusters from best to worst access ####

  cluster_order.df <- clustered_tracts.df %>%
    left_join(
      cells.df %>% select(ruca_density_cell, cluster),
      by = "ruca_density_cell"
    ) %>%
    group_by(cluster) %>%
    summarise(
      mean_access_burden = weighted.mean(access_burden, population),
      .groups = "drop"
    ) %>%
    arrange(mean_access_burden) %>%
    mutate(
      urbanicity_dens_ruca_gd24_3cat = category_labels
    )

  cells.df <- cells.df %>%
    left_join(
      cluster_order.df %>%
        select(cluster, urbanicity_dens_ruca_gd24_3cat),
      by = "cluster"
    )


  ## Assign categories to all tracts ####

  output.df <- tracts.df %>%
    left_join(
      cells.df %>%
        select(ruca_density_cell, urbanicity_dens_ruca_gd24_3cat),
      by = "ruca_density_cell"
    ) %>%
    select(
      tract_geoid20,
      urbanicity_dens_ruca_gd24_3cat
    )

  stopifnot(
    nrow(output.df) == nrow(tract_inputs.df),
    !anyDuplicated(output.df$tract_geoid20)
  )


  ## Review results ####

  message("\nCell assignments:")
  print(
    cells.df %>%
      arrange(
        factor(urbanicity_dens_ruca_gd24_3cat, levels = category_labels),
        median_nearest_miles
      ) %>%
      select(
        ruca_density_cell,
        urbanicity_dens_ruca_gd24_3cat,
        n_tracts,
        population,
        median_nearest_miles,
        median_count_in_buffer
      ),
    n = Inf
  )

  message("\nCategory summary:")
  print(
    clustered_tracts.df %>%
      left_join(
        cells.df %>%
          select(ruca_density_cell, urbanicity_dens_ruca_gd24_3cat),
        by = "ruca_density_cell"
      ) %>%
      group_by(urbanicity_dens_ruca_gd24_3cat) %>%
      summarise(
        n_cells = n_distinct(ruca_density_cell),
        n_tracts = n(),
        median_nearest_miles =
          matrixStats::weightedMedian(nearest_miles, population),
        median_count_in_buffer =
          matrixStats::weightedMedian(count_in_buffer, population),
        population = sum(population),
        .groups = "drop"
      ) %>%
      mutate(population_share = population / sum(population)) %>%
      arrange(factor(urbanicity_dens_ruca_gd24_3cat, levels = category_labels))
  )

  message(
    "\nTracts without a category: ",
    format(sum(is.na(output.df$urbanicity_dens_ruca_gd24_3cat)), big.mark = ",")
  )


  ## Write table ####

  DBI::dbWithTransaction(
    con,
    {

      DBI::dbExecute(
        con,
        "DROP TABLE IF EXISTS analysis.tract20_urbanicity;"
      )

      DBI::dbExecute(
        con,
        "
        CREATE TABLE analysis.tract20_urbanicity (

          tract_geoid20 TEXT NOT NULL,
          urbanicity_dens_ruca_gd24_3cat TEXT,

          CONSTRAINT tract20_urbanicity_pkey
            PRIMARY KEY (tract_geoid20),

          CONSTRAINT tract20_urbanicity_tract_fk
            FOREIGN KEY (tract_geoid20)
            REFERENCES ref.tract_geoid20 (tract_geoid20),

          CONSTRAINT tract20_urbanicity_dens_ruca_gd24_3cat_chk
            CHECK (
              urbanicity_dens_ruca_gd24_3cat IN
              ('urban', 'suburban', 'rural')
            )
        );
        "
      )

      DBI::dbWriteTable(
        con,
        name = "tmp_tract20_urbanicity",
        value = as.data.frame(output.df),
        temporary = TRUE,
        overwrite = TRUE,
        row.names = FALSE
      )

      n_inserted <- DBI::dbExecute(
        con,
        "
        INSERT INTO analysis.tract20_urbanicity (
          tract_geoid20,
          urbanicity_dens_ruca_gd24_3cat
        )
        SELECT
          tract_geoid20,
          urbanicity_dens_ruca_gd24_3cat
        FROM pg_temp.tmp_tract20_urbanicity;
        "
      )

      if (n_inserted != nrow(output.df)) {
        stop("Insert count mismatch.")
      }

      DBI::dbExecute(
        con,
        "
        COMMENT ON TABLE analysis.tract20_urbanicity IS
        'Urbanicity categories for 2020 census tracts.
        One column per urbanicity definition.
        Built by R/db_setup/analysis/tract20_urbanicity.R.';
        "
      )

      DBI::dbExecute(
        con,
        sprintf(
          "
          COMMENT ON COLUMN
          analysis.tract20_urbanicity.urbanicity_dens_ruca_gd24_3cat IS
          'Three-category urbanicity (urban/suburban/rural).
          Cells of secondary RUCA (2023) x population density
          (<1000 / 1000-3000 / >3000 per sq mi; ACS 2018-2022),
          with sparse RUCA codes collapsed across density, are grouped
          by population-weighted Ward clustering
          (ClustGeo::hclustgeo) on robust z-scores of log1p
          geodesic distance to the nearest %d retail/IHS pharmacy
          and log1p count of such pharmacies within %s geodesic
          miles of the EnviroAtlas tract centroid.
          NULL = RUCA 99, or missing RUCA or density.';
          ",
          data_year,
          format(buffer_miles)
        )
      )

      DBI::dbExecute(
        con,
        "DROP TABLE pg_temp.tmp_tract20_urbanicity;"
      )

    }
  )

  DBI::dbExecute(con, "ANALYZE analysis.tract20_urbanicity;")

  print(DBI::dbGetQuery(
    con,
    "
    SELECT
      urbanicity_dens_ruca_gd24_3cat,
      COUNT(*) AS n_tracts
    FROM analysis.tract20_urbanicity
    GROUP BY urbanicity_dens_ruca_gd24_3cat
    ORDER BY urbanicity_dens_ruca_gd24_3cat;
    "
  ))

},
finally = {

  if (!is.null(con) && DBI::dbIsValid(con)) {
    DBI::dbDisconnect(con)
  }

  if (!is.null(tunnel_pid)) {
    close_ssh_tunnel(tunnel_pid)
  }

})