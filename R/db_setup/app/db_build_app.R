library(DBI)
library(glue)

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

stopifnot(DBI::dbIsValid(con))

# ---------------------------------------------------------------------
# App database setup for pharmacy PSA Shiny MVP
#
# Design choices:
#   - Tract geometry source: raw.tract20_cb_500k
#   - Baseline tract map outcome: analysis.tract2020_psa."pw_pharShort"
#   - CAP join key: year + ncpdp_id / ncpdpid
#   - Do not use pharlocid
#   - MVP year handled by app query, not hard-coded into views
# ---------------------------------------------------------------------

exec <- function(sql) {
  cat("\n", sql, "\n")
  DBI::dbExecute(con, sql)
}

# ---------------------------------------------------------------------
# Create app schema
# ---------------------------------------------------------------------


# ---------------------------------------------------------------------
# 1. app.tract20_geom
#
# Lower-resolution cartographic boundary tract geometry.
# Source: raw.tract22_cb_5m
# Join key to 2020 PSA data: geoid_20
# Geometry column: geometry
# ---------------------------------------------------------------------

exec("DROP MATERIALIZED VIEW IF EXISTS app.tract20_geom CASCADE;")

exec("
CREATE MATERIALIZED VIEW app.tract20_geom AS
SELECT
  geoid_20::text AS tract_geoid,

  ST_Multi(
    CASE
      WHEN ST_SRID(\"geometry\") = 4326 THEN \"geometry\"
      WHEN ST_SRID(\"geometry\") = 4269 THEN ST_Transform(\"geometry\", 4326)
      WHEN ST_SRID(\"geometry\") = 0 THEN ST_SetSRID(\"geometry\", 4326)
      ELSE ST_Transform(\"geometry\", 4326)
    END
  )::geometry(MultiPolygon, 4326) AS geom

FROM raw.tract22_cb_5m
WHERE geoid_20 IS NOT NULL
  AND \"geometry\" IS NOT NULL;
")

exec("
CREATE UNIQUE INDEX tract20_geom_uidx
ON app.tract20_geom (tract_geoid);
")

exec("
CREATE INDEX tract20_geom_geom_gix
ON app.tract20_geom
USING gist (geom);
")

exec("ANALYZE app.tract20_geom;")

# ---------------------------------------------------------------------
# 2. app.tract20_psa_year
#
# Narrow tract-year attributes for the baseline shortage map.
# The main map color should use pw_pharShort.
# ---------------------------------------------------------------------

exec("DROP MATERIALIZED VIEW IF EXISTS app.tract20_psa_year CASCADE;")

exec("
CREATE MATERIALIZED VIEW app.tract20_psa_year AS
SELECT
  p.geoid::text AS tract_geoid,
  p.year::integer AS year,

  p.\"pw_pharShort\" AS pw_pharshort,
  p.\"totalPSA\" AS total_psa,
  p.\"pop_inPharShort\" AS pop_in_pharshort,
  p.\"pharmDist_popWeight\" AS pharmdist_popweight,

  p.\"cbg_minDist_gt20_any\" AS cbg_mindist_gt20_any,
  p.\"cbg_minDist_gt20_count\" AS cbg_mindist_gt20_count,
  p.\"cbg_count\" AS cbg_count,

  a.\"NAME\" AS tract_name,
  a.\"total_estimate\" AS total_pop,
  a.\"raceEth_majority\" AS race_eth_majority,
  a.\"raceEth_majority_3\" AS race_eth_majority_3,
  a.\"majorityStrength\" AS majority_strength,
  a.\"lowIncome_tract\" AS low_income_tract,
  a.\"hhVehicle_pct\" AS hh_vehicle_pct,
  a.\"dev_class\" AS dev_class,
  a.\"medicaid_percent\" AS medicaid_percent,
  a.\"insNone_prop\" AS ins_none_prop,
  a.\"area_sqmi\" AS area_sqmi,
  a.\"popDens_sqmi\" AS popdens_sqmi

FROM analysis.tract2020_psa p
LEFT JOIN admin.tract_attributes_acs5_18to22 a
  ON a.\"GEOID\"::text = p.geoid::text
WHERE p.geoid IS NOT NULL
  AND p.year IS NOT NULL;
")

exec("
CREATE UNIQUE INDEX tract20_psa_year_uidx
ON app.tract20_psa_year (tract_geoid, year);
")

exec("
CREATE INDEX tract20_psa_year_year_idx
ON app.tract20_psa_year (year);
")

exec("
CREATE INDEX tract20_psa_year_pw_pharshort_idx
ON app.tract20_psa_year (pw_pharshort);
")

exec("ANALYZE app.tract20_psa_year;")

# ---------------------------------------------------------------------
# 3. app.cap_affected_tracts
#
# CAP pharmacy -> affected tracts.
# Uses only year + ncpdp_id.
# Does not use pharlocid.
# ---------------------------------------------------------------------

exec("DROP MATERIALIZED VIEW IF EXISTS app.cap_affected_tracts CASCADE;")

exec("
CREATE MATERIALIZED VIEW app.cap_affected_tracts AS
SELECT DISTINCT
  year::integer AS year,
  ncpdp_id::text AS ncpdp_id,
  geoid::text AS tract_geoid,
  'new_psa'::text AS effect_type
FROM analysis.phar_tract20_new_psa
WHERE year IS NOT NULL
  AND ncpdp_id IS NOT NULL
  AND geoid IS NOT NULL

UNION ALL

SELECT DISTINCT
  year::integer AS year,
  ncpdp_id::text AS ncpdp_id,
  geoid::text AS tract_geoid,
  'worse_psa'::text AS effect_type
FROM analysis.phar_tract20_worse_psa
WHERE year IS NOT NULL
  AND ncpdp_id IS NOT NULL
  AND geoid IS NOT NULL;
")

exec("
CREATE INDEX cap_affected_tracts_year_ncpdp_idx
ON app.cap_affected_tracts (year, ncpdp_id);
")

exec("
CREATE INDEX cap_affected_tracts_year_ncpdp_effect_idx
ON app.cap_affected_tracts (year, ncpdp_id, effect_type);
")

exec("
CREATE INDEX cap_affected_tracts_tract_year_idx
ON app.cap_affected_tracts (tract_geoid, year);
")

exec("ANALYZE app.cap_affected_tracts;")

# ---------------------------------------------------------------------
# 4. app.cap_pharmacy_points
#
# Corrected concept:
#   - CAP identity: year + ncpdp_id
#   - Pharmacy attributes: raw.pharmacy_year
#   - Pharmacy geometry: analysis.pharmacy_year_locations_4326
#   - Attribute-to-geometry join: year + ncpdpid + addresskey
#   - Do not use pharlocid
# ---------------------------------------------------------------------

if (!exists("exec")) {
  exec <- function(sql) {
    cat("\n", sql, "\n")
    DBI::dbExecute(con, sql)
  }
}

exec("DROP MATERIALIZED VIEW IF EXISTS app.cap_pharmacy_points CASCADE;")

exec("
CREATE MATERIALIZED VIEW app.cap_pharmacy_points AS
WITH cap_counts AS (
  SELECT
    year::integer AS year,
    ncpdp_id::text AS ncpdp_id,
    COUNT(DISTINCT geoid::text)::bigint AS new_psa_tracts,
    0::bigint AS worse_psa_tracts
  FROM analysis.phar_tract20_new_psa
  WHERE year IS NOT NULL
    AND ncpdp_id IS NOT NULL
  GROUP BY year::integer, ncpdp_id::text

  UNION ALL

  SELECT
    year::integer AS year,
    ncpdp_id::text AS ncpdp_id,
    0::bigint AS new_psa_tracts,
    COUNT(DISTINCT geoid::text)::bigint AS worse_psa_tracts
  FROM analysis.phar_tract20_worse_psa
  WHERE year IS NOT NULL
    AND ncpdp_id IS NOT NULL
  GROUP BY year::integer, ncpdp_id::text
),

cap_summed AS (
  SELECT
    year,
    ncpdp_id,
    SUM(new_psa_tracts)::bigint AS new_psa_tracts,
    SUM(worse_psa_tracts)::bigint AS worse_psa_tracts
  FROM cap_counts
  GROUP BY year, ncpdp_id
),

pharmacy_attr_geom AS (
  SELECT DISTINCT ON (
    py.year::integer,
    py.ncpdpid::text,
    py.addresskey::text
  )
    py.year::integer AS year,
    py.ncpdpid::text AS ncpdp_id,
    py.addresskey::text AS addresskey,

    py.npi::text AS npi,
    py.legal_business_name,
    py.name,
    py.store_number,

    py.latitude,
    py.longitude,

    py.physical_location_phone_number,
    py.physical_location_county_parish,
    py.physical_location_msa,
    py.physical_location_pmsa,

    py.dispenser_class_mapped,
    py.primary_provider_type_code,
    py.secondary_provider_type_code,
    py.tertiary_provider_type_code,

    py.is_retail,
    py.newly_open,
    py.closed,

    py.parent_organization_name,
    py.relationship_name,
    py.relationship_type_desc,

    loc.geom_4326::geometry(Point, 4326) AS geom

  FROM raw.pharmacy_year py
  JOIN analysis.pharmacy_year_locations_4326 loc
    ON loc.year::integer = py.year::integer
   AND loc.ncpdpid::text = py.ncpdpid::text
   AND loc.addresskey::text = py.addresskey::text
  WHERE py.year IS NOT NULL
    AND py.ncpdpid IS NOT NULL
    AND py.addresskey IS NOT NULL
    AND loc.geom_4326 IS NOT NULL
),

pharmacy_one_per_ncpdp_year AS (
  SELECT DISTINCT ON (year, ncpdp_id)
    *
  FROM pharmacy_attr_geom
  ORDER BY
    year,
    ncpdp_id,
    closed ASC NULLS FIRST,
    is_retail DESC NULLS LAST,
    addresskey
)

SELECT
  c.year,
  c.ncpdp_id,

  p.addresskey,
  p.npi,
  p.name,
  p.legal_business_name,
  p.store_number,

  p.latitude,
  p.longitude,

  p.physical_location_phone_number,
  p.physical_location_county_parish,
  p.physical_location_msa,
  p.physical_location_pmsa,

  p.dispenser_class_mapped,
  p.primary_provider_type_code,
  p.secondary_provider_type_code,
  p.tertiary_provider_type_code,

  p.is_retail,
  p.newly_open,
  p.closed,

  p.parent_organization_name,
  p.relationship_name,
  p.relationship_type_desc,

  c.new_psa_tracts,
  c.worse_psa_tracts,
  (c.new_psa_tracts > 0) AS is_new_psa_cap,
  (c.worse_psa_tracts > 0) AS is_worse_psa_cap,

  p.geom

FROM cap_summed c
JOIN pharmacy_one_per_ncpdp_year p
  ON p.year = c.year
 AND p.ncpdp_id = c.ncpdp_id;
")

exec("
CREATE UNIQUE INDEX cap_pharmacy_points_uidx
ON app.cap_pharmacy_points (year, ncpdp_id);
")

exec("
CREATE INDEX cap_pharmacy_points_year_idx
ON app.cap_pharmacy_points (year);
")

exec("
CREATE INDEX cap_pharmacy_points_geom_gix
ON app.cap_pharmacy_points
USING gist (geom);
")

exec("ANALYZE app.cap_pharmacy_points;")

# ---------------------------------------------------------------------
# 5. Quick checks
# ---------------------------------------------------------------------

checks <- DBI::dbGetQuery(con, "
SELECT 'app.tract20_geom' AS object_name, COUNT(*)::bigint AS n_rows
FROM app.tract20_geom

UNION ALL

SELECT 'app.tract20_psa_year' AS object_name, COUNT(*)::bigint AS n_rows
FROM app.tract20_psa_year

UNION ALL

SELECT 'app.cap_affected_tracts' AS object_name, COUNT(*)::bigint AS n_rows
FROM app.cap_affected_tracts

UNION ALL

SELECT 'app.cap_pharmacy_points' AS object_name, COUNT(*)::bigint AS n_rows
FROM app.cap_pharmacy_points

ORDER BY object_name;
")

print(checks)

year_checks <- DBI::dbGetQuery(con, "
SELECT
  year,
  COUNT(*)::bigint AS cap_pharmacy_points,
  SUM(new_psa_tracts)::bigint AS new_psa_tract_links,
  SUM(worse_psa_tracts)::bigint AS worse_psa_tract_links
FROM app.cap_pharmacy_points
GROUP BY year
ORDER BY year;
")

print(year_checks)

# ---------------------------------------------------------------------
# 6. MVP query examples for 2024
# ---------------------------------------------------------------------

tract_query_2024 <- "
SELECT
  g.tract_geoid,
  p.year,
  p.pw_pharshort,
  p.total_psa,
  p.pop_in_pharshort,
  p.pharmdist_popweight,
  p.tract_name,
  p.total_pop,
  p.race_eth_majority,
  p.low_income_tract,
  p.hh_vehicle_pct,
  p.dev_class,
  g.geom
FROM app.tract20_geom g
JOIN app.tract20_psa_year p
  ON p.tract_geoid = g.tract_geoid
WHERE p.year = 2024
  AND g.geom && ST_MakeEnvelope(-125, 24, -66, 50, 4326);
"

cap_points_query_2024 <- "
SELECT
  year,
  ncpdp_id,
  addresskey,
  name,
  legal_business_name,
  store_number,
  physical_location_county_parish,
  new_psa_tracts,
  worse_psa_tracts,
  is_new_psa_cap,
  is_worse_psa_cap,
  geom
FROM app.cap_pharmacy_points
WHERE year = 2024
  AND geom && ST_MakeEnvelope(-125, 24, -66, 50, 4326);
"

cat('\nExample tract query for app:\n')
cat(tract_query_2024)

cat('\n\nExample CAP pharmacy query for app:\n')
cat(cap_points_query_2024)

cat('\n\nDone.\n')

DBI::dbGetQuery(con, "
WITH mapped_links AS (
  SELECT
    a.year,
    a.ncpdp_id,
    a.effect_type,
    a.tract_geoid
  FROM app.cap_affected_tracts a
  JOIN app.cap_pharmacy_points p
    ON p.year = a.year
   AND p.ncpdp_id = a.ncpdp_id
)

SELECT
  a.year,
  a.effect_type,
  COUNT(*)::bigint AS affected_tract_links,
  COUNT(m.*)::bigint AS mapped_affected_tract_links,
  COUNT(*) - COUNT(m.*) AS missing_from_cap_points
FROM app.cap_affected_tracts a
LEFT JOIN mapped_links m
  ON m.year = a.year
 AND m.ncpdp_id = a.ncpdp_id
 AND m.effect_type = a.effect_type
 AND m.tract_geoid = a.tract_geoid
GROUP BY a.year, a.effect_type
ORDER BY a.year, a.effect_type;
")


# Wide tract map materialized view ####

# ---------------------------------------------------------------------
# app.tract20_psa_map_wide
#
# One-row-per-tract display table for the Shiny app.
# Geometry is stored once per tract.
# Year-specific PSA outcomes are stored as columns.
#
# This replaces app.tract20_psa_map_2024.
# ---------------------------------------------------------------------

years <- 2010:2024

psa_wide_cols <- unlist(
  lapply(years, function(y) {
    c(
      glue::glue("
        COALESCE(
          MAX(
            CASE
              WHEN p.year = {y} THEN
                CASE
                  WHEN p.pw_pharshort = 1 THEN 'Shortage'
                  WHEN p.pw_pharshort = 0 THEN 'Not shortage'
                  ELSE 'No data'
                END
            END
          ),
          'No data'
        ) AS psa_status_{y}
      "),
      
      glue::glue("
        MAX(
          CASE WHEN p.year = {y} THEN p.pw_pharshort END
        ) AS pw_pharshort_{y}
      "),
      
      glue::glue("
        MAX(
          CASE WHEN p.year = {y} THEN p.total_psa END
        ) AS total_psa_{y}
      "),
      
      glue::glue("
        MAX(
          CASE WHEN p.year = {y} THEN p.pop_in_pharshort END
        ) AS pop_in_pharshort_{y}
      "),
      
      glue::glue("
        MAX(
          CASE WHEN p.year = {y} THEN p.pharmdist_popweight END
        ) AS pharmdist_popweight_{y}
      ")
    )
  })
)

psa_wide_cols_sql <- paste(psa_wide_cols, collapse = ",\n")

psa_final_cols <- unlist(
  lapply(years, function(y) {
    c(
      glue::glue("COALESCE(p.psa_status_{y}, 'No data') AS psa_status_{y}"),
      glue::glue("p.pw_pharshort_{y}"),
      glue::glue("p.total_psa_{y}"),
      glue::glue("p.pop_in_pharshort_{y}"),
      glue::glue("p.pharmdist_popweight_{y}")
    )
  })
)

psa_final_cols_sql <- paste(psa_final_cols, collapse = ",\n  ")

exec("DROP MATERIALIZED VIEW IF EXISTS app.tract20_psa_map_wide CASCADE;")

exec(glue::glue("
CREATE MATERIALIZED VIEW app.tract20_psa_map_wide AS
WITH p_wide AS (
  SELECT
    p.tract_geoid,

    {psa_wide_cols_sql}

  FROM app.tract20_psa_year p
  GROUP BY p.tract_geoid
)

SELECT
  g.tract_geoid,

  a.\"NAME\" AS tract_name,
  a.\"total_estimate\" AS total_pop,
  a.\"raceEth_majority\" AS race_eth_majority,
  a.\"raceEth_majority_3\" AS race_eth_majority_3,
  a.\"majorityStrength\" AS majority_strength,
  a.\"lowIncome_tract\" AS low_income_tract,
  a.\"hhVehicle_pct\" AS hh_vehicle_pct,
  a.\"dev_class\" AS dev_class,
  a.\"medicaid_percent\" AS medicaid_percent,
  a.\"insNone_prop\" AS ins_none_prop,
  a.\"area_sqmi\" AS area_sqmi,
  a.\"popDens_sqmi\" AS popdens_sqmi,

  {psa_final_cols_sql},

  ST_AsEWKB(g.geom) AS geom_wkb,
  g.geom

FROM app.tract20_geom g
LEFT JOIN admin.tract_attributes_acs5_18to22 a
  ON a.\"GEOID\"::text = g.tract_geoid
LEFT JOIN p_wide p
  ON p.tract_geoid = g.tract_geoid;
"))

exec("
CREATE UNIQUE INDEX tract20_psa_map_wide_uidx
ON app.tract20_psa_map_wide (tract_geoid);
")

exec("
CREATE INDEX tract20_psa_map_wide_geom_gix
ON app.tract20_psa_map_wide
USING gist (geom);
")

exec("ANALYZE app.tract20_psa_map_wide;")


# Quick checks ####

tract_map_check_2024 <- DBI::dbGetQuery(con, "
SELECT
  psa_status_2024 AS psa_status,
  COUNT(*)::bigint AS n_tracts
FROM app.tract20_psa_map_wide
GROUP BY psa_status_2024
ORDER BY psa_status_2024;
")

print(tract_map_check_2024)

tract_map_check_all_years_sql <- paste(
  vapply(
    years,
    function(y) {
      glue::glue("
        SELECT
          {y}::integer AS year,
          psa_status_{y} AS psa_status,
          COUNT(*)::bigint AS n_tracts
        FROM app.tract20_psa_map_wide
        GROUP BY psa_status_{y}
      ")
    },
    character(1)
  ),
  collapse = "\nUNION ALL\n"
)

tract_map_check_all_years <- DBI::dbGetQuery(
  con,
  glue::glue("
    {tract_map_check_all_years_sql}
    ORDER BY year, psa_status;
  ")
)

print(tract_map_check_all_years)
