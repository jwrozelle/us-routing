library(data.table)
library(dplyr)
library(DBI)
library(RPostgres)
library(keyring)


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

schemas_to_include <- c(
  "admin",
  "analysis",
  "app",
  "public",
  "raw",
  "tiger",
  "topology"
)

schema_sql <- paste(DBI::dbQuoteString(con, schemas_to_include), collapse = ", ")

# ---- 1. Schemas / tables / views / columns ----

column_inventory_sql <- sprintf("
WITH objects AS (
  SELECT
    n.nspname AS schema_name,
    c.relname AS object_name,
    CASE c.relkind
      WHEN 'r' THEN 'table'
      WHEN 'p' THEN 'partitioned_table'
      WHEN 'v' THEN 'view'
      WHEN 'm' THEN 'materialized_view'
      WHEN 'f' THEN 'foreign_table'
      ELSE c.relkind::text
    END AS object_type,
    c.oid AS object_oid
  FROM pg_class c
  JOIN pg_namespace n
    ON n.oid = c.relnamespace
  WHERE n.nspname IN (%s)
    AND c.relkind IN ('r', 'p', 'v', 'm', 'f')
)
SELECT
  o.schema_name,
  o.object_name,
  o.object_type,
  a.attnum AS column_position,
  a.attname AS column_name,
  pg_catalog.format_type(a.atttypid, a.atttypmod) AS data_type,
  a.attnotnull AS not_null,
  pg_get_expr(ad.adbin, ad.adrelid) AS column_default
FROM objects o
JOIN pg_attribute a
  ON a.attrelid = o.object_oid
LEFT JOIN pg_attrdef ad
  ON ad.adrelid = a.attrelid
 AND ad.adnum = a.attnum
WHERE a.attnum > 0
  AND NOT a.attisdropped
ORDER BY
  o.schema_name,
  o.object_name,
  a.attnum;
", schema_sql)

column_inventory <- DBI::dbGetQuery(con, column_inventory_sql)


# ---- 2. Geometry columns ----

geometry_inventory_sql <- sprintf("
SELECT
  f_table_schema AS schema_name,
  f_table_name AS object_name,
  f_geometry_column AS geometry_column,
  coord_dimension,
  srid,
  type AS geometry_type
FROM public.geometry_columns
WHERE f_table_schema IN (%s)
ORDER BY
  f_table_schema,
  f_table_name,
  f_geometry_column;
", schema_sql)

geometry_inventory <- DBI::dbGetQuery(con, geometry_inventory_sql)


# ---- 3. Primary keys and foreign keys ----

key_inventory_sql <- sprintf("
SELECT
  n.nspname AS schema_name,
  c.relname AS object_name,
  con.conname AS constraint_name,
  CASE con.contype
    WHEN 'p' THEN 'primary_key'
    WHEN 'f' THEN 'foreign_key'
    WHEN 'u' THEN 'unique'
    ELSE con.contype::text
  END AS constraint_type,
  pg_get_constraintdef(con.oid) AS constraint_definition
FROM pg_constraint con
JOIN pg_class c
  ON c.oid = con.conrelid
JOIN pg_namespace n
  ON n.oid = c.relnamespace
WHERE n.nspname IN (%s)
  AND con.contype IN ('p', 'f', 'u')
ORDER BY
  n.nspname,
  c.relname,
  constraint_type,
  con.conname;
", schema_sql)

key_inventory <- DBI::dbGetQuery(con, key_inventory_sql)


# ---- 4. Indexes ----

index_inventory_sql <- sprintf("
SELECT
  schemaname AS schema_name,
  tablename AS object_name,
  indexname AS index_name,
  indexdef AS index_definition
FROM pg_indexes
WHERE schemaname IN (%s)
ORDER BY
  schemaname,
  tablename,
  indexname;
", schema_sql)

index_inventory <- DBI::dbGetQuery(con, index_inventory_sql)


# ---- 5. Optional: approximate row counts ----
# These are estimates from PostgreSQL statistics, not exact counts.

row_inventory_sql <- sprintf("
SELECT
  n.nspname AS schema_name,
  c.relname AS object_name,
  CASE c.relkind
    WHEN 'r' THEN 'table'
    WHEN 'p' THEN 'partitioned_table'
    WHEN 'v' THEN 'view'
    WHEN 'm' THEN 'materialized_view'
    WHEN 'f' THEN 'foreign_table'
    ELSE c.relkind::text
  END AS object_type,
  c.reltuples::bigint AS estimated_rows
FROM pg_class c
JOIN pg_namespace n
  ON n.oid = c.relnamespace
WHERE n.nspname IN (%s)
  AND c.relkind IN ('r', 'p', 'v', 'm', 'f')
ORDER BY
  n.nspname,
  c.relname;
", schema_sql)

row_inventory <- DBI::dbGetQuery(con, row_inventory_sql)


# ---- Save outputs ----

out_dir <- file.path(getwd(), "db_inventory")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

data.table::fwrite(column_inventory, file.path(out_dir, "column_inventory.csv"))
data.table::fwrite(geometry_inventory, file.path(out_dir, "geometry_inventory.csv"))
data.table::fwrite(key_inventory, file.path(out_dir, "key_inventory.csv"))
data.table::fwrite(index_inventory, file.path(out_dir, "index_inventory.csv"))
data.table::fwrite(row_inventory, file.path(out_dir, "row_inventory_estimates.csv"))

out_dir


DBI::dbExecute(con, "
  CREATE INDEX IF NOT EXISTS phar_tract20_new_psa_year_ncpdp_idx
  ON analysis.phar_tract20_new_psa (year, ncpdp_id);
")
DBI::dbExecute(con, "
  CREATE INDEX IF NOT EXISTS phar_tract20_worse_psa_year_ncpdp_idx
  ON analysis.phar_tract20_worse_psa (year, ncpdp_id);
")

DBI::dbExecute(con, "
  ANALYZE analysis.phar_tract20_new_psa;
")
DBI::dbExecute(con, "
  ANALYZE analysis.phar_tract20_worse_psa;
")



# diagnostics ####
library(DBI)

# ---------------------------------------------------------------------
# Diagnostic script for CAP pharmacy / affected tract app data model
# ---------------------------------------------------------------------
# Assumes you already have a live DBI connection called `con`.
#
# Outputs:
#   - Printed summaries in console
#   - CSVs written to ./db_diagnostics_cap/
# ---------------------------------------------------------------------

stopifnot(DBI::dbIsValid(con))

out_dir <- file.path(getwd(), "db_diagnostics_cap")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

run_query <- function(name, sql, print_n = 25) {
  cat("\n\n============================================================\n")
  cat(name, "\n")
  cat("============================================================\n")

  x <- DBI::dbGetQuery(con, sql)

  cat("Rows returned:", nrow(x), "\n\n")
  print(utils::head(x, print_n))

  out_file <- file.path(out_dir, paste0(name, ".csv"))
  utils::write.csv(x, out_file, row.names = FALSE, na = "")

  invisible(x)
}

results <- list()

# ---------------------------------------------------------------------
# 1. Basic row counts for the app-relevant source tables
# ---------------------------------------------------------------------

results$row_counts <- run_query(
  "01_row_counts",
  "
  SELECT 'raw.tract_2020_tl' AS object_name, COUNT(*)::bigint AS n_rows
  FROM raw.tract_2020_tl

  UNION ALL

  SELECT 'analysis.tract2020_psa' AS object_name, COUNT(*)::bigint AS n_rows
  FROM analysis.tract2020_psa

  UNION ALL

  SELECT 'admin.tract_attributes_acs5_18to22' AS object_name, COUNT(*)::bigint AS n_rows
  FROM admin.tract_attributes_acs5_18to22

  UNION ALL

  SELECT 'analysis.phar_tract20_new_psa' AS object_name, COUNT(*)::bigint AS n_rows
  FROM analysis.phar_tract20_new_psa

  UNION ALL

  SELECT 'analysis.phar_tract20_worse_psa' AS object_name, COUNT(*)::bigint AS n_rows
  FROM analysis.phar_tract20_worse_psa

  UNION ALL

  SELECT 'analysis.pharmacy_year_locations_4326' AS object_name, COUNT(*)::bigint AS n_rows
  FROM analysis.pharmacy_year_locations_4326

  UNION ALL

  SELECT 'raw.pharmacy_year' AS object_name, COUNT(*)::bigint AS n_rows
  FROM raw.pharmacy_year

  ORDER BY object_name;
  "
)

# ---------------------------------------------------------------------
# 2. Does pharlocid correspond to addresskey?
# ---------------------------------------------------------------------
# This is the big diagnostic.
#
# Interpretation:
#   - matched_on_year_ncpdp:
#       CAP pharmacy can be located using year + ncpdp_id.
#
#   - matched_on_year_ncpdp_pharlocid_addresskey:
#       CAP pharmacy can be located using year + ncpdp_id + pharlocid = addresskey.
#
# If the second value equals cap_ids, we should use the more specific join.
# ---------------------------------------------------------------------

results$cap_location_match_summary <- run_query(
  "02_cap_location_match_summary",
  "
  WITH cap_ids AS (
    SELECT DISTINCT
      year::integer AS year,
      ncpdp_id::text AS ncpdp_id,
      pharlocid::text AS pharlocid
    FROM analysis.phar_tract20_new_psa

    UNION

    SELECT DISTINCT
      year::integer AS year,
      ncpdp_id::text AS ncpdp_id,
      pharlocid::text AS pharlocid
    FROM analysis.phar_tract20_worse_psa
  ),

  pharmacy_locs AS (
    SELECT DISTINCT
      year::integer AS year,
      ncpdpid::text AS ncpdpid,
      addresskey::text AS addresskey
    FROM analysis.pharmacy_year_locations_4326
  )

  SELECT
    COUNT(*)::bigint AS cap_ids,

    COUNT(*) FILTER (
      WHERE EXISTS (
        SELECT 1
        FROM pharmacy_locs p
        WHERE p.year = c.year
          AND p.ncpdpid = c.ncpdp_id
      )
    )::bigint AS matched_on_year_ncpdp,

    COUNT(*) FILTER (
      WHERE EXISTS (
        SELECT 1
        FROM pharmacy_locs p
        WHERE p.year = c.year
          AND p.ncpdpid = c.ncpdp_id
          AND p.addresskey = c.pharlocid
      )
    )::bigint AS matched_on_year_ncpdp_pharlocid_addresskey,

    COUNT(*) FILTER (
      WHERE pharlocid IS NULL
    )::bigint AS cap_ids_with_null_pharlocid

  FROM cap_ids c;
  "
)

# ---------------------------------------------------------------------
# 3. Same match diagnostic by year
# ---------------------------------------------------------------------

results$cap_location_match_by_year <- run_query(
  "03_cap_location_match_by_year",
  "
  WITH cap_ids AS (
    SELECT DISTINCT
      year::integer AS year,
      ncpdp_id::text AS ncpdp_id,
      pharlocid::text AS pharlocid
    FROM analysis.phar_tract20_new_psa

    UNION

    SELECT DISTINCT
      year::integer AS year,
      ncpdp_id::text AS ncpdp_id,
      pharlocid::text AS pharlocid
    FROM analysis.phar_tract20_worse_psa
  ),

  pharmacy_locs AS (
    SELECT DISTINCT
      year::integer AS year,
      ncpdpid::text AS ncpdpid,
      addresskey::text AS addresskey
    FROM analysis.pharmacy_year_locations_4326
  )

  SELECT
    c.year,
    COUNT(*)::bigint AS cap_ids,

    COUNT(*) FILTER (
      WHERE EXISTS (
        SELECT 1
        FROM pharmacy_locs p
        WHERE p.year = c.year
          AND p.ncpdpid = c.ncpdp_id
      )
    )::bigint AS matched_on_year_ncpdp,

    COUNT(*) FILTER (
      WHERE EXISTS (
        SELECT 1
        FROM pharmacy_locs p
        WHERE p.year = c.year
          AND p.ncpdpid = c.ncpdp_id
          AND p.addresskey = c.pharlocid
      )
    )::bigint AS matched_on_year_ncpdp_pharlocid_addresskey

  FROM cap_ids c
  GROUP BY c.year
  ORDER BY c.year;
  "
)

# ---------------------------------------------------------------------
# 4. Are there NCPDP IDs with multiple addresskeys in the same year?
# ---------------------------------------------------------------------
# If this returns many rows, using year + ncpdp_id alone may duplicate CAP
# points or attach a CAP effect to the wrong location.
# ---------------------------------------------------------------------

results$ncpdp_multiple_addresskeys <- run_query(
  "04_ncpdp_multiple_addresskeys",
  "
  SELECT
    year::integer AS year,
    ncpdpid::text AS ncpdpid,
    COUNT(*)::bigint AS n_rows,
    COUNT(DISTINCT addresskey::text)::bigint AS n_addresskeys,
    COUNT(DISTINCT ST_AsText(geom_4326))::bigint AS n_distinct_points
  FROM analysis.pharmacy_year_locations_4326
  GROUP BY year::integer, ncpdpid::text
  HAVING COUNT(DISTINCT addresskey::text) > 1
      OR COUNT(DISTINCT ST_AsText(geom_4326)) > 1
  ORDER BY n_addresskeys DESC, n_distinct_points DESC, year, ncpdpid
  LIMIT 100;
  "
)

# ---------------------------------------------------------------------
# 5. Among CAP pharmacies only, how often would year + ncpdp_id be ambiguous?
# ---------------------------------------------------------------------

results$cap_ncpdp_ambiguous_locations <- run_query(
  "05_cap_ncpdp_ambiguous_locations",
  "
  WITH cap_ids AS (
    SELECT DISTINCT
      year::integer AS year,
      ncpdp_id::text AS ncpdp_id,
      pharlocid::text AS pharlocid
    FROM analysis.phar_tract20_new_psa

    UNION

    SELECT DISTINCT
      year::integer AS year,
      ncpdp_id::text AS ncpdp_id,
      pharlocid::text AS pharlocid
    FROM analysis.phar_tract20_worse_psa
  ),

  cap_year_ncpdp AS (
    SELECT DISTINCT
      year,
      ncpdp_id
    FROM cap_ids
  )

  SELECT
    c.year,
    c.ncpdp_id,
    COUNT(DISTINCT p.addresskey::text)::bigint AS n_addresskeys,
    COUNT(DISTINCT ST_AsText(p.geom_4326))::bigint AS n_distinct_points,
    STRING_AGG(DISTINCT p.addresskey::text, ', ' ORDER BY p.addresskey::text) AS addresskeys
  FROM cap_year_ncpdp c
  JOIN analysis.pharmacy_year_locations_4326 p
    ON p.year::integer = c.year
   AND p.ncpdpid::text = c.ncpdp_id
  GROUP BY c.year, c.ncpdp_id
  HAVING COUNT(DISTINCT p.addresskey::text) > 1
      OR COUNT(DISTINCT ST_AsText(p.geom_4326)) > 1
  ORDER BY n_addresskeys DESC, n_distinct_points DESC, c.year, c.ncpdp_id
  LIMIT 100;
  "
)

# ---------------------------------------------------------------------
# 6. Sample CAP IDs that do NOT match on year + ncpdp_id + pharlocid/addresskey
# ---------------------------------------------------------------------

results$cap_unmatched_on_pharlocid_sample <- run_query(
  "06_cap_unmatched_on_pharlocid_sample",
  "
  WITH cap_ids AS (
    SELECT DISTINCT
      'new_psa'::text AS source,
      year::integer AS year,
      ncpdp_id::text AS ncpdp_id,
      pharlocid::text AS pharlocid
    FROM analysis.phar_tract20_new_psa

    UNION

    SELECT DISTINCT
      'worse_psa'::text AS source,
      year::integer AS year,
      ncpdp_id::text AS ncpdp_id,
      pharlocid::text AS pharlocid
    FROM analysis.phar_tract20_worse_psa
  )

  SELECT
    c.*
  FROM cap_ids c
  WHERE NOT EXISTS (
    SELECT 1
    FROM analysis.pharmacy_year_locations_4326 p
    WHERE p.year::integer = c.year
      AND p.ncpdpid::text = c.ncpdp_id
      AND p.addresskey::text = c.pharlocid
  )
  ORDER BY c.year, c.ncpdp_id, c.pharlocid, c.source
  LIMIT 100;
  "
)

# ---------------------------------------------------------------------
# 7. CAP effect counts by year
# ---------------------------------------------------------------------

results$cap_effect_counts_by_year <- run_query(
  "07_cap_effect_counts_by_year",
  "
  WITH effects AS (
    SELECT
      year::integer AS year,
      ncpdp_id::text AS ncpdp_id,
      pharlocid::text AS pharlocid,
      geoid::text AS tract_geoid,
      'new_psa'::text AS effect_type
    FROM analysis.phar_tract20_new_psa

    UNION ALL

    SELECT
      year::integer AS year,
      ncpdp_id::text AS ncpdp_id,
      pharlocid::text AS pharlocid,
      geoid::text AS tract_geoid,
      'worse_psa'::text AS effect_type
    FROM analysis.phar_tract20_worse_psa
  )

  SELECT
    year,
    effect_type,
    COUNT(*)::bigint AS rows,
    COUNT(DISTINCT ncpdp_id)::bigint AS distinct_ncpdp_ids,
    COUNT(DISTINCT pharlocid)::bigint AS distinct_pharlocids,
    COUNT(DISTINCT tract_geoid)::bigint AS distinct_affected_tracts
  FROM effects
  GROUP BY year, effect_type
  ORDER BY year, effect_type;
  "
)

# ---------------------------------------------------------------------
# 8. CAP effect overlap:
#    same pharmacy/year/tract appearing as both new_psa and worse_psa
# ---------------------------------------------------------------------

results$cap_new_worse_overlap <- run_query(
  "08_cap_new_worse_overlap",
  "
  WITH new_psa AS (
    SELECT DISTINCT
      year::integer AS year,
      ncpdp_id::text AS ncpdp_id,
      pharlocid::text AS pharlocid,
      geoid::text AS tract_geoid
    FROM analysis.phar_tract20_new_psa
  ),

  worse_psa AS (
    SELECT DISTINCT
      year::integer AS year,
      ncpdp_id::text AS ncpdp_id,
      pharlocid::text AS pharlocid,
      geoid::text AS tract_geoid
    FROM analysis.phar_tract20_worse_psa
  )

  SELECT
    COUNT(*)::bigint AS overlapping_pharmacy_year_tract_rows
  FROM new_psa n
  JOIN worse_psa w
    ON w.year = n.year
   AND w.ncpdp_id = n.ncpdp_id
   AND w.pharlocid = n.pharlocid
   AND w.tract_geoid = n.tract_geoid;
  "
)

# ---------------------------------------------------------------------
# 9. Geometry sanity checks
# ---------------------------------------------------------------------

results$geometry_sanity <- run_query(
  "09_geometry_sanity",
  "
  SELECT
    'raw.tract_2020_tl' AS object_name,
    COUNT(*)::bigint AS n_rows,
    COUNT(*) FILTER (WHERE geometry IS NULL)::bigint AS null_geom,
    COUNT(*) FILTER (WHERE NOT ST_IsValid(geometry))::bigint AS invalid_geom,
    MIN(ST_SRID(geometry)) AS min_srid,
    MAX(ST_SRID(geometry)) AS max_srid,
    STRING_AGG(DISTINCT GeometryType(geometry), ', ' ORDER BY GeometryType(geometry)) AS geometry_types
  FROM raw.tract_2020_tl

  UNION ALL

  SELECT
    'analysis.pharmacy_year_locations_4326' AS object_name,
    COUNT(*)::bigint AS n_rows,
    COUNT(*) FILTER (WHERE geom_4326 IS NULL)::bigint AS null_geom,
    COUNT(*) FILTER (WHERE geom_4326 IS NOT NULL AND NOT ST_IsValid(geom_4326))::bigint AS invalid_geom,
    MIN(ST_SRID(geom_4326)) AS min_srid,
    MAX(ST_SRID(geom_4326)) AS max_srid,
    STRING_AGG(DISTINCT GeometryType(geom_4326), ', ' ORDER BY GeometryType(geom_4326)) AS geometry_types
  FROM analysis.pharmacy_year_locations_4326;
  "
)

# ---------------------------------------------------------------------
# 10. Tract PSA year coverage
# ---------------------------------------------------------------------

results$tract_psa_year_coverage <- run_query(
  "10_tract_psa_year_coverage",
  "
  SELECT
    year::integer AS year,
    COUNT(*)::bigint AS rows,
    COUNT(DISTINCT geoid)::bigint AS distinct_tracts,
    COUNT(*) FILTER (WHERE pw_pharShort IS TRUE)::bigint AS psa_tract_rows,
    COUNT(*) FILTER (WHERE totalPSA IS TRUE)::bigint AS total_psa_tract_rows
  FROM analysis.tract2020_psa
  GROUP BY year::integer
  ORDER BY year;
  "
)

# ---------------------------------------------------------------------
# 11. Candidate app join size:
#     CAP points if joined on year + ncpdp_id only
# ---------------------------------------------------------------------

results$cap_points_join_year_ncpdp <- run_query(
  "11_cap_points_join_year_ncpdp",
  "
  WITH cap_ids AS (
    SELECT DISTINCT
      year::integer AS year,
      ncpdp_id::text AS ncpdp_id
    FROM analysis.phar_tract20_new_psa

    UNION

    SELECT DISTINCT
      year::integer AS year,
      ncpdp_id::text AS ncpdp_id
    FROM analysis.phar_tract20_worse_psa
  )

  SELECT
    COUNT(*)::bigint AS cap_year_ncpdp_ids,
    COUNT(p.*)::bigint AS rows_after_join_to_locations,
    COUNT(DISTINCT c.year::text || '|' || c.ncpdp_id)::bigint AS distinct_cap_year_ncpdp_ids,
    COUNT(DISTINCT p.year::text || '|' || p.ncpdpid::text || '|' || p.addresskey::text)::bigint AS distinct_joined_location_ids
  FROM cap_ids c
  LEFT JOIN analysis.pharmacy_year_locations_4326 p
    ON p.year::integer = c.year
   AND p.ncpdpid::text = c.ncpdp_id;
  "
)

# ---------------------------------------------------------------------
# 12. Candidate app join size:
#     CAP points if joined on year + ncpdp_id + pharlocid/addresskey
# ---------------------------------------------------------------------

results$cap_points_join_year_ncpdp_pharlocid <- run_query(
  "12_cap_points_join_year_ncpdp_pharlocid",
  "
  WITH cap_ids AS (
    SELECT DISTINCT
      year::integer AS year,
      ncpdp_id::text AS ncpdp_id,
      pharlocid::text AS pharlocid
    FROM analysis.phar_tract20_new_psa

    UNION

    SELECT DISTINCT
      year::integer AS year,
      ncpdp_id::text AS ncpdp_id,
      pharlocid::text AS pharlocid
    FROM analysis.phar_tract20_worse_psa
  )

  SELECT
    COUNT(*)::bigint AS cap_year_ncpdp_pharlocid_ids,
    COUNT(p.*)::bigint AS rows_after_join_to_locations,
    COUNT(DISTINCT c.year::text || '|' || c.ncpdp_id || '|' || COALESCE(c.pharlocid, 'NULL'))::bigint AS distinct_cap_location_ids,
    COUNT(DISTINCT p.year::text || '|' || p.ncpdpid::text || '|' || p.addresskey::text)::bigint AS distinct_joined_location_ids
  FROM cap_ids c
  LEFT JOIN analysis.pharmacy_year_locations_4326 p
    ON p.year::integer = c.year
   AND p.ncpdpid::text = c.ncpdp_id
   AND p.addresskey::text = c.pharlocid;
  "
)

cat("\n\nDone.\n")
cat("CSV outputs written to:\n")
cat(out_dir, "\n")


