
# Load 2020 Census block-group geography ####
#
# SOURCE
# ------
# 2020 Census TIGER/Line block-group boundaries.
# Full-resolution geography, 50 states + DC.
#
# OUTPUT
# ------
# raw.cbg_2020_tl
#
# One row per 2020 Census block group.
# GEOID is stored as 12-character text.
#
# Uploads into a staging table, validates the complete
# dataset, then atomically replaces the final table.


## Load Environment ####

library(sf)
library(tigris)
library(janitor)
library(DBI)
library(RPostgres)

source(file.path("R", "functions", "db_functions.R"))

options(tigris_use_cache = TRUE)


## Settings ####

states <- c(state.abb, "DC")


## Connect to database ####

tunnel_pid <- start_ssh_tunnel()
con <- set_conn("pharmacy")


## Initialize staging table ####

DBI::dbExecute(
  con,
  "CREATE SCHEMA IF NOT EXISTS raw;"
)

# Do not remove the existing published table
# until the new dataset has been completely loaded.

DBI::dbExecute(
  con,
  "DROP TABLE IF EXISTS raw.cbg_2020_tl_build;"
)


## Download and upload block groups ####

expected_rows <- 0L

for (i in seq_along(states)) {

  state_i <- states[i]

  message(
    "\nLoading ", state_i,
    " (", i, "/", length(states), ")"
  )

  ### Retrieve 2020 TIGER/Line ####

  cbg.sf <- tigris::block_groups(
    state = state_i,
    year = 2020,
    cb = FALSE,
    class = "sf"
  )

  ### Standardize columns ####

  names(cbg.sf) <- janitor::make_clean_names(
    names(cbg.sf)
  )

  names(cbg.sf)[
    names(cbg.sf) == "geoid"
  ] <- "cbg_geoid20"

  required <- c(
    "cbg_geoid20",
    "statefp",
    "countyfp",
    "tractce",
    "blkgrpce",
    "aland",
    "awater",
    "geometry"
  )

  if (!all(required %in% names(cbg.sf))) {
    stop("Missing required TIGER columns in ", state_i)
  }

  cbg.sf <- cbg.sf[, required]

  cbg.sf$cbg_geoid20 <- as.character(
    cbg.sf$cbg_geoid20
  )

  cbg.sf$statefp <- as.character(cbg.sf$statefp)
  cbg.sf$countyfp <- as.character(cbg.sf$countyfp)
  cbg.sf$tractce <- as.character(cbg.sf$tractce)
  cbg.sf$blkgrpce <- as.character(cbg.sf$blkgrpce)

  cbg.sf$aland <- as.numeric(cbg.sf$aland)
  cbg.sf$awater <- as.numeric(cbg.sf$awater)

  cbg.sf <- sf::st_transform(cbg.sf, 4269)

  cbg.sf <- sf::st_cast(
    cbg.sf,
    "MULTIPOLYGON",
    warn = FALSE
  )

  ### Validate state data ####

  stopifnot(
    nrow(cbg.sf) > 0,
    !anyNA(cbg.sf$cbg_geoid20),
    all(grepl("^[0-9]{12}$", cbg.sf$cbg_geoid20)),
    !anyDuplicated(cbg.sf$cbg_geoid20),
    length(unique(cbg.sf$statefp)) == 1L,
    !any(sf::st_is_empty(cbg.sf))
  )

  expected_rows <- expected_rows + nrow(cbg.sf)

  ### Upload state to staging ####

  sf::st_write(
    obj = cbg.sf,
    dsn = con,
    layer = DBI::Id(
      schema = "raw",
      table = "cbg_2020_tl_build"
    ),
    append = i > 1L,
    quiet = TRUE
  )

  message(
    "  Uploaded ",
    format(nrow(cbg.sf), big.mark = ","),
    " block groups."
  )

  rm(cbg.sf)
  gc(verbose = FALSE)
}


## Validate complete staging table ####

check.df <- DBI::dbGetQuery(
  con,
  "
  SELECT
    COUNT(*) AS n_rows,
    COUNT(DISTINCT cbg_geoid20) AS n_geoids,
    COUNT(DISTINCT statefp) AS n_states
  FROM raw.cbg_2020_tl_build;
  "
)

print(check.df)

if (
  check.df$n_rows != expected_rows ||
  check.df$n_geoids != expected_rows ||
  check.df$n_states != length(states)
) {
  stop("CBG staging validation failed.")
}


## Publish completed geography ####

DBI::dbWithTransaction(
  con,
  {

    ### Replace published table ####

    # No CASCADE: fail rather than remove downstream objects.

    DBI::dbExecute(
      con,
      "DROP TABLE IF EXISTS raw.cbg_2020_tl;"
    )

    DBI::dbExecute(
      con,
      "
      ALTER TABLE raw.cbg_2020_tl_build
      RENAME TO cbg_2020_tl;
      "
    )


    ### Primary key ####

    DBI::dbExecute(
      con,
      "
      ALTER TABLE raw.cbg_2020_tl
      ADD CONSTRAINT cbg_2020_tl_pkey
      PRIMARY KEY (cbg_geoid20);
      "
    )


    ### GEOID validation ####

    DBI::dbExecute(
      con,
      "
      ALTER TABLE raw.cbg_2020_tl
      ADD CONSTRAINT cbg_2020_tl_geoid_chk
      CHECK (cbg_geoid20 ~ '^[0-9]{12}$');
      "
    )


    ### Spatial index ####

    DBI::dbExecute(
      con,
      "
      CREATE INDEX cbg_2020_tl_geom_gix
      ON raw.cbg_2020_tl
      USING GIST (geometry);
      "
    )

    DBI::dbExecute(
      con,
      "
      CREATE INDEX cbg_2020_tl_state_idx
      ON raw.cbg_2020_tl (statefp);
      "
    )


    ### Metadata ####

    DBI::dbExecute(
      con,
      "
      COMMENT ON TABLE raw.cbg_2020_tl IS
      '2020 Census TIGER/Line block-group boundaries,
      full resolution, 50 states and DC.
      Geometry is NAD83 (EPSG:4269).
      GEOID is the 12-character 2020 block-group identifier.';
      "
    )
  }
)


## Update statistics ####

DBI::dbExecute(
  con,
  "ANALYZE raw.cbg_2020_tl;"
)

message(
  "\nCreated raw.cbg_2020_tl with ",
  format(expected_rows, big.mark = ","),
  " block groups."
)


## Close database connection ####

DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)
