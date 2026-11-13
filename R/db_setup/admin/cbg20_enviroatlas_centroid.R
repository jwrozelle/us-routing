
# Build 2020 EnviroAtlas population-weighted CBG centroids ####
#
# PURPOSE
# -------
# Calculate population-weighted centroids for all 2020
# Census block groups using the 2020 EnviroAtlas
# dasymetric population rasters.
#
# INPUT
# -----
# raw.cbg_2020_tl
#
# RASTERS
# -------
# CONUS: 2020_Dasymetric_Population_CONUS_V1_1
# Alaska: Dasymetric_Population_AK_2020_V1
# Hawaii: Dasymetric_Population_HI_2020_V1
#
# OUTPUT
# ------
# admin.cbg_2020_enviroatlas_centroids
#
#   cbg_geoid20
#   centroid_lon
#   centroid_lat
#   pw_pop_sum
#   pw_n_cells
#   pw_used_fallback
#   geom
#
# Calculation is performed state by state.
# State uploads are transactional and resumable.
# The final table is published atomically.


## Load Environment ####

library(terra)
library(sf)
library(data.table)
library(DBI)
library(RPostgres)

source(file.path("R", "functions", "db_functions.R"))


## Settings ####

scratch_dir <- Sys.getenv("SCRATCH_DIR")

enviroatlas_dir <- file.path(
  scratch_dir,
  "Data", "Geo", "USA", "enviroatlas"
)

# TRUE: restart centroid construction from scratch.
# FALSE: resume unfinished state batches.
rebuild <- FALSE

# NULL = all states.
# Example: c("11") to test Washington, DC.
states_to_run <- NULL


## Population raster paths ####

pop_conus_file <- file.path(
  enviroatlas_dir,
  "2020_Dasymetric_Population_CONUS_V1_1",
  "2020_Dasymetric_Population_CONUS_V1_1.tif"
)

pop_ak_file <- file.path(
  enviroatlas_dir,
  "Dasymetric_Population_AK_2020_V1.tif"
)

pop_hi_file <- file.path(
  enviroatlas_dir,
  "Dasymetric_Population_HI_2020_V1.tif"
)


## Connect to database ####

tunnel_pid <- start_ssh_tunnel()
con <- set_conn("pharmacy")


## Identify states ####

all_states <- DBI::dbGetQuery(
  con,
  "
  SELECT DISTINCT statefp
  FROM raw.cbg_2020_tl
  ORDER BY statefp;
  "
)$statefp

states <- if (is.null(states_to_run)) {
  all_states
} else {
  intersect(all_states, states_to_run)
}

if (length(states) == 0L) {
  stop("No matching states found.")
}


## Initialize staging tables ####

DBI::dbExecute(
  con,
  "CREATE SCHEMA IF NOT EXISTS admin;"
)

final_exists <- DBI::dbExistsTable(
  con,
  DBI::Id(
    schema = "admin",
    table = "cbg_2020_enviroatlas_centroids"
  )
)

build_exists <- DBI::dbExistsTable(
  con,
  DBI::Id(
    schema = "admin",
    table = "cbg_2020_enviroatlas_centroids_build"
  )
)

if (final_exists && !build_exists && !rebuild) {
  stop(
    "Final CBG centroid table already exists. ",
    "Set rebuild = TRUE to regenerate."
  )
}

DBI::dbWithTransaction(
  con,
  {

    ### Delete incomplete staging when restarting ####

    if (rebuild) {

      DBI::dbExecute(
        con,
        "
        DROP TABLE IF EXISTS
        admin.cbg_2020_enviroatlas_centroids_build;
        "
      )

      DBI::dbExecute(
        con,
        "
        DROP TABLE IF EXISTS
        admin.cbg_2020_enviroatlas_progress;
        "
      )
    }


    ### Create staging table ####

    DBI::dbExecute(
      con,
      "
      CREATE TABLE IF NOT EXISTS
      admin.cbg_2020_enviroatlas_centroids_build (

        cbg_geoid20 TEXT PRIMARY KEY,

        centroid_lon DOUBLE PRECISION NOT NULL,
        centroid_lat DOUBLE PRECISION NOT NULL,

        pw_pop_sum DOUBLE PRECISION,
        pw_n_cells INTEGER,

        pw_used_fallback BOOLEAN NOT NULL,

        geom geometry(Point, 4269) NOT NULL
      );
      "
    )


    ### Track completed states ####

    DBI::dbExecute(
      con,
      "
      CREATE TABLE IF NOT EXISTS
      admin.cbg_2020_enviroatlas_progress (

        statefp TEXT PRIMARY KEY,
        n_cbg INTEGER NOT NULL,
        completed_at TIMESTAMPTZ NOT NULL DEFAULT NOW()
      );
      "
    )
  }
)


## Identify pending states ####

completed_states <- DBI::dbGetQuery(
  con,
  "
  SELECT statefp
  FROM admin.cbg_2020_enviroatlas_progress;
  "
)$statefp

states_pending <- setdiff(
  states,
  completed_states
)

message("States selected: ", length(states))
message("States remaining: ", length(states_pending))


## Calculate weighted centroids ####

for (statefp in states_pending) {

  message("\nProcessing state FIPS ", statefp)

  ### Read block-group polygons ####

  state_sql <- as.character(
    DBI::dbQuoteString(con, statefp)
  )

  cbg.sf <- sf::st_read(
    con,
    query = sprintf(
      "
      SELECT cbg_geoid20, geometry
      FROM raw.cbg_2020_tl
      WHERE statefp = %s
      ORDER BY cbg_geoid20;
      ",
      state_sql
    ),
    quiet = TRUE
  )

  if (nrow(cbg.sf) == 0L) {
    stop("No CBGs found for state ", statefp)
  }

  cbg.sf <- sf::st_transform(cbg.sf, 4269)

  cbg.sf$zone_id <- seq_len(nrow(cbg.sf))


  ### Select EnviroAtlas raster ####

  raster_file <- if (statefp == "02") {
    pop_ak_file
  } else if (statefp == "15") {
    pop_hi_file
  } else {
    pop_conus_file
  }

  if (!file.exists(raster_file)) {
    stop("Missing population raster: ", raster_file)
  }

  pop <- terra::rast(raster_file)[[1]]
  names(pop) <- "pop"


  ### Transform polygons to raster CRS ####

  cbg_r.sf <- sf::st_transform(
    cbg.sf,
    terra::crs(pop)
  )

  cbg_vect <- terra::vect(cbg_r.sf)


  ### Crop raster to state extent ####

  pop_crop <- terra::crop(
    pop,
    terra::ext(cbg_vect),
    snap = "out"
  )


  ### Rasterize CBG identifiers ####

  # Each raster cell is assigned the CBG containing
  # its center, consistent with the tract/ZCTA method.

  zone_file <- tempfile(
    pattern = paste0("cbg_zone_", statefp, "_"),
    fileext = ".tif"
  )

  zone <- terra::rasterize(
    x = cbg_vect,
    y = pop_crop,
    field = "zone_id",
    touches = FALSE,
    filename = zone_file,
    overwrite = TRUE,
    wopt = list(datatype = "INT4S")
  )


  ### Calculate population-weighted components ####

  # Keep only positive population cells.

  pop_pos <- terra::ifel(
    pop_crop > 0,
    pop_crop,
    NA
  )

  # Coordinates of raster cell centers in raster CRS.

  x_coord <- terra::init(pop_crop, "x")
  y_coord <- terra::init(pop_crop, "y")

  vals <- c(
    pop_pos,
    pop_pos * x_coord,
    pop_pos * y_coord,
    terra::ifel(pop_crop > 0, 1, NA)
  )

  names(vals) <- c(
    "pw_pop_sum",
    "pw_x_sum",
    "pw_y_sum",
    "pw_n_cells"
  )


  ### Zonal sums by CBG ####

  zsum <- data.table::as.data.table(
    terra::zonal(
      x = vals,
      z = zone,
      fun = "sum",
      na.rm = TRUE
    )
  )

  if (nrow(zsum) > 0L) {

    data.table::setnames(
      zsum,
      names(zsum),
      c(
        "zone_id",
        "pw_pop_sum",
        "pw_x_sum",
        "pw_y_sum",
        "pw_n_cells"
      )
    )

    
    ## Validate and filter raster zones ####

    # Zone 0 is the unassigned raster background.
    # Valid CBG zones are numbered 1 through nrow(cbg.sf).

    n_background <- sum(
      is.na(zsum$zone_id) | zsum$zone_id == 0
    )

    if (n_background > 0L) {
      message(
        "Excluding ", n_background,
        " unassigned raster zone(s)."
      )
    }

    # Only unexpected nonzero identifiers should cause an error.
    unexpected_zones <- zsum[
      !is.na(zone_id) &
        zone_id != 0 &
        !(zone_id %in% cbg.sf$zone_id)
    ]

    if (nrow(unexpected_zones) > 0L) {
      print(unexpected_zones)
      stop("Zonal results contain unrecognized CBG zone IDs.")
    }

    # Retain only valid CBG zones with positive population.
    zsum <- zsum[
      zone_id %in% cbg.sf$zone_id &
        is.finite(pw_pop_sum) &
        pw_pop_sum > 0
    ]

  }


  ### Prepare one output row per CBG ####

  out.dt <- data.table::data.table(
    cbg_geoid20 = as.character(cbg.sf$cbg_geoid20),
    centroid_lon = NA_real_,
    centroid_lat = NA_real_,
    pw_pop_sum = NA_real_,
    pw_n_cells = NA_integer_,
    pw_used_fallback = FALSE
  )


  ### Calculate weighted coordinates ####

  if (nrow(zsum) > 0L) {

    zsum[
      ,
      `:=`(
        pw_x = pw_x_sum / pw_pop_sum,
        pw_y = pw_y_sum / pw_pop_sum
      )
    ]

    pw_pts.sf <- sf::st_as_sf(
      as.data.frame(zsum),
      coords = c("pw_x", "pw_y"),
      crs = sf::st_crs(terra::crs(pop))
    )

    pw_pts.sf <- sf::st_transform(
      pw_pts.sf,
      4269
    )

    pw_xy <- sf::st_coordinates(pw_pts.sf)

    idx <- match(
      zsum$zone_id,
      cbg.sf$zone_id
    )

    if (anyNA(idx)) {
      stop("Some weighted centroids could not be matched to CBGs.")
    }

    out.dt$centroid_lon[idx] <- pw_xy[, 1]
    out.dt$centroid_lat[idx] <- pw_xy[, 2]

    out.dt$pw_pop_sum[idx] <- zsum$pw_pop_sum
    out.dt$pw_n_cells[idx] <- as.integer(
      zsum$pw_n_cells
    )
  }


  ## Fallback for missing population-weighted points ####

  has_pw <- is.finite(out.dt$centroid_lon) &
    is.finite(out.dt$centroid_lat) &
    !is.na(out.dt$pw_pop_sum) &
    out.dt$pw_pop_sum > 0

  fallback_idx <- which(!has_pw)

  if (length(fallback_idx) > 0L) {

    # Calculate an interior point in projected coordinates.

    fallback.sf <- sf::st_transform(
      cbg.sf[fallback_idx, ],
      5070
    )

    fallback.sf <- sf::st_point_on_surface(
      fallback.sf
    )

    fallback.sf <- sf::st_transform(
      fallback.sf,
      4269
    )

    fallback_xy <- sf::st_coordinates(
      fallback.sf
    )

    out.dt$centroid_lon[fallback_idx] <- fallback_xy[, 1]
    out.dt$centroid_lat[fallback_idx] <- fallback_xy[, 2]
  }

  out.dt$pw_used_fallback <- !has_pw


  ## Validate state output ####

  if (
    anyNA(out.dt$cbg_geoid20) ||
    anyNA(out.dt$centroid_lon) ||
    anyNA(out.dt$centroid_lat) ||
    anyDuplicated(out.dt$cbg_geoid20) ||
    any(abs(out.dt$centroid_lat) > 90) ||
    any(abs(out.dt$centroid_lon) > 180)
  ) {
    stop("Invalid centroid output for state ", statefp)
  }


  ## Upload state transactionally ####

  # Use a temporary table for bulk transfer.
  # Both the insert and checkpoint are committed together.

  n_inserted <- DBI::dbWithTransaction(
    con,
    {

      DBI::dbWriteTable(
        con,
        name = "tmp_cbg_centroids_import",
        value = as.data.frame(out.dt),
        temporary = TRUE,
        overwrite = TRUE,
        row.names = FALSE
      )

      rows <- DBI::dbExecute(
        con,
        "
        INSERT INTO admin.cbg_2020_enviroatlas_centroids_build (
          cbg_geoid20,
          centroid_lon,
          centroid_lat,
          pw_pop_sum,
          pw_n_cells,
          pw_used_fallback,
          geom
        )

        SELECT
          cbg_geoid20,
          centroid_lon,
          centroid_lat,
          pw_pop_sum,
          pw_n_cells,
          pw_used_fallback,

          ST_SetSRID(
            ST_MakePoint(centroid_lon, centroid_lat),
            4269
          )::geometry(Point, 4269)

        FROM pg_temp.tmp_cbg_centroids_import;
        "
      )

      if (rows != nrow(out.dt)) {
        stop("State upload row count mismatch.")
      }

      DBI::dbExecute(
        con,
        sprintf(
          "
          INSERT INTO admin.cbg_2020_enviroatlas_progress
            (statefp, n_cbg)
          VALUES (%s, %d);
          ",
          state_sql,
          rows
        )
      )

      rows
    }
  )

  message(
    "  Uploaded ",
    format(n_inserted, big.mark = ","),
    " CBG centroids."
  )

  message(
    "  Fallback points: ",
    length(fallback_idx)
  )

  rm(
    cbg.sf, cbg_r.sf, cbg_vect,
    pop, pop_crop, zone, pop_pos,
    x_coord, y_coord, vals,
    zsum, out.dt
  )

  gc(verbose = FALSE)
  unlink(zone_file)
}


## Validate national completeness ####

completed_states <- DBI::dbGetQuery(
  con,
  "
  SELECT statefp
  FROM admin.cbg_2020_enviroatlas_progress;
  "
)$statefp

missing_states <- setdiff(
  all_states,
  completed_states
)

if (length(missing_states) > 0L) {

  message(
    "\nStaging is incomplete. Remaining states: ",
    paste(missing_states, collapse = ", ")
  )

} else {

  ### Compare source and staging counts ####

  source_count <- DBI::dbGetQuery(
    con,
    "
    SELECT COUNT(*) AS n
    FROM raw.cbg_2020_tl;
    "
  )$n[[1]]

  staged_count <- DBI::dbGetQuery(
    con,
    "
    SELECT COUNT(*) AS n
    FROM admin.cbg_2020_enviroatlas_centroids_build;
    "
  )$n[[1]]

  if (source_count != staged_count) {
    stop("National source/staging row counts differ.")
  }


  ## Publish completed centroid table ####

  DBI::dbWithTransaction(
    con,
    {

      ### Replace final table atomically ####

      # Do not use CASCADE.

      DBI::dbExecute(
        con,
        "
        DROP TABLE IF EXISTS
        admin.cbg_2020_enviroatlas_centroids;
        "
      )

      DBI::dbExecute(
        con,
        "
        ALTER TABLE
        admin.cbg_2020_enviroatlas_centroids_build
        RENAME TO cbg_2020_enviroatlas_centroids;
        "
      )


      ### Add spatial index ####

      DBI::dbExecute(
        con,
        "
        CREATE INDEX cbg_2020_enviroatlas_centroids_geom_gix
        ON admin.cbg_2020_enviroatlas_centroids
        USING GIST (geom);
        "
      )


      ### Add foreign key to CBG geography ####

      DBI::dbExecute(
        con,
        "
        ALTER TABLE admin.cbg_2020_enviroatlas_centroids
        ADD CONSTRAINT cbg_2020_enviroatlas_centroids_fk
        FOREIGN KEY (cbg_geoid20)
        REFERENCES raw.cbg_2020_tl (cbg_geoid20);
        "
      )


      ### Add metadata ####

      DBI::dbExecute(
        con,
        "
        COMMENT ON TABLE admin.cbg_2020_enviroatlas_centroids IS
        '2020 Census block-group population-weighted
        centroids calculated using 2020 EnviroAtlas
        dasymetric population rasters. CBG boundaries
        follow 2020 TIGER/Line geography. Coordinates
        use NAD83 EPSG:4269. The fallback flag identifies
        CBGs without usable positive-population cells.';
        "
      )


      ### Remove completed processing checkpoints ####

      DBI::dbExecute(
        con,
        "
        DROP TABLE admin.cbg_2020_enviroatlas_progress;
        "
      )
    }
  )


  ## Update statistics ####

  DBI::dbExecute(
    con,
    "
    ANALYZE admin.cbg_2020_enviroatlas_centroids;
    "
  )


  ## Summary ####

  summary.df <- DBI::dbGetQuery(
    con,
    "
    SELECT
      COUNT(*) AS n_cbg,
      COUNT(*) FILTER (
        WHERE pw_used_fallback
      ) AS n_fallback,
      COUNT(*) FILTER (
        WHERE NOT pw_used_fallback
      ) AS n_population_weighted
    FROM admin.cbg_2020_enviroatlas_centroids;
    "
  )

  print(summary.df)

  message(
    "\nCreated admin.cbg_2020_enviroatlas_centroids"
  )
}


## Close database connection ####

DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)
