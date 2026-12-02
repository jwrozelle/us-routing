# Pharmacy shortage tracts and critical access pharmacies ####
#
# PURPOSE
# -------
# For every year in the NCPDP extract, flag tracts that have
# zero or one retail pharmacy within a distance set by the tract's
# urbanicity, and identify critical access pharmacies (CAPs).
#
# Inputs are downloaded once and every calculation is done in R.
# Only the final output table is written back to the database.
#
# Pharmacies each year: NCPDP IDs present in that data_year with
# type_primary_retail_ihs_halfyears = TRUE
# (stage.ncpdp_retail_pharmacy_year). Every NCPDP ID counts as
# one pharmacy, including IDs that share an address key.
#
# DEFINITIONS
# -----------
# Urbanicity: analysis.tract20_urbanicity.urbanicity_dens_ruca_gd24_3cat
#
#                      urban    suburban   rural
#   threshold          1 mi     2 mi       10 mi
#   isolation          0.5 mi   1 mi       5 mi
#
# Tract type (geodesic distance from the EnviroAtlas centroid):
#   '0'  shortage:   no pharmacy within the threshold
#   '1'  vulnerable: exactly one pharmacy within the threshold
#
# The pharmacy reported for a tract is its nearest pharmacy. For
# a vulnerable tract, this is the only pharmacy within the
# threshold.
#
# A pharmacy is a CAP if either:
#   a. it is the only pharmacy within the threshold of a tract
#      (tract_type '1'), or
#   b. it is the nearest pharmacy to a shortage tract
#      (tract_type '0') and no other pharmacy is within the
#      isolation distance of that pharmacy.
#
# Tracts with no population or no urbanicity category are skipped.
#
# HOW DISTANCES ARE FOUND
# -----------------------
# Pairs are filtered while downloading, to keep them small:
#
#   Tract -> pharmacy pairs: only retail address keys within each
#   tract's threshold. The source table is complete within 20
#   miles, so the threshold counts are exact.
#
#   Pharmacy -> pharmacy pairs: only pairs within the largest
#   isolation distance (5 miles). Every address key's list is
#   complete within at least 20 miles, so these are exact. Each
#   pair is stored once, so both directions are added in R.
#
# Nearest pharmacies beyond those distances (a shortage tract's
# nearest pharmacy, or a pharmacy's next-nearest pharmacy when
# none is within 5 miles) are calculated directly: the 26 closest
# candidates by great-circle distance (dbscan::kNN), then the
# exact WGS84 geodesic minimum among them (geodist).
#
# Ties are broken by the lower ncpdp_provider_id.
#
# INPUTS
# ------
# stage.ncpdp_retail_pharmacy_year
# stage.ncpdp_locations
# analysis.tract20_urbanicity
# analysis.tract20_ncpdp_geodesic_pairs
# analysis.ncpdp_retail_address_key_geodesic_pairs
# admin.tract_attributes_acs5_18to22
# admin.tract_2020_enviroatlas_centroids
#
# OUTPUT
# ------
# analysis.tract20_cap_shortage
#
#   data_year                        PK
#   tract_geoid20                    PK, FK ref.tract_geoid20
#   ncpdp_provider_id                nearest pharmacy to the tract
#   distance_geodesic_m              tract centroid to that pharmacy
#   next_ncpdp_provider_id           nearest other pharmacy to it
#   tract_type                       '0' shortage, '1' vulnerable
#   urbanicity_dens_ruca_gd24_3cat
#   is_cap                           pharmacy is a CAP for this tract
#
# The write is transactional.


## Libraries ####

library(DBI)
library(RPostgres)
library(data.table)
library(dbscan)
library(geodist)

source(file.path("R", "functions", "db_functions.R"))


## Settings ####

meters_per_mile <- 1609.344

threshold_miles <- c(urban = 1, suburban = 2, rural = 10)
isolation_miles <- c(urban = 0.5, suburban = 1, rural = 5)

threshold_m_by_urbanicity <- threshold_miles * meters_per_mile
isolation_m_by_urbanicity <- isolation_miles * meters_per_mile

# Tracts below this population are not classified.
min_tract_population <- 1


## Helper functions ####

### Unit-sphere coordinates ####
#
# Straight-line distance between these points ranks pairs in the
# same order as great-circle distance, so a KD-tree can find
# nearest candidates quickly.

lonlat_xyz <- function(longitude, latitude) {
  lon <- longitude * pi / 180
  lat <- latitude * pi / 180

  cbind(
    x = cos(lat) * cos(lon),
    y = cos(lat) * sin(lon),
    z = sin(lat)
  )
}


### Nearest pharmacy by direct calculation ####
#
# For each query point (lon[i], lat[i]), return the nearest
# pharmacy in `pharmacies` and its geodesic distance.
# exclude_id[i], if given, is a pharmacy that cannot be the
# answer for point i (the origin pharmacy itself).

nearest_geodesic <- function(lon, lat, pharmacies, exclude_id = NULL) {

  k <- min(26L, nrow(pharmacies))

  nn <- dbscan::kNN(
    x = lonlat_xyz(pharmacies$longitude, pharmacies$latitude),
    k = k,
    query = lonlat_xyz(lon, lat)
  )

  candidates <- data.table(
    query = rep(seq_along(lon), times = k),
    row = as.vector(nn$id)
  )

  candidates[, ncpdp_provider_id := pharmacies$ncpdp_provider_id[row]]

  if (!is.null(exclude_id)) {
    candidates <- candidates[ncpdp_provider_id != exclude_id[query]]
  }

  candidates[, distance_geodesic_m := geodist::geodist_vec(
    x1 = lon[query],
    y1 = lat[query],
    x2 = pharmacies$longitude[row],
    y2 = pharmacies$latitude[row],
    paired = TRUE,
    measure = "geodesic"
  )]

  setorder(candidates, query, distance_geodesic_m, ncpdp_provider_id)

  nearest <- candidates[!duplicated(query)]

  stopifnot(identical(nearest$query, seq_along(lon)))

  nearest[, .(ncpdp_provider_id, distance_geodesic_m)]
}


## Connect ####

tunnel_pid <- start_ssh_tunnel()
con <- set_conn("pharmacy")

tryCatch({

  ## Download inputs ####

  ### Tracts to classify ####

  message("Downloading tracts...")

  tracts <- as.data.table(DBI::dbGetQuery(
    con,
    sprintf(
      "
      SELECT
        u.tract_geoid20,
        u.urbanicity_dens_ruca_gd24_3cat,
        c.centroid_lon,
        c.centroid_lat

      FROM analysis.tract20_urbanicity AS u

      INNER JOIN admin.tract_attributes_acs5_18to22 AS attr
        ON attr.\"GEOID\" = u.tract_geoid20

      INNER JOIN admin.tract_2020_enviroatlas_centroids AS c
        ON c.geoid = u.tract_geoid20

      WHERE u.urbanicity_dens_ruca_gd24_3cat IS NOT NULL
        AND attr.total_estimate >= %f
        AND c.centroid_lon IS NOT NULL
        AND c.centroid_lat IS NOT NULL;
      ",
      min_tract_population
    )
  ))

  tracts[, threshold_m := threshold_m_by_urbanicity[urbanicity_dens_ruca_gd24_3cat]]
  tracts[, isolation_m := isolation_m_by_urbanicity[urbanicity_dens_ruca_gd24_3cat]]

  stopifnot(
    nrow(tracts) > 0,
    !anyDuplicated(tracts$tract_geoid20),
    !anyNA(tracts$threshold_m),
    !anyNA(tracts$isolation_m)
  )


  ### Retail pharmacy-years ####

  message("Downloading retail pharmacy-years...")

  pharmacy_years <- as.data.table(DBI::dbGetQuery(
    con,
    "
    SELECT
      r.data_year,
      r.ncpdp_provider_id,
      r.address_key,
      l.longitude,
      l.latitude
    FROM stage.ncpdp_retail_pharmacy_year AS r
    INNER JOIN stage.ncpdp_locations AS l
      ON l.address_key = r.address_key;
    "
  ))

  stopifnot(
    nrow(pharmacy_years) > 0,
    !anyNA(pharmacy_years),
    !anyDuplicated(pharmacy_years, by = c("data_year", "ncpdp_provider_id"))
  )


  ### Tract -> pharmacy pairs within each tract's threshold ####

  message("Downloading tract-pharmacy pairs...")

  tract_pairs <- as.data.table(DBI::dbGetQuery(
    con,
    sprintf(
      "
      SELECT
        gp.tract_geoid AS tract_geoid20,
        gp.address_key,
        gp.distance_geodesic_m

      FROM analysis.tract20_ncpdp_geodesic_pairs AS gp

      INNER JOIN analysis.tract20_urbanicity AS u
        ON u.tract_geoid20 = gp.tract_geoid

      WHERE gp.address_key IN (
          SELECT address_key
          FROM stage.ncpdp_retail_pharmacy_year
        )
        AND gp.distance_geodesic_m <= CASE u.urbanicity_dens_ruca_gd24_3cat
          WHEN 'urban' THEN %f
          WHEN 'suburban' THEN %f
          WHEN 'rural' THEN %f
        END;
      ",
      threshold_m_by_urbanicity[["urban"]],
      threshold_m_by_urbanicity[["suburban"]],
      threshold_m_by_urbanicity[["rural"]]
    )
  ))

  message("  ", format(nrow(tract_pairs), big.mark = ","), " pairs")


  ### Pharmacy -> pharmacy pairs within the largest isolation distance ####

  message("Downloading pharmacy-pharmacy pairs...")

  pharmacy_pairs <- as.data.table(DBI::dbGetQuery(
    con,
    sprintf(
      "
      SELECT
        updt_address_key_1,
        updt_address_key_2,
        distance_geodesic_m
      FROM analysis.ncpdp_retail_address_key_geodesic_pairs
      WHERE distance_geodesic_m <= %f;
      ",
      max(isolation_m_by_urbanicity)
    )
  ))

  message("  ", format(nrow(pharmacy_pairs), big.mark = ","), " pairs")

  # Each pair is stored once. List it in both directions, and add
  # each address key paired with itself at 0 m, so co-located
  # NCPDP IDs are found as neighbors.

  address_key_neighbors <- rbind(
    pharmacy_pairs[, .(
      address_key = updt_address_key_1,
      neighbor_address_key = updt_address_key_2,
      distance_geodesic_m
    )],
    pharmacy_pairs[, .(
      address_key = updt_address_key_2,
      neighbor_address_key = updt_address_key_1,
      distance_geodesic_m
    )],
    unique(pharmacy_years[, .(
      address_key,
      neighbor_address_key = address_key,
      distance_geodesic_m = 0
    )])
  )

  rm(pharmacy_pairs)


  ## Process each year ####

  years <- sort(unique(pharmacy_years$data_year))

  results.list <- list()

  for (year in years) {

    message("\n", year)

    pharmacies <- pharmacy_years[data_year == year]


    ### Count pharmacies within each tract's threshold ####

    in_threshold <- merge(
      tract_pairs,
      pharmacies[, .(address_key, ncpdp_provider_id)],
      by = "address_key",
      allow.cartesian = TRUE
    )

    setorder(in_threshold, tract_geoid20, distance_geodesic_m, ncpdp_provider_id)

    tract_counts <- in_threshold[
      ,
      .(
        n_in_threshold = .N,
        ncpdp_provider_id = ncpdp_provider_id[1],
        distance_geodesic_m = distance_geodesic_m[1]
      ),
      by = tract_geoid20
    ]

    year_tracts <- merge(
      tracts,
      tract_counts,
      by = "tract_geoid20",
      all.x = TRUE
    )

    year_tracts[is.na(n_in_threshold), n_in_threshold := 0L]

    year_tracts <- year_tracts[n_in_threshold <= 1]


    ### Nearest pharmacy to each shortage tract ####

    shortage <- year_tracts$n_in_threshold == 0

    nearest <- nearest_geodesic(
      year_tracts$centroid_lon[shortage],
      year_tracts$centroid_lat[shortage],
      pharmacies
    )

    year_tracts[shortage, ncpdp_provider_id := nearest$ncpdp_provider_id]
    year_tracts[shortage, distance_geodesic_m := nearest$distance_geodesic_m]

    message(
      "  Shortage tracts: ", format(sum(shortage), big.mark = ","),
      "; vulnerable tracts: ", format(sum(!shortage), big.mark = ",")
    )


    ### Next-nearest pharmacy to each reported pharmacy ####

    origins <- pharmacies[
      ncpdp_provider_id %in% year_tracts$ncpdp_provider_id
    ]

    # Neighbors within 5 miles, from the precomputed pairs.

    candidates <- merge(
      origins[, .(ncpdp_provider_id, address_key)],
      address_key_neighbors,
      by = "address_key",
      allow.cartesian = TRUE
    )

    candidates <- merge(
      candidates,
      pharmacies[, .(
        neighbor_address_key = address_key,
        next_ncpdp_provider_id = ncpdp_provider_id
      )],
      by = "neighbor_address_key",
      allow.cartesian = TRUE
    )

    candidates <- candidates[next_ncpdp_provider_id != ncpdp_provider_id]

    setorder(candidates, ncpdp_provider_id, distance_geodesic_m, next_ncpdp_provider_id)

    next_pharmacy <- candidates[
      !duplicated(ncpdp_provider_id),
      .(
        ncpdp_provider_id,
        next_ncpdp_provider_id,
        next_distance_m = distance_geodesic_m
      )
    ]

    # Origins with no other pharmacy within 5 miles: calculate
    # directly.

    isolated <- origins[!ncpdp_provider_id %in% next_pharmacy$ncpdp_provider_id]

    if (nrow(isolated) > 0) {

      nearest <- nearest_geodesic(
        isolated$longitude,
        isolated$latitude,
        pharmacies,
        exclude_id = isolated$ncpdp_provider_id
      )

      next_pharmacy <- rbind(
        next_pharmacy,
        data.table(
          ncpdp_provider_id = isolated$ncpdp_provider_id,
          next_ncpdp_provider_id = nearest$ncpdp_provider_id,
          next_distance_m = nearest$distance_geodesic_m
        )
      )
    }

    message(
      "  Reported pharmacies: ", format(nrow(origins), big.mark = ","),
      " (", nrow(isolated), " with no other pharmacy within 5 miles)"
    )


    ### Classify tracts and CAPs ####

    year_tracts <- merge(
      year_tracts,
      next_pharmacy,
      by = "ncpdp_provider_id",
      all.x = TRUE
    )

    year_tracts[, data_year := as.integer(year)]
    year_tracts[, tract_type := as.character(n_in_threshold)]
    year_tracts[, is_cap := tract_type == "1" | next_distance_m > isolation_m]

    results.list[[as.character(year)]] <- year_tracts[, .(
      data_year,
      tract_geoid20,
      ncpdp_provider_id,
      distance_geodesic_m,
      next_ncpdp_provider_id,
      tract_type,
      urbanicity_dens_ruca_gd24_3cat,
      is_cap
    )]
  }

  output <- rbindlist(results.list)

  setorder(output, data_year, tract_geoid20)

  stopifnot(
    !anyDuplicated(output, by = c("data_year", "tract_geoid20")),
    !anyNA(output),
    all(output$tract_type %in% c("0", "1"))
  )


  ## Summarize results ####

  ### a. Unique CAP pharmacies ####
  #
  # A pharmacy counts as:
  #   vulnerable only: CAP only through vulnerable tracts ('1')
  #   shortage only:   CAP only through shortage tracts ('0')
  #   both:            CAP through at least one of each
  # The all-years row counts each NCPDP ID once, using its CAP rows
  # from every year combined.

  summarize_caps <- function(cap_rows) {
    by_pharmacy <- cap_rows[
      ,
      .(
        via_vulnerable = any(tract_type == "1"),
        via_shortage = any(tract_type == "0")
      ),
      by = ncpdp_provider_id
    ]

    by_pharmacy[, .(
      cap_pharmacies = .N,
      vulnerable_only = sum(via_vulnerable & !via_shortage),
      shortage_only = sum(via_shortage & !via_vulnerable),
      both = sum(via_vulnerable & via_shortage)
    )]
  }

  cap_rows <- output[is_cap == TRUE]

  cap_summary <- rbind(
    cap_rows[, summarize_caps(.SD), by = .(data_year = as.character(data_year))],
    cbind(data_year = "all years", summarize_caps(cap_rows))
  )

  message("\nUnique CAP pharmacies:")
  print(cap_summary)


  ### b. Unique shortage and vulnerable tracts ####
  #
  # The all-years row counts each tract once per type. A tract can
  # be a shortage tract in some years and vulnerable in others, so
  # the all-years columns can overlap.

  tract_summary <- rbind(
    output[
      ,
      .(
        shortage_tracts = sum(tract_type == "0"),
        vulnerable_tracts = sum(tract_type == "1")
      ),
      by = .(data_year = as.character(data_year))
    ],
    output[
      ,
      .(
        data_year = "all years",
        shortage_tracts = uniqueN(tract_geoid20[tract_type == "0"]),
        vulnerable_tracts = uniqueN(tract_geoid20[tract_type == "1"])
      )
    ]
  )

  message("\nUnique shortage and vulnerable tracts:")
  print(tract_summary)


  ## Write table ####

  message("\nWriting analysis.tract20_cap_shortage...")

  DBI::dbWithTransaction(
    con,
    {

      DBI::dbExecute(
        con,
        "DROP TABLE IF EXISTS analysis.tract20_cap_shortage;"
      )

      DBI::dbExecute(
        con,
        "
        CREATE TABLE analysis.tract20_cap_shortage (

          data_year INTEGER NOT NULL,
          tract_geoid20 TEXT NOT NULL,
          ncpdp_provider_id TEXT NOT NULL,
          distance_geodesic_m DOUBLE PRECISION NOT NULL,
          next_ncpdp_provider_id TEXT NOT NULL,
          tract_type TEXT NOT NULL,
          urbanicity_dens_ruca_gd24_3cat TEXT NOT NULL,
          is_cap BOOLEAN NOT NULL,

          CONSTRAINT tract20_cap_shortage_pkey
            PRIMARY KEY (data_year, tract_geoid20),

          CONSTRAINT tract20_cap_shortage_tract_fk
            FOREIGN KEY (tract_geoid20)
            REFERENCES ref.tract_geoid20 (tract_geoid20),

          CONSTRAINT tract20_cap_shortage_tract_type_chk
            CHECK (tract_type IN ('0', '1'))
        );
        "
      )

      DBI::dbWriteTable(
        con,
        name = "tmp_tract20_cap_shortage",
        value = as.data.frame(output),
        temporary = TRUE,
        overwrite = TRUE,
        row.names = FALSE
      )

      n_inserted <- DBI::dbExecute(
        con,
        "
        INSERT INTO analysis.tract20_cap_shortage (
          data_year,
          tract_geoid20,
          ncpdp_provider_id,
          distance_geodesic_m,
          next_ncpdp_provider_id,
          tract_type,
          urbanicity_dens_ruca_gd24_3cat,
          is_cap
        )
        SELECT
          data_year,
          tract_geoid20,
          ncpdp_provider_id,
          distance_geodesic_m,
          next_ncpdp_provider_id,
          tract_type,
          urbanicity_dens_ruca_gd24_3cat,
          is_cap
        FROM pg_temp.tmp_tract20_cap_shortage;
        "
      )

      if (n_inserted != nrow(output)) {
        stop("Insert count mismatch.")
      }

      DBI::dbExecute(
        con,
        "
        CREATE INDEX tract20_cap_shortage_ncpdp_idx
          ON analysis.tract20_cap_shortage (ncpdp_provider_id, data_year);
        "
      )

      DBI::dbExecute(
        con,
        sprintf(
          "
          COMMENT ON TABLE analysis.tract20_cap_shortage IS
          'Pharmacy shortage (tract_type 0) and vulnerable (tract_type 1)
          tracts by year, with the nearest retail/IHS pharmacy and whether
          it is a critical access pharmacy. Thresholds (urban/suburban/
          rural): %s / %s / %s geodesic miles from the EnviroAtlas
          centroid. A pharmacy is a CAP if it is the only pharmacy within
          the threshold, or the nearest pharmacy to a shortage tract with
          no other pharmacy within %s / %s / %s miles.
          Built by R/db_setup/analysis/tract20_cap_shortage.R.';
          ",
          threshold_miles[["urban"]],
          threshold_miles[["suburban"]],
          threshold_miles[["rural"]],
          isolation_miles[["urban"]],
          isolation_miles[["suburban"]],
          isolation_miles[["rural"]]
        )
      )

      DBI::dbExecute(
        con,
        "DROP TABLE pg_temp.tmp_tract20_cap_shortage;"
      )

    }
  )

  DBI::dbExecute(con, "ANALYZE analysis.tract20_cap_shortage;")

},
finally = {

  if (!is.null(con) && DBI::dbIsValid(con)) {
    DBI::dbDisconnect(con)
  }

  if (!is.null(tunnel_pid)) {
    close_ssh_tunnel(tunnel_pid)
  }

})


  ## Summarize CAPs and tracts ####

  ### a. Unique CAP pharmacies ####
  #
  # A pharmacy-year counts as:
  #   vulnerable only: CAP only through vulnerable tracts ('1')
  #   shortage only:   CAP only through shortage tracts ('0')
  #   both:            CAP through at least one of each
  # The all-years row counts each NCPDP ID once, using its CAP rows
  # from every year combined.

tunnel_pid <- start_ssh_tunnel()
con <- set_conn("pharmacy")

  cap_summary.df <- DBI::dbGetQuery(
    con,
    "
    WITH cap_rows AS (
      SELECT
        data_year::text AS data_year,
        ncpdp_provider_id,
        tract_type
      FROM analysis.tract20_cap_shortage
      WHERE is_cap

      UNION ALL

      SELECT
        'all years' AS data_year,
        ncpdp_provider_id,
        tract_type
      FROM analysis.tract20_cap_shortage
      WHERE is_cap
    ),

    cap_pharmacies AS (
      SELECT
        data_year,
        ncpdp_provider_id,
        BOOL_OR(tract_type = '1') AS via_vulnerable,
        BOOL_OR(tract_type = '0') AS via_shortage
      FROM cap_rows
      GROUP BY data_year, ncpdp_provider_id
    )

    SELECT
      data_year,
      COUNT(*) AS cap_pharmacies,
      COUNT(*) FILTER (
        WHERE via_vulnerable AND NOT via_shortage
      ) AS vulnerable_only,
      COUNT(*) FILTER (
        WHERE via_shortage AND NOT via_vulnerable
      ) AS shortage_only,
      COUNT(*) FILTER (
        WHERE via_vulnerable AND via_shortage
      ) AS both
    FROM cap_pharmacies
    GROUP BY data_year
    ORDER BY data_year;
    "
  )

  message("\nUnique CAP pharmacies:")
  print(cap_summary.df)


  ### b. Unique shortage and vulnerable tracts ####
  #
  # The all-years row counts each tract once per type. A tract can
  # be a shortage tract in some years and vulnerable in others, so
  # the all-years columns can overlap.

  tract_summary.df <- DBI::dbGetQuery(
    con,
    "
    SELECT
      data_year::text AS data_year,
      COUNT(*) FILTER (WHERE tract_type = '0') AS shortage_tracts,
      COUNT(*) FILTER (WHERE tract_type = '1') AS vulnerable_tracts
    FROM analysis.tract20_cap_shortage
    GROUP BY data_year

    UNION ALL

    SELECT
      'all years' AS data_year,
      COUNT(DISTINCT tract_geoid20) FILTER (
        WHERE tract_type = '0'
      ) AS shortage_tracts,
      COUNT(DISTINCT tract_geoid20) FILTER (
        WHERE tract_type = '1'
      ) AS vulnerable_tracts
    FROM analysis.tract20_cap_shortage

    ORDER BY data_year;
    "
  )

  message("\nUnique shortage and vulnerable tracts:")
  print(tract_summary.df)

DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)

