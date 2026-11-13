
# Import 2018-2022 ACS block-group population ####
#
# OUTPUT
# ------
# admin.cbg_attributes_acs5_18to22
#
# cbg_geoid20    2020 Census block-group GEOID
# total_estimate ACS 2018-2022 B02001_001
# total_moe      ACS margin of error
# acs_end_year   2022
#
# Population weights remain fixed for 2010-2026.
#
# Geographic convention:
#   Keep 2020 CBG GEOIDs throughout.
#   Only Connecticut requires 2022-to-2020
#   identifier reconciliation.
#
# State uploads are resumable.
# The final national table is published atomically.


## Load environment ####

library(DBI)
library(RPostgres)
library(tidycensus)
library(dplyr)

source(file.path("R", "functions", "db_functions.R"))


## Settings ####

# Connecticut last because its 2022 GEOIDs differ.

states <- c(
  setdiff(state.abb, "CT"),
  "DC",
  "CT"
)

# FALSE: retain completed states.
# TRUE: download all states again.
rebuild <- FALSE


state_fips_lookup <- c(
  AL = "01", AK = "02", AZ = "04", AR = "05",
  CA = "06", CO = "08", CT = "09", DE = "10",
  DC = "11", FL = "12", GA = "13", HI = "15",
  ID = "16", IL = "17", IN = "18", IA = "19",
  KS = "20", KY = "21", LA = "22", ME = "23",
  MD = "24", MA = "25", MI = "26", MN = "27",
  MS = "28", MO = "29", MT = "30", NE = "31",
  NV = "32", NH = "33", NJ = "34", NM = "35",
  NY = "36", NC = "37", ND = "38", OH = "39",
  OK = "40", OR = "41", PA = "42", RI = "44",
  SC = "45", SD = "46", TN = "47", TX = "48",
  UT = "49", VT = "50", VA = "51", WA = "53",
  WV = "54", WI = "55", WY = "56"
)


## Connect ####

tunnel_pid <- start_ssh_tunnel()
con <- set_conn("pharmacy")


## Retrieve 2020 CBG identifiers ####

cbg_geo.df <- DBI::dbGetQuery(
  con,
  "
  SELECT
    cbg_geoid20,
    statefp
  FROM raw.cbg_2020_tl
  ORDER BY cbg_geoid20;
  "
)

if (
  nrow(cbg_geo.df) == 0L ||
  anyNA(cbg_geo.df) ||
  anyDuplicated(cbg_geo.df$cbg_geoid20)
) {
  stop("Invalid 2020 CBG reference geography.")
}


## Initialize staging table ####

DBI::dbWithTransaction(
  con,
  {

    DBI::dbExecute(
      con,
      "CREATE SCHEMA IF NOT EXISTS admin;"
    )

    if (rebuild) {

      DBI::dbExecute(
        con,
        "
        DROP TABLE IF EXISTS
        admin.cbg_attributes_acs5_18to22_build;
        "
      )
    }

    DBI::dbExecute(
      con,
      "
      CREATE TABLE IF NOT EXISTS
      admin.cbg_attributes_acs5_18to22_build (

        cbg_geoid20 TEXT NOT NULL,
        total_estimate DOUBLE PRECISION,
        total_moe DOUBLE PRECISION,
        acs_end_year INTEGER NOT NULL

      );
      "
    )

    DBI::dbExecute(
      con,
      "
      CREATE UNIQUE INDEX IF NOT EXISTS
      cbg_attributes_acs5_18to22_build_uidx

      ON admin.cbg_attributes_acs5_18to22_build
      (cbg_geoid20);
      "
    )
  }
)


## Preserve previously imported population records ####

if (!rebuild && DBI::dbExistsTable(
  con,
  DBI::Id(
    schema = "admin",
    table = "cbg_attributes_acs5_18to22"
  )
)) {

  DBI::dbExecute(
    con,
    "
    INSERT INTO admin.cbg_attributes_acs5_18to22_build (
      cbg_geoid20,
      total_estimate,
      total_moe,
      acs_end_year
    )

    SELECT
      cbg_geoid20,
      total_estimate,
      total_moe,
      acs_end_year

    FROM admin.cbg_attributes_acs5_18to22

    WHERE TRUE

    ON CONFLICT (cbg_geoid20) DO NOTHING;
    "
  )
}


## Identify completed states ####

staged.df <- DBI::dbGetQuery(
  con,
  "
  SELECT
    cbg_geoid20,
    acs_end_year
  FROM admin.cbg_attributes_acs5_18to22_build;
  "
)

if (
  anyNA(staged.df) ||
  any(staged.df$acs_end_year != 2022L) ||
  !all(staged.df$cbg_geoid20 %in% cbg_geo.df$cbg_geoid20)
) {
  stop("Existing staging records contain invalid data.")
}

message(
  "Existing CBG population records: ",
  format(nrow(staged.df), big.mark = ",")
)


## Download missing states ####

for (state_i in states) {

  state_fips <- unname(
    state_fips_lookup[state_i]
  )

  if (is.na(state_fips)) {
    stop("Missing state FIPS for ", state_i)
  }

  expected_ids <- cbg_geo.df$cbg_geoid20[
    cbg_geo.df$statefp == state_fips
  ]

  staged_ids <- staged.df$cbg_geoid20[
    substr(staged.df$cbg_geoid20, 1, 2) == state_fips
  ]


  ## Skip completed states ####

  if (setequal(expected_ids, staged_ids)) {

    message(
      state_i, ": already complete (",
      length(expected_ids), " CBGs)."
    )

    next
  }


  ## Download ACS 2018-2022 population ####

  message("\nDownloading ", state_i, "...")

  acs.df <- tidycensus::get_acs(
    geography = "block group",
    survey = "acs5",
    year = 2022,
    state = state_i,
    variables = c(total = "B02001_001"),
    geometry = FALSE
  ) %>%
    transmute(
      cbg_geoid20 = as.character(GEOID),
      total_estimate = as.numeric(estimate),
      total_moe = as.numeric(moe),
      acs_end_year = 2022L
    )



  ## Connecticut identifier correction ####

  if (state_i == "CT") {

    # Connecticut's 2022 county-equivalent changes
    # altered the GEOIDs, not the underlying population
    # geography for ordinary block groups.
    #
    # The special water-only tracts are excluded from
    # the existing 2020-to-2022 crosswalk.

    water_tracts_2022 <- c(
      "09120990000",
      "09130990100",
      "09170990000",
      "09180990100",
      "09190990000"
    )

    water_tracts_2020 <- c(
      "09001990000",
      "09007990100",
      "09009990000",
      "09011990100"
    )


    ## Read existing crosswalk ####

    ct_cw.df <- DBI::dbGetQuery(
      con,
      "
      SELECT DISTINCT
        LPAD(tract_fips_2022::text, 11, '0') AS tract22,
        LPAD(tract_fips_2020::text, 11, '0') AS tract20
      FROM raw.tract_20to22_ctdata;
      "
    )

    if (
      anyNA(ct_cw.df) ||
      anyDuplicated(ct_cw.df$tract22)
    ) {
      stop("Invalid Connecticut tract crosswalk.")
    }


    ## Identify special water-only tracts ####

    acs.df <- acs.df %>%
      mutate(
        tract22 = substr(cbg_geoid20, 1, 11)
      )

    unmapped.df <- acs.df %>%
      filter(
        !tract22 %in% ct_cw.df$tract22,
        !tract22 %in% water_tracts_2022
      )

    if (nrow(unmapped.df) > 0L) {
      print(unmapped.df)
      stop("Unexpected unmapped Connecticut tracts.")
    }

    water2022.df <- acs.df %>%
      filter(tract22 %in% water_tracts_2022)

    # The omitted water tracts must not contain
    # any positive ACS population.

    if (any(water2022.df$total_estimate > 0, na.rm = TRUE)) {
      stop("A Connecticut water tract has positive population.")
    }

    message(
      "Excluded ", nrow(water2022.df),
      " 2022 water-only CBG records."
    )


    ## Convert ordinary CBGs to 2020 GEOIDs ####

    acs.df <- acs.df %>%
      filter(!tract22 %in% water_tracts_2022) %>%
      left_join(
        ct_cw.df,
        by = "tract22",
        relationship = "many-to-one"
      )

    if (anyNA(acs.df$tract20)) {
      stop("Missing Connecticut crosswalk matches.")
    }

    acs.df <- acs.df %>%
      mutate(
        cbg_geoid20 = paste0(
          tract20,
          substr(cbg_geoid20, 12, 12)
        )
      ) %>%
      select(
        cbg_geoid20,
        total_estimate,
        total_moe,
        acs_end_year
      )


    ## Identify remaining 2020 CBGs ####

    missing_ct <- setdiff(
      expected_ids,
      acs.df$cbg_geoid20
    )

    unexpected_ct <- setdiff(
      acs.df$cbg_geoid20,
      expected_ids
    )

    # Only documented water-only 2020 CBGs
    # may remain unmatched.

    unexpected_missing <- missing_ct[
      !substr(missing_ct, 1, 11) %in%
        water_tracts_2020
    ]

    if (
      length(unexpected_ct) > 0L ||
      length(unexpected_missing) > 0L
    ) {

      print(unexpected_ct)
      print(unexpected_missing)

      stop(
        "Connecticut has unexpected geographic ",
        "mismatches after crosswalking."
      )
    }


    ## Restore zero-population 2020 water CBGs ####

    # These zeros are based on the documented
    # water-only status of the 2020 tracts.
    #
    # They are not directly observed 2022 ACS
    # estimates, so MOEs are left missing.

    if (length(missing_ct) > 0L) {

      acs.df <- bind_rows(
        acs.df,
        tibble(
          cbg_geoid20 = missing_ct,
          total_estimate = 0,
          total_moe = NA_real_,
          acs_end_year = 2022L
        )
      )
    }

    message(
      "Restored ", length(missing_ct),
      " zero-population 2020 water CBGs."
    )

    message(
      "Connecticut CBGs aligned: ",
      nrow(acs.df),
      " / ",
      length(expected_ids)
    )
  }


  ## Validate geographic coverage ####

  missing_ids <- setdiff(
    expected_ids,
    acs.df$cbg_geoid20
  )

  unexpected_ids <- setdiff(
    acs.df$cbg_geoid20,
    expected_ids
  )

  if (
    nrow(acs.df) == 0L ||
    anyNA(acs.df$cbg_geoid20) ||
    anyDuplicated(acs.df$cbg_geoid20) ||
    length(missing_ids) > 0L ||
    length(unexpected_ids) > 0L
  ) {

    message(
      state_i,
      ": missing = ", length(missing_ids),
      "; unexpected = ", length(unexpected_ids)
    )

    print(head(missing_ids, 20))
    print(head(unexpected_ids, 20))

    stop("ACS CBG coverage mismatch for ", state_i)
  }


  ## Upload state transactionally ####

  DBI::dbWithTransaction(
    con,
    {

      DBI::dbExecute(
        con,
        sprintf(
          "
          DELETE FROM
            admin.cbg_attributes_acs5_18to22_build
          WHERE LEFT(cbg_geoid20, 2) = %s;
          ",
          as.character(
            DBI::dbQuoteString(con, state_fips)
          )
        )
      )

      DBI::dbWriteTable(
        con,
        name = DBI::Id(
          schema = "admin",
          table = "cbg_attributes_acs5_18to22_build"
        ),
        value = as.data.frame(acs.df),
        append = TRUE,
        row.names = FALSE
      )
    }
  )


  ## Update locally tracked records ####

  staged.df <- staged.df %>%
    filter(
      substr(cbg_geoid20, 1, 2) != state_fips
    ) %>%
    bind_rows(
      acs.df %>%
        select(cbg_geoid20, acs_end_year)
    )

  message(
    "Uploaded ", nrow(acs.df),
    " CBGs for ", state_i
  )
}


## Validate national coverage ####

final_stage.df <- DBI::dbGetQuery(
  con,
  "
  SELECT cbg_geoid20
  FROM admin.cbg_attributes_acs5_18to22_build;
  "
)

missing_ids <- setdiff(
  cbg_geo.df$cbg_geoid20,
  final_stage.df$cbg_geoid20
)

unexpected_ids <- setdiff(
  final_stage.df$cbg_geoid20,
  cbg_geo.df$cbg_geoid20
)

if (
  length(missing_ids) > 0L ||
  length(unexpected_ids) > 0L ||
  nrow(final_stage.df) != nrow(cbg_geo.df)
) {

  message(
    "Missing CBGs: ", length(missing_ids),
    "; unexpected CBGs: ", length(unexpected_ids)
  )

  stop(
    "National ACS population coverage is incomplete. ",
    "Completed state data remain in staging."
  )
}


## Publish national table ####

DBI::dbWithTransaction(
  con,
  {

    # Do not use CASCADE.
    # Existing downstream dependencies must be handled
    # explicitly rather than removed automatically.

    DBI::dbExecute(
      con,
      "
      DROP TABLE IF EXISTS
      admin.cbg_attributes_acs5_18to22;
      "
    )

    DBI::dbExecute(
      con,
      "
      ALTER TABLE
      admin.cbg_attributes_acs5_18to22_build
      RENAME TO cbg_attributes_acs5_18to22;
      "
    )

    DBI::dbExecute(
      con,
      "
      ALTER TABLE admin.cbg_attributes_acs5_18to22

      ADD CONSTRAINT cbg_attributes_acs5_18to22_pkey

      PRIMARY KEY USING INDEX
      cbg_attributes_acs5_18to22_build_uidx;
      "
    )

    DBI::dbExecute(
      con,
      "
      ALTER TABLE admin.cbg_attributes_acs5_18to22

      ADD CONSTRAINT cbg_attributes_acs5_18to22_geo_fk

      FOREIGN KEY (cbg_geoid20)

      REFERENCES raw.cbg_2020_tl (cbg_geoid20);
      "
    )

    DBI::dbExecute(
      con,
      "
      COMMENT ON TABLE admin.cbg_attributes_acs5_18to22 IS

      '2018-2022 ACS 5-year population estimates
      (B02001_001), keyed to 2020 Census block-group
      GEOIDs. Connecticut identifiers are reconciled
      using the existing tract crosswalk.

      Population weights are held fixed for
      longitudinal pharmacy-access analyses.';
      "
    )
  }
)


## Update statistics ####

DBI::dbExecute(
  con,
  "ANALYZE admin.cbg_attributes_acs5_18to22;"
)


## Verify completed dataset ####

print(DBI::dbGetQuery(
  con,
  "
  SELECT

    COUNT(*) AS expected_cbgs,

    COUNT(a.cbg_geoid20) AS cbgs_with_acs,

    COUNT(*) - COUNT(a.cbg_geoid20)
      AS cbgs_missing_acs,

    COUNT(*) FILTER (
      WHERE a.total_estimate > 0
    ) AS cbgs_positive_population

  FROM raw.cbg_2020_tl g

  LEFT JOIN admin.cbg_attributes_acs5_18to22 a
    ON g.cbg_geoid20 = a.cbg_geoid20;
  "
))


## Disconnect ####

DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)

message("Completed national ACS CBG population import.")
