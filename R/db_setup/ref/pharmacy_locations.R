# Pharmacy Locations Table ####
## Load Environment ####
library(sf)
library(geodist)
library(DBI)
library(data.table)
library(boxr)

boxr::box_auth(
  client_id = Sys.getenv("BOX_CLIENT_ID"),
  client_secret = Sys.getenv("BOX_CLIENT_SECRET")
)

## Set up connections ####
source(file.path("R", "functions", "db_functions.R"))
tunnel_pid <- start_ssh_tunnel()
con <- set_maindb_conn()

## Load data ####
### Pharmacy Locations ####
pharm_locations.dt <- boxr::box_read_excel(
  file_id = "1561489939005",
  version_no = 2
) |> as.data.table()

# pharm_locations.dt <- openxlsx::read.xlsx(
#   file.path(
#     geo_dir,
#     "Pharmacies",
#     "PharmacyLocation",
#     "Addresses_With_Lat_Long.xlsx"
#   )
# ) |>
#   as.data.table()

## Process data ####

data.table::setnames(pharm_locations.dt, c("AddressKey", "longitude", "latitude"), c("addresskey", "pharm_lon", "pharm_lat"))
# pharm_locations.dt$unique_key <- NULL
pharm_locations.dt$pharm_lon <- as.numeric(pharm_locations.dt$pharm_lon)
pharm_locations.dt$pharm_lat <- as.numeric(pharm_locations.dt$pharm_lat)

## Upload to database ####

table_id <- DBI::Id(schema = "ref", table = "pharmacy_locations")

DBI::dbWithTransaction( # safety wrapper: either everything is run, or nothing.
  con, {

    # Drop depreciated table
    DBI::dbExecute(
      con,
      "DROP TABLE IF EXISTS admin.pharmacy_locations CASCADE;"
    )


    ## Create table if it does not exist ####

    if (!DBI::dbExistsTable(con, table_id)) {

      ### Write table ####

      DBI::dbWriteTable(
        con,
        name = table_id,
        value = pharm_locations.dt,
        row.names = FALSE
      )


      ### Add geometry ####

      DBI::dbExecute(
        con,
        "
        ALTER TABLE ref.pharmacy_locations
        ADD COLUMN geom geometry(Point, 4326);
        "
      )

      DBI::dbExecute(
        con,
        "
        UPDATE ref.pharmacy_locations
        SET geom = ST_SetSRID(
          ST_MakePoint(pharm_lon, pharm_lat),
          4326
        )::geometry(Point, 4326);
        "
      )


      ### Add primary key ####

      DBI::dbExecute(
        con,
        "
        ALTER TABLE ref.pharmacy_locations
        ADD CONSTRAINT pharmacy_locations_pkey
        PRIMARY KEY (addresskey);
        "
      )


      ### Add spatial index ####

      DBI::dbExecute(
        con,
        "
        CREATE INDEX pharmacy_locations_geom_idx
        ON ref.pharmacy_locations
        USING GIST (geom);
        "
      )


      message(
        "Created ref.pharmacy_locations with ",
        nrow(pharm_locations.dt),
        " rows."
      )


    ## Update existing table ####

    } else {

      ### Create temporary staging table ####

      DBI::dbExecute(
        con,
        "
        CREATE TEMP TABLE tmp_pharmacy_locations
        (LIKE ref.pharmacy_locations INCLUDING DEFAULTS)
        ON COMMIT DROP;
        "
      )

      DBI::dbAppendTable(
        con,
        name = "tmp_pharmacy_locations",
        value = pharm_locations.dt
      )


      ### Identify old addresskeys missing from current upload ####

      missing_addresskeys.dt <- data.table::as.data.table(
        DBI::dbGetQuery(
          con,
          "
          SELECT p.addresskey
          FROM ref.pharmacy_locations AS p
          LEFT JOIN tmp_pharmacy_locations AS n
            USING (addresskey)
          WHERE n.addresskey IS NULL
          ORDER BY p.addresskey;
          "
        )
      )

      if (nrow(missing_addresskeys.dt) > 0) {
        message(
          nrow(missing_addresskeys.dt),
          " existing addresskeys are absent from the new upload; ",
          "they will be retained."
        )
      }


      ### Insert new rows and update changed rows ####

      upload_cols <- names(pharm_locations.dt)

      update_cols <- setdiff(
        upload_cols,
        "addresskey"
      )

      quote_col <- function(x) {
        as.character(DBI::dbQuoteIdentifier(con, x))
      }


      # Columns being inserted into ref.pharmacy_locations
      insert_cols <- paste(
        c(
          quote_col(upload_cols),
          "geom"
        ),
        collapse = ", "
      )


      # Values coming from the staging table, with geom derived from coordinates
      select_cols <- paste0(
        paste(
          paste0("source.", quote_col(upload_cols)),
          collapse = ", "
        ),
        ",
        ST_SetSRID(
          ST_MakePoint(source.pharm_lon, source.pharm_lat),
          4326
        )::geometry(Point, 4326)"
      )


      # Non-primary-key fields that may be updated
      update_cols_sql <- c(
        update_cols,
        "geom"
      )

      update_set <- paste(
        paste0(
          quote_col(update_cols_sql),
          " = EXCLUDED.",
          quote_col(update_cols_sql)
        ),
        collapse = ",\n"
      )


      # Only update rows where something actually changed
      changed_where <- paste(
        paste0(
          "target.", quote_col(update_cols_sql),
          " IS DISTINCT FROM EXCLUDED.", quote_col(update_cols_sql)
        ),
        collapse = "\nOR "
      )


      sql <- paste0(
        "
        INSERT INTO ref.pharmacy_locations AS target (
          ", insert_cols, "
        )
        SELECT
          ", select_cols, "
        FROM tmp_pharmacy_locations AS source

        ON CONFLICT (addresskey)
        DO UPDATE SET
          ", update_set, "

        WHERE
          ", changed_where, ";
        "
      )


      n_changed <- DBI::dbExecute(
        con,
        sql
      )

      message(
        n_changed,
        " rows inserted or updated."
      )
    }

  })

## Close connection tunnel ####
DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)
