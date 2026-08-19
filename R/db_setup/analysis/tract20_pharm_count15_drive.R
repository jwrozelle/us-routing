## Libraries ####
library(DBI)
library(RPostgres)


## Environment variables ####
source("R/functions/db_functions.R")
tunnel_pid <- start_ssh_tunnel()
con <- set_maindb_conn()

tryCatch({

  ## Create 15-minute pharmacy counts ####
  DBI::dbWithTransaction(
    con,
    {

      DBI::dbExecute(
        con,
        "
        DROP TABLE IF EXISTS analysis.tract20_pharm_count15_drive;
        "
      )

      DBI::dbExecute(
        con,
        "
        CREATE TABLE analysis.tract20_pharm_count15_drive AS

        WITH tract15 AS MATERIALIZED (
          SELECT
            tract_geoid20,
            geom
          FROM admin.iso_tract20_drive
          WHERE minutes = 15
        ),

        pharmacy_tract AS MATERIALIZED (
          SELECT DISTINCT
            i.tract_geoid20,
            p.addresskey
          FROM tract15 AS i
          INNER JOIN admin.pharmacy_locations AS p
            ON ST_Intersects(i.geom, p.geom)
        ),

        years AS (
          SELECT DISTINCT
            year::integer AS year
          FROM raw.pharmacy_year
        ),

        tract_years AS (
          SELECT
            i.tract_geoid20,
            y.year
          FROM tract15 AS i
          CROSS JOIN years AS y
        ),

        pharmacy_counts AS (
          SELECT
            pt.tract_geoid20,
            py.year::integer AS year,
            COUNT(DISTINCT py.ncpdpid)::integer
              AS pharmacy_count_15min
          FROM pharmacy_tract AS pt
          INNER JOIN raw.pharmacy_year AS py
            ON py.addresskey = pt.addresskey
          GROUP BY
            pt.tract_geoid20,
            py.year
        )

        SELECT
          ty.tract_geoid20,
          ty.year,
          COALESCE(pc.pharmacy_count_15min, 0)::integer
            AS pharmacy_count_15min
        FROM tract_years AS ty
        LEFT JOIN pharmacy_counts AS pc
          ON pc.tract_geoid20 = ty.tract_geoid20
          AND pc.year = ty.year;
        "
      )

      DBI::dbExecute(
        con,
        "
        ALTER TABLE analysis.tract20_pharm_count15_drive
          ALTER COLUMN tract_geoid20 SET NOT NULL,
          ALTER COLUMN year SET NOT NULL,
          ALTER COLUMN pharmacy_count_15min SET NOT NULL,

          ADD CONSTRAINT tract20_pharm_count15_drive_pkey
            PRIMARY KEY (year, tract_geoid20),

          ADD CONSTRAINT tract20_pharm_count15_drive_tract_fk
            FOREIGN KEY (tract_geoid20)
            REFERENCES ref.tract_geoid20 (tract_geoid20);
        "
      )

      DBI::dbExecute(
        con,
        "
        CREATE INDEX tract20_pharm_count15_drive_tract_idx
          ON analysis.tract20_pharm_count15_drive (
            tract_geoid20,
            year
          );
        "
      )

    }
  )

},
finally = {

  if (!is.null(con) && DBI::dbIsValid(con)) {
    DBI::dbDisconnect(con)
  }

  if (!is.null(tunnel_pid)) {
    close_ssh_tunnel(tunnel_pid)
  }

})


