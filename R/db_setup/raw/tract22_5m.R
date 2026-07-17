library(tigris)
library(DBI)
library(sf)

tract22_2m.sf <- tigris::tracts(year = 2022, cb = TRUE, resolution = "5m")
# correct names for PostgreSQL
names(tract22_2m.sf) <- janitor::make_clean_names(names(tract22_2m.sf))

# get connection ####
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

# list all fields in raw.tract_20to22_ctdata
dbListFields(
  con,
  name = DBI::Id(schema = "raw", table = "tract_20to22_ctdata")
)

tract_20to22.df <- DBI::dbGetQuery(
  con,
  "
  SELECT tract_fips_2020, tract_fips_2022 FROM raw.tract_20to22_ctdata;
  "
)

tract22_2m.sf <- merge(
  tract22_2m.sf,
  tract_20to22.df,
  by.x = "geoid",
  by.y = "tract_fips_2022",
  all.x = TRUE
)

data.table::setnames(tract22_2m.sf, old = "tract_fips_2020", new = "geoid_20")

tract22_2m.sf$geoid_20 <- ifelse(
  is.na(tract22_2m.sf$geoid_20),
  tract22_2m.sf$geoid,
  tract22_2m.sf$geoid_20
)

# Write to PostgreSQL ####
# Write this to the database (overwrite if it already exists) ####
DBI::dbWithTransaction( # safety wrapper: either everything is run, or nothing.
  con, {
    DBI::dbExecute(con, "DROP TABLE IF EXISTS raw.tract22_cb_5m CASCADE;")

    DBI::dbWriteTable(
      con,
      name = DBI::Id(schema = "raw", table = "tract22_cb_5m"),
      value = tract22_2m.sf,
      row.names = FALSE,
      overwrite = TRUE
    )

    # set primary key to geoid
    DBI::dbExecute(
      con,
      '
      ALTER TABLE raw.tract22_cb_5m
      ADD CONSTRAINT tract22_cb_5m_pkey
      PRIMARY KEY (geoid);
      '
    )

  })
