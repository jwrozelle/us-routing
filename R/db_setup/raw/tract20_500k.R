library(sf)
library(dplyr)
library(DBI)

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

tract20_cb_500k.sf <- sf::st_read(
  file.path(Sys.getenv("SCRATCH_DIR"), "Data", "Geo", "USA", "tracts", "tract_2020", "cb_2020_us_tract_500k", "cb_2020_us_tract_500k.shp")
)


sf::st_write(
  obj = tract20_cb_500k.sf,
  dsn = con,
  layer = DBI::Id(
    schema = "raw",
    table = "tract20_cb_500k"
  ),
  delete_layer = TRUE
)


