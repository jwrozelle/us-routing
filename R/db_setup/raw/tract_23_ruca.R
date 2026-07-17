library(dplyr)
library(curl)
library(DBI)
library(openxlsx)


## Get the ruca codes ####
### Download the RUCA codes in excel format from the USDA ERS website ####
url <- "https://www.ers.usda.gov/media/5441/2020-rural-urban-commuting-area-codes-census-tracts.xlsx?v=12783"

## Download to a temporary Excel file ####
tmp_file <- tempfile(fileext = ".xlsx")

curl::curl_download(
  url = url,
  destfile = tmp_file,
  quiet = FALSE
)

### Read the first worksheet into a data frame ####
ruca_2020.df <- openxlsx::read.xlsx(
  xlsxFile = tmp_file,
  sheet = "RUCA2020 Tract Data",
  startRow = 2
)

## Do some convenience processing ####
# based on this https://www.ers.usda.gov/media/5445/rural-urban-classification-examples.pdf?v=15797

### 2-level primary commuting ####
ruca_2020.df <- ruca_2020.df %>%
  mutate(
    primary_2lvl = case_when(
      PrimaryRUCA %in% c(1:3) ~ "Metropolitan",
      PrimaryRUCA %in% c(4:10) ~ "Nonmetropolitan"
    ),
    primary_4lvl = case_when(
      PrimaryRUCA %in% c(1:3) ~ "Metropolitan",
      PrimaryRUCA %in% c(4:6) ~ "Micropolitan",
      PrimaryRUCA %in% c(7:9) ~ "Small Town",
      PrimaryRUCA %in% c(10) ~ "Rural"
    ),
    primary_7lvl = case_when(
      PrimaryRUCA %in% c(1) ~ "Metropolitan central",
      PrimaryRUCA %in% c(2:3) ~ "Metropolitan outlying",
      PrimaryRUCA %in% c(4) ~ "Micropolitan central",
      PrimaryRUCA %in% c(5:6) ~ "Micropolitan outlying",
      PrimaryRUCA %in% c(7) ~ "Small town central",
      PrimaryRUCA %in% c(8:9) ~ "Small town outlying",
      PrimaryRUCA %in% c(10) ~ "Rural"
    ),
    primary_2lvl_30pct = case_when(
      PrimaryRUCA %in% c(1:2) ~ "Metropolitan",
      PrimaryRUCA %in% c(3:10) ~ "Nonmetropolitan"
    ),
    primary_4lvl_30pct = case_when(
      PrimaryRUCA %in% c(1:2) ~ "Metropolitan",
      PrimaryRUCA %in% c(4:5) ~ "Micropolitan",
      PrimaryRUCA %in% c(7:8) ~ "Small Town",
      PrimaryRUCA %in% c(3,6,9,10) ~ "Rural"
    ),
    primary_7lvl_30pct = case_when(
      PrimaryRUCA %in% c(1) ~ "Metropolitan central",
      PrimaryRUCA %in% c(2) ~ "Metropolitan outlying",
      PrimaryRUCA %in% c(4) ~ "Micropolitan central",
      PrimaryRUCA %in% c(5) ~ "Micropolitan outlying",
      PrimaryRUCA %in% c(7) ~ "Small town central",
      PrimaryRUCA %in% c(8) ~ "Small town outlying",
      PrimaryRUCA %in% c(3,6,9,10) ~ "Rural"
    ),
    secondary_2lvl_30pct = case_when(
      SecondaryRUCA %in% c(1.0, 1.1, 2.0, 2.1, 4.1, 5.1, 7.1, 8.1, 10.1) ~ "Metropolitan",
      SecondaryRUCA %in% c(3.0, 4.0, 5.0, 6.0, 7.0, 7.2, 8.0, 8.2, 9.0, 10.0, 10.2, 10.3) ~ "Nonmetropolitan"
    ),
    secondary_4lvl_30pct = case_when(
      SecondaryRUCA %in% c(1.0, 1.1, 2.0, 2.1, 4.1, 5.1, 7.1, 8.1, 10.1) ~ "Metropolitan",
      SecondaryRUCA %in% c(4.0, 5.0, 7.2, 8.2, 10.2) ~ "Micropolitan",
      SecondaryRUCA %in% c(7.0, 8.0, 10.3) ~ "Small Town",
      SecondaryRUCA %in% c(3.0, 6.0, 9.0, 10.0) ~ "Rural"
    ),
    secondary_5lvl_30pct = case_when(
      SecondaryRUCA %in% c(1.0) ~ "Metropolitan central",
      SecondaryRUCA %in% c(1.1, 2.0, 2.1, 4.1, 5.1, 7.1, 8.1, 10.1) ~ "Metropolitan outlying",
      SecondaryRUCA %in% c(4.0) ~ "Micropolitan central",
      SecondaryRUCA %in% c(5.0, 7.2, 8.2, 10.2) ~ "Micropolitan outlying",
      SecondaryRUCA %in% c(3.0, 6.0, 7.0, 8.0, 9.0, 10.0, 10.3) ~ "Rural"
    )
  )

### Clean names for postgreSQL ####
original_names <- names(ruca_2020.df)
clean_names <- janitor::make_clean_names(original_names)

data.table::setnames(
  ruca_2020.df,
  original_names,
  clean_names
)


## Load to the database ####
### build the connection ####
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

# Write to PostgreSQL ####
# Write this to the database (overwrite if it already exists) ####
DBI::dbWithTransaction( # safety wrapper: either everything is run, or nothing.
  con, {
    DBI::dbExecute(con, "DROP TABLE IF EXISTS raw.tract_23_ruca CASCADE;")

    DBI::dbWriteTable(
      con,
      name = DBI::Id(schema = "raw", table = "tract_23_ruca"),
      value = ruca_2020.df,
      row.names = FALSE,
      overwrite = TRUE
    )

    # set primary key to geoid, ncpdp_id, year combined
    DBI::dbExecute(
      con,
      '
      ALTER TABLE raw.tract_23_ruca
      ADD CONSTRAINT tract_23_ruca_pkey
      PRIMARY KEY (tract_fips20);
      '
    )

  })


