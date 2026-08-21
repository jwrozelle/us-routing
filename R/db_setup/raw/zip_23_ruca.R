library(dplyr)
library(curl)
library(DBI)
library(openxlsx)


## Environment variables ####
source("R/functions/db_functions.R")
tunnel_pid <- start_ssh_tunnel()
con <- set_maindb_conn()

## Get the ruca codes ####
### Download the RUCA codes in excel format from the USDA ERS website ####
url <- "https://www.ers.usda.gov/media/5442/2020-rural-urban-commuting-area-codes-zip-codes.xlsx?v=65562"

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
  sheet = "RUCA 2020 ZIP Code Data",
  startRow = 2
)

unlink(tmp_file)

## 2024 ZIP to ZCTA crosswalk.
# Per the methodology page here: https://www.ers.usda.gov/data-products/rural-urban-commuting-area-codes/documentation
# "o create the ZIP code RUCA classification, we use the census tract RUCA codes 
# in conjunction with two additional data sources. The first is ZIP code areas 
# and points (accessed April 2025), curated by ESRI using June 2024 data from 
# TomTom North America, Incorporated and the U. S. Postal Service . The other 
# data source is 3-arc-second gridded 2020 nighttime population data from the 
# Oak Ridge National Laboratory’s LandScan USA dataset."

zcta20_zip24_cw.df <- DBI::dbGetQuery(
  con,
  "SELECT zip_code, zcta
  FROM raw.zcta20_zip_years_cw
  WHERE year = '2024'"
)

## Add ZCTA to ZIP-Level RUCA info
ruca_2020.df <- merge(
  ruca_2020.df, zcta20_zip24_cw.df[,c("zip_code", "zcta")],
  by.x = "ZIPCode", by.y = "zip_code",
  all.x = T, all.y = F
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

# Write to PostgreSQL ####
# Write this to the database (overwrite if it already exists) ####
DBI::dbWithTransaction( # safety wrapper: either everything is run, or nothing.
  con, {
    DBI::dbExecute(con, "DROP TABLE IF EXISTS raw.zcta_23_ruca CASCADE;")

    DBI::dbWriteTable(
      con,
      name = DBI::Id(schema = "raw", table = "zcta_23_ruca"),
      value = ruca_2020.df,
      row.names = FALSE,
      overwrite = TRUE
    )

    # set primary key
    DBI::dbExecute(
      con,
      '
      ALTER TABLE raw.zcta_23_ruca
      ADD CONSTRAINT zcta_23_ruca_pkey
      PRIMARY KEY (zip_code);
      '
    )

  })

DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)


