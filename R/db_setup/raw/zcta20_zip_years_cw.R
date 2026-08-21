library(dplyr)
library(curl)
library(DBI)
library(openxlsx)

## Environment variables ####
source("R/functions/db_functions.R")
tunnel_pid <- start_ssh_tunnel()
con <- set_maindb_conn()

# Get crosswalks for all available years
urls <- list(
  "y24" = c(2024, "https://data.hrsa.gov/DataDownload/GeoCareNavigator/ZIPCodetoZCTACrosswalk2024UDS.xlsx"),
  "y23" = c(2023, "https://data.hrsa.gov/DataDownload/GeoCareNavigator/ZIPCodetoZCTACrosswalk2023UDS.xlsx"),
  "y22" = c(2022, "https://data.hrsa.gov/DataDownload/GeoCareNavigator/ZIPCodetoZCTACrosswalk2022UDS.xlsx"),
  "y21" = c(2021, "https://data.hrsa.gov/DataDownload/GeoCareNavigator/ZIPCodetoZCTACrosswalk2021UDS.xlsx"),
  "y20" = c(2020, "https://data.hrsa.gov/DataDownload/GeoCareNavigator/ZIPCodetoZCTACrosswalk2020UDS.xlsx")
)

zip_to_zcta_cw_years.list <- lapply(urls, function(focal_year) {
  tempfile_year <- tempfile(fileext = ".xlsx")

  url_year <- focal_year[[2]]

  # url_year <- urls[["y24"]]

  curl::curl_download(
    url = url_year,
    destfile = tempfile_year,
    quiet = FALSE
  )

  # Gets the sheetname, assuming the first sheet is the data sheet.
  sheetname_year <- openxlsx::getSheetNames(tempfile_year)[[1]]

  zcta20_zip_year_cw.df <- openxlsx::read.xlsx(
    xlsxFile = tempfile_year,
    sheet = sheetname_year
  )

  # lowercase names (this makes them all match in the current years)
  data.table::setnames(zcta20_zip_year_cw.df, names(zcta20_zip_year_cw.df), tolower(names(zcta20_zip_year_cw.df)))

  # add year
  zcta20_zip_year_cw.df$year <- as.numeric(focal_year[[1]])

  # Delete the temporary data
  unlink(tempfile_year)

  return(zcta20_zip_year_cw.df)
  
})

# for (focal_year in zip_to_zcta_cw_years.list) {
#   print(names(focal_year))
# }

zip_to_zcta_cw_years.df <- iotools::fdrbind(zip_to_zcta_cw_years.list)


# # Check for uniqueness of primary keys
# nrow(zip_to_zcta_cw_years.df)
# length(unique(paste0(zip_to_zcta_cw_years.df$zip_code, "_", zip_to_zcta_cw_years.df$year)))
# zip_to_zcta_cw_years.df %>% 
#   dplyr::group_by(zip_code, year) %>%
#   summarise(count = n()) %>%
#   filter(count > 1)

## Problems to remove in the crosswalk ####
### One duplicate identified: remove it ####
identified_dups <- which(zip_to_zcta_cw_years.df$zip_code %in% "42223" & zip_to_zcta_cw_years.df$year %in% 2023)
zip_to_zcta_cw_years.df <- zip_to_zcta_cw_years.df[!1:nrow(zip_to_zcta_cw_years.df) %in% identified_dups[1],]

# Throw an error if there are more dups
if (nrow(zip_to_zcta_cw_years.df) != length(unique(paste0(zip_to_zcta_cw_years.df$zip_code, "_", zip_to_zcta_cw_years.df$year)))) {
  stop("There are duplicates of year:zip.")
}

### Set "No ZCTA" to NA ####
zip_to_zcta_cw_years.df$zcta <- ifelse(zip_to_zcta_cw_years.df$zcta %in% "No ZCTA", NA, zip_to_zcta_cw_years.df$zcta)

### There's one odd ZCTA that seems wrong, we'll drop it ####
zip_to_zcta_cw_years.df <- zip_to_zcta_cw_years.df[!zip_to_zcta_cw_years.df$zcta %in% c("32076"),]

# Write to PostgreSQL ####
# Write this to the database (overwrite if it already exists) ####
DBI::dbWithTransaction( # safety wrapper: either everything is run, or nothing.
  con, {
    DBI::dbExecute(con, "DROP TABLE IF EXISTS raw.zcta20_zip_years_cw CASCADE;")

    DBI::dbWriteTable(
      con,
      name = DBI::Id(schema = "raw", table = "zcta20_zip_years_cw"),
      value = zip_to_zcta_cw_years.df,
      row.names = FALSE,
      overwrite = TRUE
    )

    # set primary key to geoid, ncpdp_id, year combined
    DBI::dbExecute(
      con,
      '
      ALTER TABLE raw.zcta20_zip_years_cw
      ADD CONSTRAINT zcta20_zip_years_cw_pkey
        PRIMARY KEY (year, zip_code),
      ADD CONSTRAINT zcta20_zip_years_cw_fk
        FOREIGN KEY (zcta)
        REFERENCES ref.zcta_geoid20 (zcta_geoid20);
      '
    )

  })


DBI::dbDisconnect(con)
close_ssh_tunnel(tunnel_pid)