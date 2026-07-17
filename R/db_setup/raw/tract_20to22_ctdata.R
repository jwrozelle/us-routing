# Load Libraries ####
library(DBI)
library(openxlsx)
library(janitor)
library(keyring)

# Load data ####
# From https://github.com/CT-Data-Collaborative/2022-tract-crosswalk/blob/main/2022tractcrosswalk.xlsx
tract_20to22_ctdata.df <- openxlsx::read.xlsx(file.path(Sys.getenv("SCRATCH_DIR"), "Data", "Geo", "USA", "CT_2022_cw", "CTData_2022tractcrosswalk.xlsx"))


# Clean column names for PostgreSQL ####
names(tract_20to22_ctdata.df) <- janitor::make_clean_names(names(tract_20to22_ctdata.df))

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

if (length(unique(paste0(tract_20to22_ctdata.df$tract_fips_2020, "_", tract_20to22_ctdata.df$tract_fips_2022))) == nrow(tract_20to22_ctdata.df)) {
  message("All tract_fips_2020 and tract_fips_2022 combinations are unique. Proceeding to write to PostgreSQL.")
} else {
  stop("Duplicate tract_fips_2020 and tract_fips_2022 combinations found. Please check the data.")
}

# Write to PostgreSQL ####
# Write this to the database (overwrite if it already exists) ####
DBI::dbWithTransaction( # safety wrapper: either everything is run, or nothing.
  con, {
    DBI::dbExecute(con, "DROP TABLE IF EXISTS raw.tract_20to22_ctdata CASCADE;")

    DBI::dbWriteTable(
      con,
      name = DBI::Id(schema = "raw", table = "tract_20to22_ctdata"),
      value = tract_20to22_ctdata.df,
      row.names = FALSE,
      overwrite = TRUE
    )

    # set primary key to geoid, ncpdp_id, year combined
    DBI::dbExecute(
      con,
      '
      ALTER TABLE raw.tract_20to22_ctdata
      ADD CONSTRAINT tract_20to22_ctdata_pkey
      PRIMARY KEY (tract_fips_2020, tract_fips_2022);
      '
    )

  })

