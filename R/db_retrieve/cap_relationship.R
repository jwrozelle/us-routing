library(DBI)
library(dplyr)


con <- DBI::dbConnect(
  RPostgres::Postgres(),
  host = "localhost",
  port = 5433,
  dbname = "pharmacy",
  user = Sys.getenv("POSTGRES_USER"),
  password = Sys.getenv("POSTGRES_PW")
)

scratch_dir <- Sys.getenv("SCRATCH_DIR")

phar_tract20_worse_psa.df <- DBI::dbGetQuery(con, "SELECT * FROM analysis.phar_tract20_worse_psa")
phar_tract20_new_psa.df <- DBI::dbGetQuery(con, "SELECT * FROM analysis.phar_tract20_new_psa")

data.table::fwrite(phar_tract20_worse_psa.df, file.path(scratch_dir, "tmp", "phar_tract20_worse_psa.csv"))
data.table::fwrite(phar_tract20_new_psa.df, file.path(scratch_dir, "tmp", "phar_tract20_new_psa.csv"))


