# This is from the function `getData_tract_2020_pharShortage_pc.dt` in the original medicare repo
# Load environment ####
library(DBI)
library(RPostgres)
library(dplyr)
library(tidyr)
library(data.table)



# get data ####
tract_2020_pharShortage_pc.dt <- readRDS(
  file.path(Sys.getenv("OG_MEDICARE_REPO_DIR"), "tract", "tract_2020_pharShortageYears_pc.rds")
)

# reshape data ####
# years represented in the PSA status columns
psa_years <- 2010:2024

# identify all columns ending in _2010, _2011, ..., _2024
year_suffix_regex <- paste0("_(", paste(psa_years, collapse = "|"), ")$")

psa_year_cols <- grep(
  pattern = year_suffix_regex,
  x = names(tract_2020_pharShortage_pc.dt),
  value = TRUE
)

drop_psa_cols <- c(
  "pharShort",
  "pharShort_old",
  "pharShort_align",
  "pharShort33",
  "bgPSAnum"
)

psa_year_cols <- grep(
  pattern = year_suffix_regex,
  x = names(tract_2020_pharShortage_pc.dt),
  value = TRUE
)

psa_year_cols <- psa_year_cols[
  !sub(year_suffix_regex, "", psa_year_cols) %in% drop_psa_cols
]

# create long tract-year PSA table
tract2020_psa.df <- tract_2020_pharShortage_pc.dt %>%
  select(
    GEOID,
    all_of(psa_year_cols)
  ) %>%
  pivot_longer(
    cols = -GEOID,
    names_to = c(".value", "year"),
    names_pattern = paste0("^(.*)_(", paste(psa_years, collapse = "|"), ")$")
  ) %>%
  mutate(
    year = as.integer(year)
  ) %>%
  dplyr::arrange(GEOID, year) %>%
  as.data.frame()

# PostgreSQL-style lowercase identifiers
tract2020_psa.df <- tract2020_psa.df %>%
  rename(
    geoid = GEOID
  )

# submit to database ####
DBI::dbWithTransaction(
  con, {

    DBI::dbExecute(
      con,
      "DROP TABLE IF EXISTS analysis.tract2020_psa CASCADE;"
    )

    DBI::dbWriteTable(
      con,
      name = DBI::Id(schema = "analysis", table = "tract2020_psa"),
      value = tract2020_psa.df,
      row.names = FALSE,
      overwrite = TRUE
    )

    # set composite primary key to geoid + year
    DBI::dbExecute(
      con,
      "
      ALTER TABLE analysis.tract2020_psa
      ADD CONSTRAINT tract2020_psa_pkey
      PRIMARY KEY (geoid, year)
      "
    )

    # optional index for year-specific queries
    DBI::dbExecute(
      con,
      "
      CREATE INDEX tract2020_psa_year_idx
      ON analysis.tract2020_psa (year)
      "
    )

  }
)





