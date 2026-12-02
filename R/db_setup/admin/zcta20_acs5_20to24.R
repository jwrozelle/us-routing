# Load Environment ####
# Load libraries
library(tidycensus)
library(data.table)
library(tidyr)
library(iotools)
library(future)
library(future.apply)
library(sf)
library(keyring)
library(DBI)
library(RPostgres)

## Environment variables ####
source("R/functions/db_functions.R")
tunnel_pid <- start_ssh_tunnel()
con <- set_maindb_conn()

# Load data ####
## stateFIPS ####
stateFIPS <- list(
  "AL" = "01",
  "AK" = "02",
  "AZ" = "04",
  "AR" = "05",
  "CA" = "06",
  "CO" = "08",
  "CT" = "09",
  "DE" = "10",
  "DC" = "11",
  "FL" = "12",
  "GA" = "13",
  "HI" = "15",
  "ID" = "16",
  "IL" = "17",
  "IN" = "18",
  "IA" = "19",
  "KS" = "20",
  "KY" = "21",
  "LA" = "22",
  "ME" = "23",
  "MD" = "24",
  "MA" = "25",
  "MI" = "26",
  "MN" = "27",
  "MS" = "28",
  "MO" = "29",
  "MT" = "30",
  "NE" = "31",
  "NV" = "32",
  "NH" = "33",
  "NJ" = "34",
  "NM" = "35",
  "NY" = "36",
  "NC" = "37",
  "ND" = "38",
  "OH" = "39",
  "OK" = "40",
  "OR" = "41",
  "PA" = "42",
  "RI" = "44",
  "SC" = "45",
  "SD" = "46",
  "TN" = "47",
  "TX" = "48",
  "UT" = "49",
  "VT" = "50",
  "VA" = "51",
  "WA" = "53",
  "WV" = "54",
  "WI" = "55",
  "WY" = "56"
)

## zcta_2020_tl.df (for aland) ####
zcta_2020_tl.df <- DBI::dbGetQuery(
  con,
  "
  SELECT zcta_geoid20 AS zcta_GEOID, aland20 AS ALAND
  FROM raw.zcta_2020_tl;
  "
)

zctaACS_long.list <- list()


# for (state_code in names(stateFIPS)) {
  
  # state_code <- "AL"
  
  ## Download data ####
  zctaACS_long.df <- tidycensus::get_acs(
    geography = "zcta",
    survey = "acs5",
    year = 2024,
    # state = state_code,
    geometry = F,
    keep_geo_vars = T,
    variables = c(
      # Race
      total = "B02001_001", # Estimate!!Total:
      white = "B02001_002", # Estimate!!Total:!!White alone
      black = "B02001_003", # Estimate!!Total:!!Black or African American alone
      native = "B02001_004", # Estimate!!Total:!!American Indian and Alaska Native alone
      asian = "B02001_005", # Estimate!!Total:!!Asian alone
      nativeHawaiian = "B02001_006", # B02001_006 Estimate!!Total:!!Native Hawaiian and Other Pacific Islander alone
      B02001_007 = "B02001_007",# Estimate!!Total:!!Some Other Race alone
      B02001_008 = "B02001_008",# Estimate!!Total:!!Two or More Races:
      B02001_009 = "B02001_009",# Estimate!!Total:!!Two or More Races:!!Two races including Some Other Race
      B02001_010 = "B02001_010",# Estimate!!Total:!!Two or More Races:!!Two races excluding Some Other Race, and three or more races
      
      # Hispanic or Latino Origin by Race
      B03002_001 = "B03002_001",  # Estimate!!Total:
      nh_total = "B03002_002",  # Estimate!!Total:!!Not Hispanic or Latino:
      nh_white = "B03002_003",  # Estimate!!Total:!!Not Hispanic or Latino:!!White alone
      nh_black = "B03002_004",  # Estimate!!Total:!!Not Hispanic or Latino:!!Black or African American alone
      nh_native = "B03002_005",  # Estimate!!Total:!!Not Hispanic or Latino:!!American Indian and Alaska Native alone
      nh_asian = "B03002_006",  # Estimate!!Total:!!Not Hispanic or Latino:!!Asian alone
      nh_nativeHawaiian = "B03002_007",  # Estimate!!Total:!!Not Hispanic or Latino:!!Native Hawaiian and Other Pacific Islander alone
      nh_otherRace = "B03002_008",  # Estimate!!Total:!!Not Hispanic or Latino:!!Some other race alone
      nh_twoRaces = "B03002_009",  # Estimate!!Total:!!Not Hispanic or Latino:!!Two or more races:
      nh_twoRaceOther = "B03002_010",  # Estimate!!Total:!!Not Hispanic or Latino:!!Two or more races:!!Two races including Some other race
      nh_threeRaces = "B03002_011",  # Estimate!!Total:!!Not Hispanic or Latino:!!Two or more races:!!Two races excluding Some other race, and three or more races
      hisp_total = "B03002_012",  # Estimate!!Total:!!Hispanic or Latino:
      hisp_white = "B03002_013",  # Estimate!!Total:!!Hispanic or Latino:!!White alone
      hisp_black = "B03002_014",  # Estimate!!Total:!!Hispanic or Latino:!!Black or African American alone
      hisp_native = "B03002_015",  # Estimate!!Total:!!Hispanic or Latino:!!American Indian and Alaska Native alone
      hisp_asian = "B03002_016",  # Estimate!!Total:!!Hispanic or Latino:!!Asian alone
      hisp_nativeHawaiian = "B03002_017",  # Estimate!!Total:!!Hispanic or Latino:!!Native Hawaiian and Other Pacific Islander alone
      hisp_otherRace = "B03002_018",  # Estimate!!Total:!!Hispanic or Latino:!!Some other race alone
      hisp_twoRaces = "B03002_019",  # Estimate!!Total:!!Hispanic or Latino:!!Two or more races:
      hisp_twoRaceOther = "B03002_020",  # Estimate!!Total:!!Hispanic or Latino:!!Two or more races:!!Two races including Some other race
      hisp_threeRace = "B03002_021",  # Estimate!!Total:!!Hispanic or Latino:!!Two or more races:!!Two races excluding Some other race, and three or more races
      
      # Hispanic or Latino Origin
      total2 = "B03003_001", # Estimate!!Total:!!Some Other Race alone
      nonHisp = "B03003_002", # Estimate!!Total:!!Not Hispanic or Latino
      hispanic = "B03003_003", # Estimate!!Total:!!Hispanic or Latino
      
      # Household Size by Vehicles Available
      hhsize_vehicle_total = "B08201_001", # Estimate!!Total: Household Size by Vehicles Available
      hhsize_vehicle_none = "B08201_002", # Estimate!!Total:!!No vehicle available Household Size by Vehicles Available
      hhsize_vehicle_1 = "B08201_003", # Estimate!!Total:!!1 vehicle available Household Size by Vehicles Available
      hhsize_vehicle_2 = "B08201_004", # Estimate!!Total:!!2 vehicles available Household Size by Vehicles Available
      hhsize_vehicle_3 = "B08201_005", # Estimate!!Total:!!3 vehicles available
      hhsize_vehicle_4 = "B08201_006", # Estimate!!Total:!!4 or more vehicles available
      
      # # Estimate!!Median household income in the past 12 months (in 2024 inflation-adjusted dollars)
      # hh_mdIncome_total = "B19013_001", # Median Household Income in the Past 12 Months (in 2024 Inflation-Adjusted Dollars)
      # hh_mdIncome_white = "B19013A_001", # Median Household Income in the Past 12 Months (in 2024 Inflation-Adjusted Dollars) (White Alone Householder)
      # hh_mdIncome_black = "B19013B_001", # Median Household Income in the Past 12 Months (in 2024 Inflation-Adjusted Dollars) (Black or African American Alone Householder)
      # hh_mdIncome_native = "B19013C_001", # Median Household Income in the Past 12 Months (in 2024 Inflation-Adjusted Dollars) (American Indian and Alaska Native Alone Householder)
      # hh_mdIncome_asian = "B19013D_001", # Median Household Income in the Past 12 Months (in 2024 Inflation-Adjusted Dollars) (Asian Alone Householder)
      # hh_mdIncome_nativeHawaiian = "B19013E_001", # Median Household Income in the Past 12 Months (in 2024 Inflation-Adjusted Dollars) (Native Hawaiian and Other Pacific Islander Alone Householder)
      # hh_mdIncome_otherAlone = "B19013F_001", # Median Household Income in the Past 12 Months (in 2024 Inflation-Adjusted Dollars) (Some Other Race Alone Householder)
      # hh_mdIncome_twoMore = "B19013G_001", # Median Household Income in the Past 12 Months (in 2024 Inflation-Adjusted Dollars) (Two or More Races Householder)
      # hh_mdIncome_whiteNonHisp = "B19013H_001", # Median Household Income in the Past 12 Months (in 2024 Inflation-Adjusted Dollars) (White Alone, Not Hispanic or Latino Householder)
      # hh_mdIncome_hispanic = "B19013I_001", # Median Household Income in the Past 12 Months (in 2024 Inflation-Adjusted Dollars) (Hispanic or Latino Householder)
      
      # Poverty
      hh_pvty_total = "B17017_001", # Estimate!!Total: Poverty Status in the Past 12 Months by Household Type by Age of Householder
      hh_pvty_below = "B17017_002", # Estimate!!Total:!!Income in the past 12 months below poverty level: Poverty Status in the Past 12 Months by Household Type by Age of Householder
      
      hh_pvty_total_cbg = "B17010_001",
      hh_pvty_below_cbg = "B17010_002",
      
      hh_pvty_total2 = "B06012_001",
      hh_pvty_below2 = "B06012_002",
      
      hh_pvty_total2_zcta = "B07012_001",
      hh_pvty_below2_zcta = "B07012_002",
      
      
      hh_pvty_total_test = "B08122_001",
      hh_pvty_below_test = "B08122_002", # another disaggregation only available at the zcta level.
      
      hh_pvty_total_jenny = "C17002_001",
      hh_pvty_below_50 = "C17002_002", # income below 0.5 of poverty level
      hh_pvty_below_99 = "C17002_003", # income 0.5 - 0.99 of poverty level
      
      # Health insurance ####
      tot_pop = "B18135_001",
      u19_tot = "B18135_002",
      u19_disab = "B18135_003",
      u19_disab_ins = "B18135_004",
      u19_disab_priv = "B18135_005",
      u19_disab_pub = "B18135_006",
      u19_disab_noins = "B18135_007",
      u19_nodisab = "B18135_008",
      u19_nodisab_ins = "B18135_009",
      u19_nodisab_priv = "B18135_010",
      u19_nodisab_pub = "B18135_011",
      u19_nodisab_noins = "B18135_012",
      a19_64_tot = "B18135_013",
      a19_64_disab = "B18135_014",
      a19_64_disab_ins = "B18135_015",
      a19_64_disab_priv = "B18135_016",
      a19_64_disab_pub = "B18135_017",
      a19_64_disab_noins = "B18135_018",
      a19_64_nodisab = "B18135_019",
      a19_64_nodisab_ins = "B18135_020",
      a19_64_nodisab_priv = "B18135_021",
      a19_64_nodisab_pub = "B18135_022",
      a19_64_nodisab_noins = "B18135_023",
      a65_tot = "B18135_024",
      a65_disab = "B18135_025",
      a65_disab_ins = "B18135_026",
      a65_disab_priv = "B18135_027",
      a65_disab_pub = "B18135_028",
      a65_disab_noins = "B18135_029",
      a65_nodisab = "B18135_030",
      a65_nodisab_ins = "B18135_031",
      a65_nodisab_priv = "B18135_032",
      a65_nodisab_pub = "B18135_033",
      a65_nodisab_noins = "B18135_034",
      
      
      # health insurance total
      healthIns_denominator = "B27001_001", # Health Insurance Coverage Status by Sex by Age
      healthIns_mu6 = "B27001_004", # Estimate!!Total:!!Male:!!Under 6 years:!!With health insurance coverage
      healthIns_m6_18 = "B27001_007", # Estimate!!Total:!!Male:!!6 to 18 years:!!With health insurance coverage
      healthIns_m19_25 = "B27001_010", # Estimate!!Total:!!Male:!!19 to 25 years:!!With health insurance coverage
      healthIns_m26_34 = "B27001_013", # Estimate!!Total:!!Male:!!26 to 34 years:!!With health insurance coverage
      healthIns_m35_44 = "B27001_016", # Estimate!!Total:!!Male:!!35 to 44 years:!!With health insurance coverage
      healthIns_m45_54 = "B27001_019", # Estimate!!Total:!!Male:!!45 to 54 years:!!With health insurance coverage
      healthIns_m55_64 = "B27001_022", # Estimate!!Total:!!Male:!!55 to 64 years:!!With health insurance coverage
      healthIns_m65_74 = "B27001_025", # Estimate!!Total:!!Male:!!65 to 74 years:!!With health insurance coverage
      healthIns_m75 = "B27001_028", # Estimate!!Total:!!Male:!!75 years and over:!!With health insurance coverage
      healthIns_fu6 = "B27001_032", # Estimate!!Total:!!Female:!!Under 6 years:!!With health insurance coverage
      healthIns_f6_18 = "B27001_035", # Estimate!!Total:!!Female:!!6 to 18 years:!!With health insurance coverage
      healthIns_f19_25 = "B27001_038", # Estimate!!Total:!!Female:!!19 to 25 years:!!With health insurance coverage
      healthIns_f26_34 = "B27001_041", # Estimate!!Total:!!Female:!!26 to 34 years:!!With health insurance coverage
      healthIns_f35_44 = "B27001_044", # Estimate!!Total:!!Female:!!35 to 44 years:!!With health insurance coverage
      healthIns_f45_54 = "B27001_047", # Estimate!!Total:!!Female:!!45 to 54 years:!!With health insurance coverage
      healthIns_f55_64 = "B27001_050", # Estimate!!Total:!!Female:!!55 to 64 years:!!With health insurance coverage
      healthIns_f65_74 = "B27001_053", # Estimate!!Total:!!Female:!!65 to 74 years:!!With health insurance coverage
      healthIns_f75 = "B27001_057", # Estimate!!Total:!!Female:!!75 years and over:!!No health insurance coverage
      
      # medicare total
      medicare_denominator = "C27006_001", # Medicare Coverage by Sex by Age
      medicare_mu19 = "C27006_004", # Estimate!!Total:!!Male:!!Under 19 years:!!With Medicare coverage
      medicare_m19_64 = "C27006_007", # Estimate!!Total:!!Male:!!19 to 64 years:!!With Medicare coverage
      medicare_m65 = "C27006_010", # Estimate!!Total:!!Male:!!65 years and over:!!With Medicare coverage
      medicare_fu19 = "C27006_014", # Estimate!!Total:!!Female:!!Under 19 years:
      medicare_f19_64 = "C27006_017", # Estimate!!Total:!!Female:!!19 to 64 years:
      medicare_65 = "C27006_020", # Estimate!!Total:!!Female:!!65 years and over:
      
      # medicaid
      medicaid_denominator = "C27007_001", # Medicaid/Means-Tested Public Coverage by Sex by Age
      medicaid_mu19 = "C27007_004", # Estimate!!Total:!!Male:!!Under 19 years:!!With Medicaid/means-tested public coverage
      medicaid_m19_64 = "C27007_007", # Estimate!!Total:!!Male:!!19 to 64 years:!!With Medicaid/means-tested public coverage
      medicaid_m65 = "C27007_010", # Estimate!!Total:!!Male:!!65 years and over:!!With Medicaid/means-tested public coverage
      medicaid_fu19 = "C27007_014", # Estimate!!Total:!!Female:!!Under 19 years:!!With Medicaid/means-tested public coverage
      medicaid_f19_64 = "C27007_017", # Estimate!!Total:!!Female:!!19 to 64 years:!!With Medicaid/means-tested public coverage
      medicaid_65 = "C27007_020", # Estimate!!Total:!!Female:!!65 years and over:!!With Medicaid/means-tested public coverage
      
      # Age and Sex breakdown (B01001)
      male_total = "B01001_002", # Estimate!!Total:!!Male:
      male_u5 = "B01001_003", # Estimate!!Total:!!Male:!!Under 5 years
      male_5_9 = "B01001_004", # Estimate!!Total:!!Male:!!5 to 9 years
      male_10_14 = "B01001_005", # Estimate!!Total:!!Male:!!10 to 14 years
      male_15_17 = "B01001_006", # Estimate!!Total:!!Male:!!15 to 17 years
      male_18_19 = "B01001_007", # Estimate!!Total:!!Male:!!18 and 19 years
      male_20 = "B01001_008", # Estimate!!Total:!!Male:!!20 years
      male_21 = "B01001_009", # Estimate!!Total:!!Male:!!21 years
      male_22_24 = "B01001_010", # Estimate!!Total:!!Male:!!22 to 24 years
      male_25_29 = "B01001_011", # Estimate!!Total:!!Male:!!25 to 29 years
      male_30_34 = "B01001_012", # Estimate!!Total:!!Male:!!30 to 34 years
      male_35_39 = "B01001_013", # Estimate!!Total:!!Male:!!35 to 39 years
      male_40_44 = "B01001_014", # Estimate!!Total:!!Male:!!40 to 44 years
      male_45_49 = "B01001_015", # Estimate!!Total:!!Male:!!45 to 49 years
      male_50_54 = "B01001_016", # Estimate!!Total:!!Male:!!50 to 54 years
      male_55_59 = "B01001_017", # Estimate!!Total:!!Male:!!55 to 59 years
      male_60_61 = "B01001_018", # Estimate!!Total:!!Male:!!60 and 61 years
      male_62_64 = "B01001_019", # Estimate!!Total:!!Male:!!62 to 64 years
      male_65_66 = "B01001_020", # Estimate!!Total:!!Male:!!65 and 66 years
      male_67_69 = "B01001_021", # Estimate!!Total:!!Male:!!67 to 69 years
      male_70_74 = "B01001_022", # Estimate!!Total:!!Male:!!70 to 74 years
      male_75_79 = "B01001_023", # Estimate!!Total:!!Male:!!75 to 79 years
      male_80_84 = "B01001_024", # Estimate!!Total:!!Male:!!80 to 84 years
      male_85_up = "B01001_025", # Estimate!!Total:!!Male:!!85 years and over
      female_total = "B01001_026", # Estimate!!Total:!!Female:
      female_u5 = "B01001_027", # Estimate!!Total:!!Female:!!Under 5 years
      female_5_9 = "B01001_028", # Estimate!!Total:!!Female:!!5 to 9 years
      female_10_14 = "B01001_029", # Estimate!!Total:!!Female:!!10 to 14 years
      female_15_17 = "B01001_030", # Estimate!!Total:!!Female:!!15 to 17 years
      female_18_19 = "B01001_031", # Estimate!!Total:!!Female:!!18 and 19 years
      female_20 = "B01001_032", # Estimate!!Total:!!Female:!!20 years
      female_21 = "B01001_033", # Estimate!!Total:!!Female:!!21 years
      female_22_24 = "B01001_034", # Estimate!!Total:!!Female:!!22 to 24 years
      female_25_29 = "B01001_035", # Estimate!!Total:!!Female:!!25 to 29 years
      female_30_34 = "B01001_036", # Estimate!!Total:!!Female:!!30 to 34 years
      female_35_39 = "B01001_037", # Estimate!!Total:!!Female:!!35 to 39 years
      female_40_44 = "B01001_038", # Estimate!!Total:!!Female:!!40 to 44 years
      female_45_49 = "B01001_039", # Estimate!!Total:!!Female:!!45 to 49 years
      female_50_54 = "B01001_040", # Estimate!!Total:!!Female:!!50 to 54 years
      female_55_59 = "B01001_041", # Estimate!!Total:!!Female:!!55 to 59 years
      female_60_61 = "B01001_042", # Estimate!!Total:!!Female:!!60 and 61 years
      female_62_64 = "B01001_043", # Estimate!!Total:!!Female:!!62 to 64 years
      female_65_66 = "B01001_044", # Estimate!!Total:!!Female:!!65 and 66 years
      female_67_69 = "B01001_045", # Estimate!!Total:!!Female:!!67 to 69 years
      female_70_74 = "B01001_046", # Estimate!!Total:!!Female:!!70 to 74 years
      female_75_79 = "B01001_047", # Estimate!!Total:!!Female:!!75 to 79 years
      female_80_84 = "B01001_048", # Estimate!!Total:!!Female:!!80 to 84 years
      female_85_up = "B01001_049", # Estimate!!Total:!!Female:!!85 years and over
      
      # Private Health Insurance Status by Sex by Age (B27002)
      privateIns_denominator = "B27002_001", # Estimate!!Total:
      
      # Male with private insurance
      privateIns_m_u6 = "B27002_004", # Estimate!!Total:!!Male:!!Under 6 years:!!With private health insurance
      privateIns_m_6_18 = "B27002_007", # Estimate!!Total:!!Male:!!6 to 18 years:!!With private health insurance
      privateIns_m_19_25 = "B27002_010", # Estimate!!Total:!!Male:!!19 to 25 years:!!With private health insurance
      privateIns_m_26_34 = "B27002_013", # Estimate!!Total:!!Male:!!26 to 34 years:!!With private health insurance
      privateIns_m_35_44 = "B27002_016", # Estimate!!Total:!!Male:!!35 to 44 years:!!With private health insurance
      privateIns_m_45_54 = "B27002_019", # Estimate!!Total:!!Male:!!45 to 54 years:!!With private health insurance
      privateIns_m_55_64 = "B27002_022", # Estimate!!Total:!!Male:!!55 to 64 years:!!With private health insurance
      privateIns_m_65_74 = "B27002_025", # Estimate!!Total:!!Male:!!65 to 74 years:!!With private health insurance
      privateIns_m_75up = "B27002_028", # Estimate!!Total:!!Male:!!75 years and over:!!With private health insurance
      
      # uFemale with private insurance
      privateIns_f_u6 = "B27002_032", # Estimate!!Total:!!Female:!!Under 6 years:!!With private health insurance
      privateIns_f_6_18 = "B27002_035", # Estimate!!Total:!!Female:!!6 to 18 years:!!With private health insurance
      privateIns_f_19_25 = "B27002_038", # Estimate!!Total:!!Female:!!19 to 25 years:!!With private health insurance
      privateIns_f_26_34 = "B27002_041", # Estimate!!Total:!!Female:!!26 to 34 years:!!With private health insurance
      privateIns_f_35_44 = "B27002_044", # Estimate!!Total:!!Female:!!35 to 44 years:!!With private health insurance
      privateIns_f_45_54 = "B27002_047", # Estimate!!Total:!!Female:!!45 to 54 years:!!With private health insurance
      privateIns_f_55_64 = "B27002_050", # Estimate!!Total:!!Female:!!55 to 64 years:!!With private health insurance
      privateIns_f_65_74 = "B27002_053", # Estimate!!Total:!!Female:!!65 to 74 years:!!With private health insurance
      privateIns_f_75up = "B27002_056",  # Estimate!!Total:!!Female:!!75 years and over:!!With private health insurance
      
      # no insurance
      insNone_total = "B27010_001", # Estimate!!Total:
      insNone_u19 = "B27010_017",      # Estimate!!Total:!!Under 19 years:!!No health insurance coverage
      insNone_19_34 = "B27010_033",      # Estimate!!Total:!!19 to 34 years:!!No health insurance coverage
      insNone_35_64 = "B27010_050",      # Estimate!!Total:!!35 to 64 years:!!No health insurance coverage
      insNone_65up = "B27010_066"      # Estimate!!Total:!!65 years and over:!!No health insurance coverage
      
    )
  )
  
  zctaACS_long.df <- st_drop_geometry(zctaACS_long.df)
  
  # return(zctaACS_long.df)
  
  # zctaACS_long.list[[state_code]] <- zctaACS_long.df
  
  # print(paste0("FINISHED ", state_code))
  
# }

# , future.seed = NULL) 

# zctaACS_long.df <- iotools::fdrbind(zctaACS_long.list)


## Pivot wider ####
zctaACS.df <- zctaACS_long.df %>%
  pivot_wider(
    names_from = variable,
    values_from = c(estimate, moe),
    names_glue = "{variable}_{.value}"
  )

zctaACS.df$nh_mixOther_estimate <- rowSums(zctaACS.df[, c("nh_otherRace_estimate", "nh_twoRaces_estimate", "nh_threeRaces_estimate")], na.rm = T)

# Function borrowed from old medicare repository
process_ACS5_ZCTA <- function(acs.df) {
  
  # acs.df <- zctaACS.df
  ## Process data ####
  # Majority race/ethnicity
  #   White
  acs.df$nh_white_prop <- acs.df$nh_white_estimate / acs.df$total_estimate
  acs.df$nh_white_majority <- ifelse(acs.df$nh_white_prop > .50, 1, 0)
  #   Black
  acs.df$nh_black_prop <- acs.df$nh_black_estimate / acs.df$total_estimate
  acs.df$nh_black_majority <- ifelse(acs.df$nh_black_prop > .50, 1, 0)
  #   Native
  acs.df$nh_native_prop <- acs.df$nh_native_estimate / acs.df$total_estimate
  acs.df$nh_native_majority <- ifelse(acs.df$nh_native_prop > .50, 1, 0)
  #   Asian
  acs.df$nh_asian_prop <- acs.df$nh_asian_estimate / acs.df$total_estimate
  acs.df$nh_asian_majority <- ifelse(acs.df$nh_asian_prop > .50, 1, 0)
  #   Native Hawaiian nativeHawaiian
  acs.df$nh_nativeHawaiian_prop <- acs.df$nh_nativeHawaiian_estimate / acs.df$total_estimate
  acs.df$nh_nativeHawaiian_majority <- ifelse(acs.df$nh_nativeHawaiian_prop > .50, 1, 0)
  #   NonHispOther
  acs.df$nh_mixOther_prop <- acs.df$nh_mixOther_estimate / acs.df$total_estimate
  acs.df$nh_mixOther_majority <- ifelse(acs.df$nh_mixOther_prop > .50, 1, 0)
  #   Hispanic
  acs.df$hispanic_prop <- acs.df$hispanic_estimate / acs.df$total_estimate
  acs.df$hispanic_majority <- ifelse(acs.df$hispanic_prop > .50, 1, 0)
  
  #   Native (hawaiian + native)
  acs.df$nh_nativeComb_prop <- (acs.df$nh_nativeHawaiian_estimate + acs.df$nh_native_estimate) / acs.df$total_estimate
  acs.df$nh_nativeComb_majority <- ifelse(acs.df$nh_nativeComb_prop > .50, 1, 0)
  
  
  # raceEth_testPrefix <- c(
  #   "nh_white",
  #   "nh_black",
  #   "nh_native",
  #   "nh_asian",
  #   "nh_nativeHawaiian",
  #   "nh_mixOther",
  #   "hispanic"
  # )
  
  
  # Single variable
  acs.df$raceEth_majority <- NA
  acs.df$raceEth_majority <- ifelse(acs.df$nh_white_majority == 1, "nh_white", acs.df$raceEth_majority)
  acs.df$raceEth_majority <- ifelse(acs.df$nh_black_majority  == 1, "nh_black", acs.df$raceEth_majority)
  acs.df$raceEth_majority <- ifelse(acs.df$nh_native_majority  == 1, "nh_native", acs.df$raceEth_majority)
  acs.df$raceEth_majority <- ifelse(acs.df$nh_asian_majority == 1, "nh_asian", acs.df$raceEth_majority)
  acs.df$raceEth_majority <- ifelse(acs.df$nh_nativeHawaiian_majority == 1, "nh_nativeHawaiian", acs.df$raceEth_majority)
  acs.df$raceEth_majority <- ifelse(acs.df$nh_mixOther_majority == 1, "nh_mixOther", acs.df$raceEth_majority)
  acs.df$raceEth_majority <- ifelse(acs.df$hispanic_majority  == 1, "hispanic", acs.df$raceEth_majority)
  # diverse
  acs.df$raceEth_majority <- ifelse(is.na(acs.df$raceEth_majority) & 
                                      rowSums(acs.df[,
                                                     c("nh_white_prop", 
                                                       "nh_black_prop", 
                                                       "nh_native_prop",
                                                       "nh_asian_prop",
                                                       "nh_nativeHawaiian_prop",
                                                       "nh_mixOther_prop",
                                                       "hispanic_prop")
                                      ], na.rm = T) > 0.5, "no majority", acs.df$raceEth_majority)
  
  acs.df$raceEth_majority <- ifelse(is.na(acs.df$raceEth_majority) & 
                                      rowSums(acs.df[,
                                                     c("nh_white_prop", 
                                                       "nh_black_prop", 
                                                       "nh_native_prop",
                                                       "nh_asian_prop",
                                                       "nh_nativeHawaiian_prop",
                                                       "nh_mixOther_prop",
                                                       "hispanic_prop")
                                      ], na.rm = T) <= 0.5, "other majority", acs.df$raceEth_majority)
  
  
  # majority strength
  acs.df$majorityStrength <- NA
  # first get the largest one
  acs.df$majorityStrength <- do.call(pmax, acs.df[, c("nh_white_prop", 
                                                      "nh_black_prop", 
                                                      "nh_native_prop",
                                                      "nh_asian_prop",
                                                      "nh_nativeHawaiian_prop",
                                                      "nh_mixOther_prop",
                                                      "hispanic_prop")])
  # # non proportion of non-white, non-hispanic, non-asian, non-black
  # acs.df$majorityStrength <- ifelse(acs.df$raceEth_majority == "other majority", (acs.df$total_estimate - (acs.df$white_estimate + acs.df$black_estimate + acs.df$asian_estimate + acs.df$hispanic_estimate)) / acs.df$total_estimate, acs.df$majorityStrength)
  
  
  # Single variable
  acs.df$raceEth_majority_native <- NA
  acs.df$raceEth_majority_native <- ifelse(acs.df$nh_white_majority == 1, "nh_white", acs.df$raceEth_majority_native)
  acs.df$raceEth_majority_native <- ifelse(acs.df$nh_black_majority  == 1, "nh_black", acs.df$raceEth_majority_native)
  acs.df$raceEth_majority_native <- ifelse(acs.df$nh_asian_majority == 1, "nh_asian", acs.df$raceEth_majority_native)
  acs.df$raceEth_majority_native <- ifelse(acs.df$nh_mixOther_majority == 1, "nh_mixOther", acs.df$raceEth_majority_native)
  acs.df$raceEth_majority_native <- ifelse(acs.df$nh_nativeComb_majority == 1, "nh_native", acs.df$raceEth_majority_native)
  acs.df$raceEth_majority_native <- ifelse(acs.df$hispanic_majority  == 1, "hispanic", acs.df$raceEth_majority_native)
  
  # diverse
  acs.df$raceEth_majority_native <- ifelse(is.na(acs.df$raceEth_majority_native) & 
                                             rowSums(acs.df[,
                                                            c("nh_white_prop", 
                                                              "nh_black_prop", 
                                                              "nh_asian_prop",
                                                              "nh_mixOther_prop",
                                                              "nh_nativeComb_prop",
                                                              "hispanic_prop")
                                             ], na.rm = T) > 0.5, "no majority", acs.df$raceEth_majority_native)
  
  acs.df$raceEth_majority_native <- ifelse(is.na(acs.df$raceEth_majority_native) & 
                                             rowSums(acs.df[,
                                                            c("nh_white_prop", 
                                                              "nh_black_prop", 
                                                              "nh_asian_prop",
                                                              "nh_mixOther_prop",
                                                              "nh_nativeComb_prop",
                                                              "hispanic_prop")
                                             ], na.rm = T) <= 0.5, "other majority", acs.df$raceEth_majority_native)
  
  
  
  # majority strength
  acs.df$majorityStrength_native <- NA
  # first get the largest one
  acs.df$majorityStrength_native <- do.call(pmax, acs.df[, c("nh_white_prop", 
                                                             "nh_black_prop", 
                                                             "nh_asian_prop",
                                                             "nh_mixOther_prop",
                                                             "nh_nativeComb_prop",
                                                             "hispanic_prop")])
  
  # diversity strength calculated as 1 - the largest group
  acs.df$majorityStrength_native <- ifelse(acs.df$raceEth_majority_native == "no majority", 1 - acs.df$majorityStrength_native, acs.df$majorityStrength_native)
  
  # Single variable
  acs.df$raceEth_majority_3 <- NA
  acs.df$raceEth_majority_3 <- ifelse(acs.df$nh_white_majority == 1, "nh_white", acs.df$raceEth_majority_3)
  acs.df$raceEth_majority_3 <- ifelse(acs.df$nh_black_majority  == 1, "nh_black", acs.df$raceEth_majority_3)
  acs.df$raceEth_majority_3 <- ifelse(acs.df$nh_asian_majority == 1, "nh_asian", acs.df$raceEth_majority_3)
  # acs.df$raceEth_majority_3 <- ifelse(acs.df$nh_mixOther_majority == 1, "nh_mixOther", acs.df$raceEth_majority_3)
  acs.df$raceEth_majority_3 <- ifelse(acs.df$nh_nativeComb_majority == 1, "nh_native", acs.df$raceEth_majority_3)
  acs.df$raceEth_majority_3 <- ifelse(acs.df$hispanic_majority  == 1, "hispanic", acs.df$raceEth_majority_3)
  
  # diverse
  acs.df$raceEth_majority_3 <- ifelse(is.na(acs.df$raceEth_majority_3) & 
                                             rowSums(acs.df[,
                                                            c("nh_white_prop", 
                                                              "nh_black_prop", 
                                                              "nh_asian_prop",
                                                              "nh_mixOther_prop",
                                                              "nh_nativeComb_prop",
                                                              "hispanic_prop")
                                             ], na.rm = T) > 0.5, "no majority", acs.df$raceEth_majority_3)
  
  acs.df$raceEth_majority_3 <- ifelse(is.na(acs.df$raceEth_majority_3) & 
                                             rowSums(acs.df[,
                                                            c("nh_white_prop", 
                                                              "nh_black_prop", 
                                                              "nh_asian_prop",
                                                              "nh_mixOther_prop",
                                                              "nh_nativeComb_prop",
                                                              "hispanic_prop")
                                             ], na.rm = T) <= 0.5, "no majority", acs.df$raceEth_majority_3)
  
  acs.df$raceEth_majority_3 <- ifelse(acs.df$nh_mixOther_majority == 1, "no majority", acs.df$raceEth_majority_3)
  
  
  
  # majority strength
  acs.df$majorityStrength_3 <- NA
  # first get the largest one
  acs.df$majorityStrength_3 <- do.call(pmax, acs.df[, c("nh_white_prop", 
                                                             "nh_black_prop", 
                                                             "nh_asian_prop",
                                                             "nh_mixOther_prop",
                                                             "nh_nativeComb_prop",
                                                             "hispanic_prop")])
  
  # diversity strength calculated as 1 - the largest group
  acs.df$majorityStrength_3 <- ifelse(acs.df$raceEth_majority_3 == "no majority", 1 - acs.df$majorityStrength_3, acs.df$majorityStrength_3)
  
  # Age 65 and over calculations
  acs.df$male_65up_count <- rowSums(acs.df[, c(
    "male_65_66_estimate",
    "male_67_69_estimate",
    "male_70_74_estimate",
    "male_75_79_estimate",
    "male_80_84_estimate",
    "male_85_up_estimate"
  )], na.rm = TRUE)
  
  acs.df$female_65up_count <- rowSums(acs.df[, c(
    "female_65_66_estimate",
    "female_67_69_estimate",
    "female_70_74_estimate",
    "female_75_79_estimate",
    "female_80_84_estimate",
    "female_85_up_estimate"
  )], na.rm = TRUE)
  
  acs.df$total_65up_count <- acs.df$male_65up_count + acs.df$female_65up_count
  
  
  # Medicare totals and percentages
  acs.df$medicare_total_count <- rowSums(acs.df[, c(
    "medicare_mu19_estimate",   # Male under 19
    "medicare_m19_64_estimate", # Male 19–64
    "medicare_m65_estimate",    # Male 65+
    "medicare_fu19_estimate",   # Female under 19
    "medicare_f19_64_estimate", # Female 19–64
    "medicare_65_estimate"      # Female 65+
  )], na.rm = TRUE)
  
  acs.df$medicare_total_prop <- acs.df$medicare_total_count / acs.df$medicare_denominator_estimate
  
  # Medicaid totals and percentages
  acs.df$medicaid_total_count <- rowSums(acs.df[, c(
    "medicaid_mu19_estimate",   # Male under 19
    "medicaid_m19_64_estimate", # Male 19–64
    "medicaid_m65_estimate",    # Male 65+
    "medicaid_fu19_estimate",   # Female under 19
    "medicaid_f19_64_estimate", # Female 19–64
    "medicaid_65_estimate"      # Female 65+
  )], na.rm = TRUE)
  
  acs.df$medicaid_percent <- acs.df$medicaid_total_count / acs.df$medicaid_denominator_estimate
  
  # Optional: Combined public insurance (may double-count dual eligibles)
  acs.df$public_insurance_total_count <- acs.df$medicare_total_count + acs.df$medicaid_total_count
  acs.df$public_insurance_prop <- acs.df$public_insurance_total_count / acs.df$total_estimate
  
  # Private insurance totals and percentages
  acs.df$privateIns_total_count <- rowSums(acs.df[, c(
    "privateIns_m_u6_estimate",     # Male: Under 6 years
    "privateIns_m_6_18_estimate",   # Male: 6 to 18 years
    "privateIns_m_19_25_estimate",  # Male: 19 to 25 years
    "privateIns_m_26_34_estimate",  # Male: 26 to 34 years
    "privateIns_m_35_44_estimate",  # Male: 35 to 44 years
    "privateIns_m_45_54_estimate",  # Male: 45 to 54 years
    "privateIns_m_55_64_estimate",  # Male: 55 to 64 years
    "privateIns_m_65_74_estimate",  # Male: 65 to 74 years
    "privateIns_m_75up_estimate",   # Male: 75 years and over
    "privateIns_f_u6_estimate",     # Female: Under 6 years
    "privateIns_f_6_18_estimate",   # Female: 6 to 18 years
    "privateIns_f_19_25_estimate",  # Female: 19 to 25 years
    "privateIns_f_26_34_estimate",  # Female: 26 to 34 years
    "privateIns_f_35_44_estimate",  # Female: 35 to 44 years
    "privateIns_f_45_54_estimate",  # Female: 45 to 54 years
    "privateIns_f_55_64_estimate",  # Female: 55 to 64 years
    "privateIns_f_65_74_estimate",  # Female: 65 to 74 years
    "privateIns_f_75up_estimate"    # Female: 75 years and over
  )], na.rm = TRUE)
  
  acs.df$privateIns_prop <- acs.df$privateIns_total_count / acs.df$privateIns_denominator_estimate
  
  # no insurance
  acs.df$insNone_count <- acs.df$insNone_u19_estimate + acs.df$insNone_19_34_estimate + acs.df$insNone_35_64_estimate + acs.df$insNone_65up_estimate 
  acs.df$insNone_prop <- acs.df$insNone_count / acs.df$insNone_total_estimate
  
  
  
  
  return(acs.df)
}


# Majority race/ethnicity
zctaACS.df <- process_ACS5_ZCTA(zctaACS.df)

# how dark to shade?
zctaACS.df$raceEth_majority_alpha <- zctaACS.df$majorityStrength - 0.3

# Proportion car ownership
zctaACS.df$hhVehicle_pct <- 1 - (zctaACS.df$hhsize_vehicle_none_estimate / zctaACS.df$hhsize_vehicle_total_estimate)

zctaACS.df$hhVehicle_percentile <- cut(zctaACS.df$hhVehicle_pct, quantile(zctaACS.df$hhVehicle_pct, probs = c(0, 0.5,0.1, 1), na.rm = T), labels = c("5th percentile", "10th percentile", ">10th"))

# Jenny's calculation (this used to be "low-income zcta align")
zctaACS.df$lowIncome_zcta <- ifelse(((zctaACS.df$hh_pvty_below_50_estimate + zctaACS.df$hh_pvty_below_99_estimate) / zctaACS.df$hh_pvty_total_jenny_estimate) >= 0.2, 1, 0)

sqm_to_sqmi <- 2.58998811e+6

zcta_2020.df <- zctaACS.df


# get tigerlines data
zcta_2020.df <- merge(zcta_2020.df, zcta_2020_tl.df, all.x = T, all.y = F, by.x = "GEOID", by.y = "zcta_geoid")
# zcta_2020.df <- merge(zcta_2020.df, zcta_2020_tl.df[,c("GEOID", "AREALAND")], all.x = T, all.y = F, by.x = "GEOID", by.y = "GEOID")

# Calculate area in square miles
# zcta_2020.df$area_sqmi <- zcta_2020.df$AREALAND / sqm_to_sqmi
zcta_2020.df$area_sqmi <- zcta_2020.df$aland / sqm_to_sqmi

# Calculate population density (people per square mile)
zcta_2020.df$popDens_sqmi <- zcta_2020.df$total_estimate / zcta_2020.df$area_sqmi

# Classification
zcta_2020.df$dev_class <- NA
zcta_2020.df$dev_class <- ifelse(zcta_2020.df$popDens_sqmi > 3000, "urban", zcta_2020.df$dev_class)
zcta_2020.df$dev_class <- ifelse(zcta_2020.df$popDens_sqmi < 1000, "rural", zcta_2020.df$dev_class)
zcta_2020.df$dev_class <- ifelse(zcta_2020.df$popDens_sqmi >= 1000 & zcta_2020.df$popDens_sqmi <= 3000, "suburban", zcta_2020.df$dev_class)

# Calculate totals for private, public, and no insurance
zcta_2020.df <- zcta_2020.df %>%
  dplyr::mutate(
    # Total with private health insurance
    count_privIns = 
      u19_disab_priv_estimate + 
      u19_nodisab_priv_estimate + 
      a19_64_disab_priv_estimate + 
      a19_64_nodisab_priv_estimate + 
      a65_disab_priv_estimate + 
      a65_nodisab_priv_estimate,
    
    # Total with public health insurance
    count_pubIns = 
      u19_disab_pub_estimate + 
      u19_nodisab_pub_estimate + 
      a19_64_disab_pub_estimate + 
      a19_64_nodisab_pub_estimate + 
      a65_disab_pub_estimate + 
      a65_nodisab_pub_estimate,
    
    # Total with no health insurance
    count_noIns = 
      u19_disab_noins_estimate + 
      u19_nodisab_noins_estimate + 
      a19_64_disab_noins_estimate + 
      a19_64_nodisab_noins_estimate + 
      a65_disab_noins_estimate + 
      a65_nodisab_noins_estimate
  )

zcta_2020.df$ins_ratio <- zcta_2020.df$count_privIns / zcta_2020.df$count_pubIns

setnames(zcta_2020.df, "GEOID", "zcta_geoid20")
og_names <- names(zcta_2020.df)
clean_names <- janitor::make_clean_names(og_names)

setnames(zcta_2020.df, og_names, clean_names)


# Write this to the database (overwrite if it already exists) ####
DBI::dbWithTransaction( # safety wrapper: either everything is run, or nothing.
  con, {
    DBI::dbExecute(con, "DROP TABLE IF EXISTS admin.zcta_attributes_acs5_20to24 CASCADE;")

    DBI::dbWriteTable(
      con,
      name = DBI::Id(schema = "admin", table = "zcta_attributes_acs5_20to24"),
      value = zcta_2020.df,
      row.names = FALSE,
      overwrite = TRUE
    )

    # set primary key to GEOID
    DBI::dbExecute(
      con,
      '
      ALTER TABLE admin.zcta_attributes_acs5_20to24
      ADD CONSTRAINT zcta_attributes_acs5_20to24_pkey
      PRIMARY KEY ("zcta_geoid20"),
      ADD CONSTRAINT zcta_attributes_acs5_20to24_zcta_fk
      FOREIGN KEY (zcta_geoid20)
      REFERENCES ref.zcta_geoid20 (zcta_geoid20);
      '
    )

  })



close_ssh_tunnel(tunnel_pid)
DBI::dbDisconnect(con)


