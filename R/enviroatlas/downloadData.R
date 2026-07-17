library(curl)
library(fs)

scratch_dir <- Sys.getenv("SCRATCH_DIR")

enviroatlas_dir <- file.path(scratch_dir, "Data", "Geo", "USA", "enviroatlas")

if (!dir.exists(enviroatlas_dir)) {
  dir_create(enviroatlas_dir)
}


# Continental US
url <- "https://enviroatlas.epa.gov/download/2020_Dasymetric_Population_CONUS_V1_1.zip"

zip_file <- file.path(enviroatlas_dir, basename(url))

curl_download(
  url = url,
  destfile = zip_file,
  quiet = FALSE
)

library(fs)

# unzip_dir <- file.path(enviroatlas_dir, "unzipped")
# dir_create(unzip_dir)

unzip(zip_file, exdir = nviroatlas_dir)

raster_files <- dir_ls(
  enviroatlas_dir,
  recurse = TRUE,
  regexp = "\\.(tif|tiff|img)$",
  ignore.case = TRUE
)

# Alaska
url <- "https://enviroatlas.epa.gov/download/Dasymetric_Population_AK_2020_V1.tif.zip"

zip_file <- file.path(enviroatlas_dir, basename(url))

curl_download(
  url = url,
  destfile = zip_file,
  quiet = FALSE
)

library(fs)

# unzip_dir <- file.path(enviroatlas_dir, "unzipped")
# dir_create(unzip_dir)

unzip(zip_file, exdir = enviroatlas_dir)

raster_files <- dir_ls(
  enviroatlas_dir,
  recurse = TRUE,
  regexp = "\\.(tif|tiff|img)$",
  ignore.case = TRUE
)

# Hawaii 2020
url <- "https://enviroatlas.epa.gov/download/Dasymetric_Population_HI_2020_V1.tif.zip"
zip_file <- file.path(enviroatlas_dir, basename(url))

curl_download(
  url = url,
  destfile = zip_file,
  quiet = FALSE
)

library(fs)

unzip(zip_file, exdir = enviroatlas_dir)

raster_files <- dir_ls(
  enviroatlas_dir,
  recurse = TRUE,
  regexp = "\\.(tif|tiff|img)$",
  ignore.case = TRUE
)

# Puerto Rico
url <- "https://enviroatlas.epa.gov/download/Dasymetric_Population_PR_2020_V1.tif.zip"
zip_file <- file.path(enviroatlas_dir, basename(url))

curl_download(
  url = url,
  destfile = zip_file,
  quiet = FALSE
)

library(fs)

unzip(zip_file, exdir = enviroatlas_dir)

raster_files <- dir_ls(
  enviroatlas_dir,
  recurse = TRUE,
  regexp = "\\.(tif|tiff|img)$",
  ignore.case = TRUE
)

# US Virgin Islands
url <- "https://enviroatlas.epa.gov/download/Dasymetric_Population_VI_2020_V1.zip"
zip_file <- file.path(enviroatlas_dir, basename(url))

curl_download(
  url = url,
  destfile = zip_file,
  quiet = FALSE
)

library(fs)

unzip(zip_file, exdir = enviroatlas_dir)

raster_files <- dir_ls(
  enviroatlas_dir,
  recurse = TRUE,
  regexp = "\\.(tif|tiff|img)$",
  ignore.case = TRUE
)


