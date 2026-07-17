source("R/setup.R")

library(httr2)

url <- paste0(
  Sys.getenv("OSRM_URL", "http://127.0.0.1:5000"),
  "/route/v1/driving/",
  "-118.2437,34.0522;",
  "-118.4912,34.0195",
  "?overview=false"
)

resp <- request(url) |> req_perform()

stopifnot(resp_status(resp) == 200)
stopifnot(resp_body_json(resp)$code == "Ok")

message("OSRM smoke test passed.")


library(sf)
library(osrm)

# options(
#   osrm.server = "http://127.0.0.1:5000/",
#   osrm.profile = "driving"
# )

pts <- data.frame(
  id = paste0("p", 1:5),
  lon = c(-118.2437, -118.25, -118.30, -118.40, -118.4912),
  lat = c(34.0522, 34.05, 34.04, 34.02, 34.0195)
)

pts_sf <- st_as_sf(
  pts,
  coords = c("lon", "lat"),
  crs = 4326,
  remove = FALSE
)

m <- osrmTable(src = pts_sf, dst = pts_sf)

str(m)
m$durations

# Random isochrone

origin <- data.frame(
  id = "dtla",
  lon = -118.2437,
  lat = 34.0522
)

arlington.place <- data.frame(
  id = "dc_home",
  lon = -77.079191,
  lat = 38.889349
)

origin_sf <- st_as_sf(
  origin,
  coords = c("lon", "lat"),
  crs = 4326,
  remove = FALSE
)

arlington_sf <- st_as_sf(
  arlington.place,
  coords = c("lon", "lat"),
  crs = 4326,
  remove = FALSE
)

# Draw 5, 10, 15, 20, 25, 30 minute driving isochrones
iso <- osrmIsochrone(
  loc = arlington_sf,
  breaks = seq(0, 30, by = 5),
  # breaks = 10,
  n=50000,
  osrm.profile = "foot"
)

# Inspect result
print(iso)
names(iso)
st_geometry_type(iso)

library(tmap)
tmap_mode("view")

tm_shape(iso) +
  tm_polygons(
    col = "isomax",
    alpha = 0.45,
    border.col = "white",
    title = "Drive time, minutes"
  ) +
  tm_shape(arlington_sf) +
  tm_symbols(
    size = 0.08,
    col = "red"
  )


