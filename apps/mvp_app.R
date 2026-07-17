# Libraries ####

library(shiny)
library(bslib)
library(DBI)
library(RPostgres)
library(sf)
library(mapgl)
library(keyring)


# DB connection ####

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


# Helpers ####

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}


read_sf_wkb <- function(con, sql, params = NULL, crs = 4326) {
  if (is.null(params) || length(params) == 0) {
    df <- DBI::dbGetQuery(con, sql)
  } else {
    df <- DBI::dbGetQuery(con, sql, params = params)
  }
  
  if (nrow(df) == 0) {
    df$geom <- sf::st_sfc(crs = crs)
    
    return(sf::st_as_sf(df, sf_column_name = "geom", crs = crs))
  }
  
  geom <- sf::st_as_sfc(df$geom, EWKB = TRUE)
  sf::st_crs(geom) <- crs
  
  df$geom <- geom
  
  sf::st_as_sf(df, sf_column_name = "geom", crs = crs)
}


valid_bbox <- function(bbox) {
  !is.null(bbox) &&
    all(c("xmin", "ymin", "xmax", "ymax") %in% names(bbox)) &&
    all(is.finite(unlist(bbox[c("xmin", "ymin", "xmax", "ymax")])))
}


empty_polys <- function() {
  sf::st_sf(
    tract_geoid = character(),
    year = integer(),
    psa_status = character(),
    pw_pharshort = numeric(),
    effect_type = character(),
    ncpdp_id = character(),
    geom = sf::st_sfc(crs = 4326)
  )
}


empty_points <- function() {
  sf::st_sf(
    year = integer(),
    ncpdp_id = character(),
    addresskey = character(),
    name = character(),
    legal_business_name = character(),
    store_number = character(),
    physical_location_county_parish = character(),
    new_psa_tracts = numeric(),
    worse_psa_tracts = numeric(),
    cap_type = character(),
    geom = sf::st_sfc(crs = 4326)
  )
}

psa_status_col <- function(year) {
  paste0("psa_status_", as.integer(year))
}


psa_tooltip <- function(year) {
  paste0(
    "{tract_geoid}<br>",
    "Year: ", as.integer(year), "<br>",
    "Status: {", psa_status_col(year), "}"
  )
}


psa_fill_expr <- function(year) {
  match_expr(
    column = psa_status_col(year),
    values = c("Shortage", "Not shortage", "No data"),
    stops = c("#b2182b", "#abc747", "#e6e6e6"),
    default = "#e6e6e6"
  )
}


# Database queries ####

query_tracts <- function(con) {
  year_cols <- unlist(
    lapply(2010:2024, function(y) {
      c(
        paste0("psa_status_", y),
        paste0("pw_pharshort_", y),
        paste0("total_psa_", y),
        paste0("pop_in_pharshort_", y),
        paste0("pharmdist_popweight_", y)
      )
    })
  )
  
  year_cols_sql <- paste(year_cols, collapse = ",\n      ")
  
  sql <- glue::glue("
    SELECT
      tract_geoid,

      tract_name,
      total_pop,
      race_eth_majority,
      race_eth_majority_3,
      majority_strength,
      low_income_tract,
      hh_vehicle_pct,
      dev_class,
      medicaid_percent,
      ins_none_prop,
      area_sqmi,
      popdens_sqmi,

      {year_cols_sql},

      geom_wkb AS geom
    FROM app.tract20_psa_map_wide;
  ")
  
  read_sf_wkb(con, sql)
}


query_cap_points <- function(con, year, bbox) {
  sql <- "
    SELECT
      year,
      ncpdp_id,
      addresskey,
      COALESCE(name, legal_business_name, ncpdp_id) AS name,
      legal_business_name,
      store_number,
      physical_location_county_parish,
      new_psa_tracts,
      worse_psa_tracts,
      is_new_psa_cap,
      is_worse_psa_cap,
      CASE
        WHEN is_new_psa_cap AND is_worse_psa_cap THEN 'new_and_worse'
        WHEN is_new_psa_cap THEN 'new_psa'
        WHEN is_worse_psa_cap THEN 'worse_psa'
        ELSE 'other'
      END AS cap_type,
      ST_AsEWKB(geom) AS geom
    FROM app.cap_pharmacy_points
    WHERE year = $1
      AND geom && ST_MakeEnvelope($2, $3, $4, $5, 4326);
  "
  
  read_sf_wkb(
    con,
    sql,
    params = list(
      year,
      bbox$xmin,
      bbox$ymin,
      bbox$xmax,
      bbox$ymax
    )
  )
}


query_affected_tracts <- function(con, year, ncpdp_id) {
  sql <- "
    SELECT
      a.year,
      a.ncpdp_id,
      a.effect_type,
      g.tract_geoid,
      ST_AsEWKB(g.geom) AS geom
    FROM app.cap_affected_tracts a
    JOIN app.tract20_geom g
      ON g.tract_geoid = a.tract_geoid
    WHERE a.year = $1
      AND a.ncpdp_id = $2
    ORDER BY
      a.effect_type,
      g.tract_geoid;
  "
  
  read_sf_wkb(
    con,
    sql,
    params = list(year, ncpdp_id)
  )
}


# Local cache for national tract layer ####

cache_dir <- file.path(
  Sys.getenv("SCRATCH_DIR", unset = "/tmp"),
  "pharmacy_app_cache"
)

dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

tract_cache_version <- "tract20_psa_map_wide_v1"

tract_cache_file <- file.path(
  cache_dir,
  paste0(tract_cache_version, ".rds")
)


get_tracts_cached <- local({
  tracts_mem <- NULL
  
  function(con, refresh = FALSE) {
    if (!refresh && !is.null(tracts_mem)) {
      message("Using tract layer from memory cache.")
      return(tracts_mem)
    }
    
    if (!refresh && file.exists(tract_cache_file)) {
      message("Reading tract layer from RDS cache: ", tract_cache_file)
      
      t1 <- Sys.time()
      tracts_mem <<- readRDS(tract_cache_file)
      t2 <- Sys.time()
      
      message(
        "Cached tracts: ",
        nrow(tracts_mem),
        " in ",
        round(as.numeric(t2 - t1, units = "secs"), 2),
        " sec; size = ",
        round(as.numeric(object.size(tracts_mem)) / 1024^2, 1),
        " MB"
      )
      
      return(tracts_mem)
    }
    
    message("Tract cache miss: querying PostGIS.")
    
    t1 <- Sys.time()
    tracts_mem <<- query_tracts(con)
    t2 <- Sys.time()
    
    message(
      "Queried tracts: ",
      nrow(tracts_mem),
      " in ",
      round(as.numeric(t2 - t1, units = "secs"), 2),
      " sec; size = ",
      round(as.numeric(object.size(tracts_mem)) / 1024^2, 1),
      " MB"
    )
    
    message("Writing tract cache: ", tract_cache_file)
    saveRDS(tracts_mem, tract_cache_file, compress = FALSE)
    
    tracts_mem
  }
})


# UI ####

ui <- page_sidebar(
  title = "Pharmacy shortage explorer",
  
  sidebar = sidebar(
    width = 330,
    
    sliderInput(
      inputId = "year",
      label = "Year",
      min = 2010,
      max = 2024,
      value = 2024,
      step = 1,
      sep = "",
      ticks = TRUE
    ),
    
    helpText(
      "Click a CAP pharmacy point to highlight tracts that would become new or worse pharmacy shortage areas."
    ),
    
    hr(),
    h5("Selected CAP"),
    verbatimTextOutput("selected_cap"),
    
    hr(),
    h5("Affected tracts"),
    verbatimTextOutput("affected_summary")
  ),
  
  card(
    full_screen = TRUE,
    
    tags$head(
      tags$style(HTML("
        #map_wrap {
          position: relative;
        }

        #map_loading_overlay {
          position: absolute;
          inset: 0;
          z-index: 9999;
          background: rgba(255, 255, 255, 0.82);
          display: flex;
          align-items: center;
          justify-content: center;
          flex-direction: column;
          font-family: system-ui, -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif;
          color: #333333;
        }

        .map_spinner {
          width: 42px;
          height: 42px;
          border: 5px solid rgba(0, 0, 0, 0.15);
          border-top-color: rgba(0, 0, 0, 0.65);
          border-radius: 50%;
          animation: map_spin 0.8s linear infinite;
          margin-bottom: 12px;
        }

        .map_loading_text {
          font-size: 17px;
          font-weight: 600;
        }

        @keyframes map_spin {
          to {
            transform: rotate(360deg);
          }
        }
      "))
    ),
    
    div(
      id = "map_wrap",
      
      maplibreOutput("map", height = "800px"),
      
      div(
        id = "map_loading_overlay",
        div(class = "map_spinner"),
        div(
          class = "map_loading_text",
          "Loading map..."
        )
      )
    )
  )
)


# Server ####

server <- function(input, output, session) {
  selected_cap <- reactiveVal(NULL)
  affected_sf <- reactiveVal(empty_polys())
  
  default_bbox <- list(
    xmin = -125,
    ymin = 24,
    xmax = -66,
    ymax = 50
  )
  
  current_bbox <- reactive({
    bbox <- input$map_bbox
    
    if (valid_bbox(bbox)) bbox else default_bbox
  })
  
  bbox_debounced <- debounce(current_bbox, millis = 700)
  
  
  ## Base map: national tracts loaded once ####
  
  output$map <- renderMaplibre({
    initial_year <- 2024

    message("Rendering map: loading national tract source...")

    t1 <- Sys.time()
    tracts0 <- get_tracts_cached(con)
    t2 <- Sys.time()
    
    message(
      "Tracts: ",
      nrow(tracts0),
      " in ",
      round(as.numeric(t2 - t1, units = "secs"), 2),
      " sec; size = ",
      round(as.numeric(object.size(tracts0)) / 1024^2, 1),
      " MB"
    )
    
    maplibre(
      style = carto_style("positron"),
      center = c(-98.5, 39.8),
      zoom = 3.4
    ) |>
      add_navigation_control() |>
      add_scale_control() |>
      add_fill_layer(
        id = "tracts",
        source = tracts0,
        fill_color = psa_fill_expr(initial_year),
        fill_opacity = 0.55,
        fill_outline_color = "rgba(255, 255, 255, 0.35)",
        tooltip = psa_tooltip(initial_year)
      ) |>
      add_fill_layer(
        id = "affected_tracts",
        source = empty_polys(),
        fill_color = match_expr(
          column = "effect_type",
          values = c("new_psa", "worse_psa"),
          stops = c("#2166ac", "#f4a582"),
          default = "#cccccc"
        ),
        fill_opacity = 0.60
      ) |>
      add_line_layer(
        id = "affected_tract_outlines",
        source = empty_polys(),
        line_color = match_expr(
          column = "effect_type",
          values = c("new_psa", "worse_psa"),
          stops = c("#053061", "#b35806"),
          default = "#333333"
        ),
        line_width = 3
      ) |>
      add_circle_layer(
        id = "cap_points",
        source = empty_points(),
        circle_color = match_expr(
          column = "cap_type",
          values = c("new_psa", "worse_psa", "new_and_worse"),
          stops = c("#2166ac", "#f4a582", "#762a83"),
          default = "#666666"
        ),
        circle_radius = 5,
        circle_opacity = 0.85,
        circle_stroke_color = "#ffffff",
        circle_stroke_width = 1,
        tooltip = paste0(
          "{name}<br>",
          "NCPDP: {ncpdp_id}<br>",
          "New PSA tracts: {new_psa_tracts}<br>",
          "Worse PSA tracts: {worse_psa_tracts}"
        )
      ) |>
      htmlwidgets::onRender("
        function(el, x) {
          const overlay = document.getElementById('map_loading_overlay');

          if (!overlay) {
            return;
          }

          function hideOverlay() {
            overlay.style.display = 'none';
          }

          function getMap() {
            const widget = HTMLWidgets.find('#' + el.id);

            const candidates = [
              this,
              el.map,
              el._map,
              widget,
              widget && widget.map,
              widget && widget.getMap && widget.getMap()
            ];

            for (const candidate of candidates) {
              if (
                candidate &&
                typeof candidate.once === 'function' &&
                typeof candidate.on === 'function'
              ) {
                return candidate;
              }
            }

            return null;
          }

          function waitForMap(tries) {
            const map = getMap.call(this);

            if (!map) {
              if (tries < 100) {
                setTimeout(() => waitForMap.call(this, tries + 1), 100);
              } else {
                hideOverlay();
              }

              return;
            }

            if (
              typeof map.loaded === 'function' &&
              map.loaded() &&
              (
                typeof map.areTilesLoaded !== 'function' ||
                map.areTilesLoaded()
              )
            ) {
              window.requestAnimationFrame(hideOverlay);
            } else {
              map.once('idle', hideOverlay);
            }
          }

          waitForMap.call(this, 0);
        }
      ")
  })


## Year slider: update tract styling without reloading geometry ####

observeEvent(input$year, {
  year <- as.integer(input$year)
  
  selected_cap(NULL)
  affected_sf(empty_polys())
  
  maplibre_proxy("map") |>
    set_paint_property(
      layer_id = "tracts",
      name = "fill-color",
      value = psa_fill_expr(year)
    ) |>
    set_tooltip(
      layer_id = "tracts",
      tooltip = psa_tooltip(year)
    ) |>
    set_source(
      layer_id = "affected_tracts",
      source = empty_polys()
    ) |>
    set_source(
      layer_id = "affected_tract_outlines",
      source = empty_polys()
    )
}, ignoreInit = TRUE)
  
  
  ## CAP points: update by viewport ####
  
  observeEvent(
    list(bbox_debounced(), input$year),
    {
      bbox <- bbox_debounced()
      req(valid_bbox(bbox))
      
      year <- as.integer(input$year)
      
      message("Querying CAP points...")
      
      t1 <- Sys.time()
      caps <- query_cap_points(con, year, bbox)
      t2 <- Sys.time()
      
      message(
        "CAP points: ",
        nrow(caps),
        " in ",
        round(as.numeric(t2 - t1, units = "secs"), 2),
        " sec; size = ",
        round(as.numeric(object.size(caps)) / 1024^2, 1),
        " MB"
      )
      
      maplibre_proxy("map") |>
        set_source(layer_id = "cap_points", source = caps)
    },
    ignoreInit = FALSE
  )
  
  
  ## Click CAP point: highlight affected tracts ####
  
  observeEvent(input$map_feature_click, {
    click <- input$map_feature_click
    req(click)
    
    layer_id <- click$layer_id %||%
      click$layerId %||%
      click$layer
    
    if (!identical(layer_id, "cap_points")) {
      return(NULL)
    }
    
    props <- click$properties
    req(props$ncpdp_id)
    
    year <- as.integer(input$year)
    ncpdp_id <- as.character(props$ncpdp_id)
    
    selected_cap(props)
    
    affected <- query_affected_tracts(
      con = con,
      year = year,
      ncpdp_id = ncpdp_id
    )
    
    affected_sf(affected)
    
    maplibre_proxy("map") |>
      set_source(layer_id = "affected_tracts", source = affected) |>
      set_source(layer_id = "affected_tract_outlines", source = affected)
  })
  
  
  ## Sidebar ####
  
  output$selected_cap <- renderPrint({
    x <- selected_cap()
    
    if (is.null(x)) {
      cat("No CAP selected.")
      return()
    }
    
    cat("Name: ", x$name %||% NA_character_, "\n", sep = "")
    cat("Legal name: ", x$legal_business_name %||% NA_character_, "\n", sep = "")
    cat("NCPDP ID: ", x$ncpdp_id %||% NA_character_, "\n", sep = "")
    cat("AddressKey: ", x$addresskey %||% NA_character_, "\n", sep = "")
    cat("New PSA tracts: ", x$new_psa_tracts %||% NA_integer_, "\n", sep = "")
    cat("Worse PSA tracts: ", x$worse_psa_tracts %||% NA_integer_, "\n", sep = "")
  })
  
  
  output$affected_summary <- renderPrint({
    x <- affected_sf()
    
    if (is.null(x) || !inherits(x, "sf") || nrow(x) == 0) {
      cat("No affected tracts selected.")
      return()
    }
    
    print(table(x$effect_type, useNA = "ifany"))
  })
  
  
  ## Cleanup ####
  
  session$onSessionEnded(function() {
    try(DBI::dbDisconnect(con), silent = TRUE)
  })
}


# Run app ####

shinyApp(ui, server)


# Cache invalidation notes ####

# When you rebuild the tract materialized view, either clear the cache:
# unlink(tract_cache_file)

# Or bump the cache version:
# tract_cache_version <- "tract20_psa_map_2024_5m_v2"