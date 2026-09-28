# Builds the point datasets used in the NEPPC demo. Not part of the demo itself;
# the slides and demo_script.R read the CSVs this writes.

library(tidyverse)
library(sf)
library(tigris)
library(duckdb)

options(tigris_use_cache = TRUE)

ne_states <- c("CT", "ME", "MA", "NH", "RI", "VT")

ne_sf <- states(cb = TRUE, resolution = "20m") %>%
  filter(STUSPS %in% ne_states) %>%
  select(state = STUSPS) %>%
  st_transform(4326)

# --- Overture Maps places: coffee chains and supermarket chains ---

con <- dbConnect(duckdb(shared_home = FALSE))
dbExecute(con, "INSTALL httpfs; LOAD httpfs; INSTALL spatial; LOAD spatial;")
dbExecute(con, "SET s3_region = 'us-west-2';")

overture_release <- "2026-09-23.0"

places <- dbGetQuery(con, glue::glue("
  SELECT
    id,
    names.primary                AS place_name,
    brand.names.primary          AS brand_name,
    basic_category               AS category,
    addresses[1].locality        AS city_name,
    ST_AsText(geometry)          AS geometry_wkt
  FROM read_parquet('s3://overturemaps-us-west-2/release/{overture_release}/theme=places/type=place/*',
                    hive_partitioning = 1)
  WHERE bbox.xmin BETWEEN -73.8 AND -66.8
    AND bbox.ymin BETWEEN  40.9 AND  47.5
    AND coalesce(operating_status, 'open') != 'permanently_closed'
    AND regexp_matches(
          lower(coalesce(brand.names.primary, '') || ' | ' || coalesce(names.primary, '')),
          'dunkin|starbucks|market basket|hannaford|stop & shop|stop and shop|shaw''s|price chopper|market 32')
"))

dbDisconnect(con, shutdown = TRUE)

chain_of <- function(x) {
  x <- str_to_lower(x)
  case_when(
    str_detect(x, "dunkin")                         ~ "Dunkin'",
    str_detect(x, "starbucks")                      ~ "Starbucks",
    str_detect(x, "market basket")                  ~ "Market Basket",
    str_detect(x, "hannaford")                      ~ "Hannaford",
    str_detect(x, "stop & shop|stop and shop")      ~ "Stop & Shop",
    str_detect(x, "shaw's")                         ~ "Shaw's",
    str_detect(x, "price chopper|market 32")        ~ "Price Chopper",
    .default = NA_character_
  )
}

coffee_chains  <- c("Dunkin'", "Starbucks")
grocery_chains <- c("Market Basket", "Hannaford", "Stop & Shop", "Shaw's", "Price Chopper")

# Chain names also match in-store pharmacies, fuel stations, ATMs, Peapod
# pickup points and so on; the category keeps just the stores themselves
places_sf <- places %>%
  mutate(name = coalesce(chain_of(brand_name), chain_of(place_name))) %>%
  filter(
    (name %in% coffee_chains &
       category %in% c("coffee_shop", "cafe", "casual_eatery", "restaurant", "fast_food_restaurant")) |
    (name %in% grocery_chains & category == "food_and_beverage_store")
  ) %>%
  st_as_sf(wkt = "geometry_wkt", crs = 4326, remove = FALSE) %>%
  st_join(ne_sf, left = FALSE)

# Overture often lists one store twice from different sources; keep one point
# per chain within 150 m
dedupe <- function(x, meters = 150) {
  x <- st_transform(x, 5070)
  near <- st_is_within_distance(x, dist = meters)
  keep <- map_lgl(seq_len(nrow(x)), \(i) min(near[[i]]) == i)
  st_transform(x[keep, ], 4326)
}

places_sf <- places_sf %>%
  group_split(name) %>%
  map(dedupe) %>%
  bind_rows()

write_places <- function(chains, file) {
  places_sf %>%
    filter(name %in% chains) %>%
    st_drop_geometry() %>%
    distinct(id, .keep_all = TRUE) %>%
    select(id, name, city_name, state, geometry_wkt) %>%
    arrange(state, name) %>%
    write_csv(file)
}

write_places(coffee_chains, "coffee_shops.csv")
write_places(grocery_chains, "grocery_stores.csv")

# --- NCES public school locations, 2024-25 ---
# https://nces.ed.gov/programs/edge/Geographic/SchoolLocations
# The pipe-delimited TXT inside EDGE_GEOCODE_PUBLICSCH_2425.zip has no header row.

nces_cols <- c("ncessch", "leaid", "name", "opstfips", "street", "city", "state", "zip",
               "stfip", "cnty", "nmcnty", "locale", "latitude", "longitude", "cbsa",
               "nmcbsa", "cbsatype", "csa", "nmcsa", "cd", "sldl", "sldu", "schoolyear")

read_delim("EDGE_GEOCODE_PUBLICSCH_2425.TXT", delim = "|", col_names = nces_cols,
           col_types = cols(.default = col_character())) %>%
  filter(state %in% ne_states) %>%
  mutate(locale = case_when(
    str_starts(locale, "1") ~ "City",
    str_starts(locale, "2") ~ "Suburb",
    str_starts(locale, "3") ~ "Town",
    str_starts(locale, "4") ~ "Rural"
  )) %>%
  select(ncessch, name, city, state, county = nmcnty, locale, latitude, longitude) %>%
  write_csv("public_schools.csv")
