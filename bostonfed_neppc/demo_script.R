# Introduction to Maps
# Federal Reserve Bank of Boston | New England Public Policy Center
# Andrew Van Leuven | University of Vermont

library(tidyverse)
library(sf)
library(tigris)
library(tidycensus)
library(mapgl)
library(rmapshaper)
library(classInt)
library(RColorBrewer)
library(patchwork)
library(scales)
library(glue)
library(viridisLite)

options(tigris_use_cache = TRUE)


# ============================================================
# PART 2: MAPPING IN GGPLOT2
# ============================================================

states_sf <- states(cb = TRUE, resolution = "20m") %>%
  filter(!STUSPS %in% c("AK", "HI", "PR", "VI", "GU", "AS", "MP"))

counties_sf <- counties(cb = TRUE, resolution = "20m") %>%
  filter(!STATEFP %in% c("02", "15", "72", "78", "66", "60", "69"))

# your first map
ggplot(states_sf) +
  geom_sf()

# why does this look flat and weird?

# with a projection
ggplot(states_sf) +
  geom_sf() +
  coord_sf(crs = 5070)

# styled
ggplot(states_sf) +
  geom_sf(
    fill      = "dodgerblue",
    color     = "white",
    linewidth = 0.3
  ) +
  coord_sf(crs = 5070) +
  theme_void()

# zooming in: an sf object filters like any data frame
ne_states <- c("CT", "ME", "MA", "NH", "RI", "VT")

ne_sf          <- states_sf   %>% filter(STUSPS %in% ne_states)
ne_counties_sf <- counties_sf %>% filter(STUSPS %in% ne_states)

# 5070 is centered on the middle of the country (96W), so New England comes
# out tilted. Massachusetts State Plane (Mainland) is centered at 71.5W, near
# the middle of the region, and uses meters.
ne_crs <- 26986

# --- Real data: LACE (Lack of Air Conditioning Estimate) ---
# Source: U.S. Census Bureau -- newly released 2023 county-level estimates
# https://www2.census.gov/programs-surveys/demo/datasets/lace/2023/

lace <- read_csv("https://www2.census.gov/programs-surveys/demo/datasets/lace/2023/LACE_23_County.csv") %>%
  mutate(GEOID = paste0(STATE, COUNTY))

lace_map <- ne_counties_sf %>%
  left_join(lace, by = "GEOID")

# start with most arguments commented out -- uncomment one at a time to show
# what each layer/argument contributes to the finished map
ggplot(lace_map) +
  geom_sf(aes(fill = NO_AC_PE/100), color = "white", linewidth = 0.1) +
  # geom_sf(data = ne_sf, fill = NA, color = "black", linewidth = 0.3) +
  # coord_sf(crs = ne_crs) +
  # scale_fill_distiller(
  #   palette = "YlOrRd",
  #   direction = 1,
  #   labels = percent,
  #   name = "Share without A/C"
  # ) +
  theme_void() +
  theme(
    # legend.position = "right",
    # plot.title = element_text(face = "bold", hjust = .5)
  ) +
  labs(
    # title = "Households without Air Conditioning by County (2023)"
  )


# ============================================================
# PART 3: CENSUS DATA
# ============================================================

# --- tidycensus ---

# one-time setup: get a free key at api.census.gov/data/key_signup.html
# census_api_key("YOUR_KEY_HERE", install = TRUE)

# browse available variables
v24 <- load_variables(2024, "acs5", cache = TRUE)

# ACS data is estimated, not a headcount like the decennial census.
# The smaller the geography, the larger the margin of error.
v24 %>%
  filter(str_detect(concept, regex("heating fuel", ignore_case = TRUE))) %>%
  select(name, label, concept)

# pull heating fuel data with geometry attached
# B25040_005 = "Fuel oil, kerosene, etc."
heating_oil <- get_acs(
  geography = "county",
  state     = ne_states,
  variables = c(oil   = "B25040_005",
                total = "B25040_001"),
  year      = 2024,
  geometry  = TRUE
) %>%
  select(GEOID, NAME, variable, estimate) %>%
  pivot_wider(names_from = variable, values_from = estimate) %>%
  mutate(oil_pct = oil / total)

ggplot(heating_oil) +
  geom_sf(aes(fill = oil_pct), color = "white", linewidth = 0.1) +
  geom_sf(data = ne_sf, fill = NA, color = "black", linewidth = 0.3) +
  coord_sf(crs = ne_crs) +
  scale_fill_viridis_c(
    name      = "Share of households\nheating with fuel oil",
    labels    = percent_format(accuracy = 1),
    option    = "rocket",
    direction = -1
  ) +
  theme_void(base_family = "Verdana") +
  theme(
    plot.title    = element_text(face = "bold", hjust = .5),
    legend.title  = element_text(face = "bold"),
    plot.subtitle = element_text(hjust = .5)
  ) +
  labs(title    = "Heating Oil Dependence by County",
       subtitle = "2020-2024 5-year ACS Estimates")

# smaller geographic unit: census tract
# the same get_acs() call works -- just change geography
get_acs(
  geography = "tract",
  state     = "ME",
  variables = c(oil   = "B25040_005",
                total = "B25040_001"),
  year      = 2024,
  geometry  = TRUE
) %>%
  select(GEOID, NAME, variable, estimate) %>%
  pivot_wider(names_from = variable, values_from = estimate) %>%
  mutate(oil_pct = oil / total) %>%
  ggplot() +
  geom_sf(aes(fill = oil_pct), color = NA) +
  coord_sf(crs = ne_crs) +
  scale_fill_viridis_c(
    name      = "Share heating\nwith fuel oil",
    labels    = percent_format(accuracy = 1),
    option    = "A",
    direction = -1,
    na.value  = "grey90"
  ) +
  theme_void() +
  labs(title    = "Heating Oil Dependence by Census Tract, Maine",
       subtitle = "2020-2024 5-year ACS Estimates")

# --- A New England quirk: Connecticut ---

# In 2022 the Census Bureau replaced Connecticut's 8 counties with 9 planning
# regions. Boundaries and GEOIDs both changed, so county panels break at 2022.
ct_2019 <- counties(state = "CT", cb = TRUE, year = 2019)
ct_2024 <- counties(state = "CT", cb = TRUE, year = 2024)

ct_map <- function(x, title) {
  ggplot(x) +
    geom_sf(fill = "#dfe7f2", color = "#1b365d", linewidth = 0.6) +
    geom_sf_text(aes(label = GEOID), size = 5) +
    coord_sf(crs = ne_crs) +
    theme_void() +
    labs(title = title)
}

ct_map(ct_2019, "2019: 8 counties") + ct_map(ct_2024, "2024: 9 planning regions")

# --- Towns: county subdivisions ---

# get_acs() only fetches county subdivision geometry one state at a time,
# so loop over the states with map_dfr()
wfh_towns <- function(year, geometry = FALSE) {
  map_dfr(ne_states, \(st) get_acs(
    geography = "county subdivision", state = st, year = year,
    variables = c(wfh = "B08301_021", workers = "B08301_001"),
    geometry = geometry
  )) %>%
    select(GEOID, NAME, variable, estimate) %>%
    pivot_wider(names_from = variable, values_from = estimate) %>%
    filter(workers > 0) %>%
    mutate(wfh_pct = wfh / workers)
}

wfh_2019 <- wfh_towns(2019)
wfh_2024 <- wfh_towns(2024, geometry = TRUE)

# how many 2024 towns fail to match a 2019 GEOID? (hint: all of Connecticut)
sum(!wfh_2024$GEOID %in% wfh_2019$GEOID)

# a town GEOID embeds its county; join on state FIPS + 5-digit town code instead
town_key <- function(geoid) paste0(str_sub(geoid, 1, 2), str_sub(geoid, 6, 10))

wfh_towns_sf <- wfh_2024 %>%
  mutate(key = town_key(GEOID)) %>%
  left_join(wfh_2019 %>% transmute(key = town_key(GEOID), wfh_pct_2019 = wfh_pct),
            by = "key") %>%
  rename(wfh_pct_2024 = wfh_pct)

# Jenks natural breaks: an algorithm that minimizes variance within each class
# and maximizes it between classes -- finds natural groupings rather than
# arbitrary round numbers. Pool both years so the two maps share one scale.
combined <- c(wfh_towns_sf$wfh_pct_2019, wfh_towns_sf$wfh_pct_2024)

brks <- classIntervals(combined[!is.na(combined)], n = 5, style = "jenks")$brks %>%
  round(2)
pal  <- brewer.pal(length(brks), "YlGnBu")

# interactive maps ship every vertex to the browser; simplify what they embed.
# keep_shapes = TRUE keeps shared borders shared, so towns still tile.
wfh_web <- wfh_towns_sf %>%
  st_transform(4326) %>%
  ms_simplify(keep = 0.35, keep_shapes = TRUE)

wfh_map <- function(column, title) {
  maplibre(bounds = ne_sf, style = carto_style("voyager")) %>%
    add_source(id = "towns", data = wfh_web) %>%
    add_fill_layer(
      id         = column,
      source     = "towns",
      fill_color = interpolate(
        column   = column,
        values   = brks,
        stops    = pal,
        na_color = "lightgrey"
      ),
      fill_opacity = 0.85,
      tooltip      = "NAME"
    ) %>%
    add_line_layer(
      id         = "states",
      source     = ne_sf,
      line_width = .5
    ) %>%
    add_continuous_legend(
      title,
      values    = percent(brks),
      colors    = pal,
      position  = "top-left",
      draggable = TRUE
    )
}

# compare remote work before and after the pandemic side by side
compare(wfh_map("wfh_pct_2019", "Work from home, 2015-2019"),
        wfh_map("wfh_pct_2024", "Work from home, 2020-2024"))


# ============================================================
# PART 4: POINT DATA AND BASIC GIS OPERATIONS
# ============================================================

# --- From table to map: public schools ---

# Source: NCES EDGE public school geocodes, 2024-25
# https://nces.ed.gov/programs/edge/Geographic/SchoolLocations
schools <- read_csv("https://andrewvanleuven.github.io/bostonfed_neppc/data/public_schools.csv")

glimpse(schools)
# just a table, BUT it has latitude and longitude -- all we need

schools_sf <- schools %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE) %>%
  st_transform(crs = ne_crs) %>%
  mutate(locale = factor(locale, levels = c("City", "Suburb", "Town", "Rural")))

ggplot() +
  geom_sf(data = schools_sf, aes(color = locale))

ggplot() +
  geom_sf(data = ne_sf, fill = "white", color = "black", linewidth = .25) +
  geom_sf(data = schools_sf, aes(color = locale), size = 1, alpha = .7) +
  scale_color_manual(
    values = c("#e41a1c", "#984ea3", "#e6ab02", "#377eb8"),
    name   = "Locale"
  ) +
  coord_sf(crs = ne_crs) +
  theme_void(base_family = "Verdana") +
  theme(
    plot.title    = element_text(face = "bold", hjust = .5),
    legend.title  = element_text(face = "bold"),
    plot.subtitle = element_text(hjust = .5)
  ) +
  guides(color = guide_legend(override.aes = list(size = 4))) +
  labs(title    = "New England Public Schools",
       subtitle = "NCES Locale Classification, 2024-25")

# --- Categorical point maps with mapgl ---

# Source: Overture Maps Foundation
grocery_stores <- read_csv("https://andrewvanleuven.github.io/bostonfed_neppc/data/grocery_stores.csv") %>%
  st_as_sf(wkt = "geometry_wkt", crs = 4326) %>%
  mutate(tooltip = glue("<b>{name}</b><br>{city_name}, {state}"))

grocers       <- c("Market Basket", "Hannaford", "Stop & Shop", "Shaw's", "Price Chopper")
grocer_colors <- c("#c8102e", "#5a8f29", "#6c2c91", "#0072ce", "#f39200")

maplibre(style = carto_style("positron"), bounds = ne_sf) %>%
  add_circle_layer(
    id           = "poi-grocery",
    source       = grocery_stores,
    circle_color = match_expr(
      "name",
      values = grocers,
      stops  = grocer_colors
    ),
    circle_radius       = 5,
    circle_stroke_color = "#ffffff",
    circle_stroke_width = .6,
    circle_opacity      = 0.85,
    tooltip             = "tooltip"
  ) %>%
  add_line_layer(
    id         = "states",
    source     = ne_sf,
    line_width = .5
  ) %>%
  add_categorical_legend(
    legend_title = "New England Supermarket Chains",
    values       = grocers,
    colors       = grocer_colors,
    patch_shape  = "circle",
    position     = "bottom-right",
    layer_id     = "poi-grocery",
    interactive  = TRUE
  )

# Source: Overture Maps Foundation
coffee_shops <- read_csv("https://andrewvanleuven.github.io/bostonfed_neppc/data/coffee_shops.csv") %>%
  st_as_sf(wkt = "geometry_wkt", crs = 4326) %>%
  mutate(tooltip = glue("<b>{name}</b><br>{city_name}, {state}"))

maplibre(style = carto_style("positron"), bounds = ne_sf) %>%
  add_circle_layer(
    id           = "poi-coffee",
    source       = coffee_shops,
    circle_color = match_expr(
      "name",
      values = c("Dunkin'", "Starbucks"),
      stops  = c("#FF671F", "#00704A")
    ),
    circle_radius       = 4,
    circle_stroke_color = "white",
    circle_stroke_width = .4,
    circle_opacity      = 0.8,
    tooltip             = "tooltip"
  ) %>%
  add_categorical_legend(
    legend_title = "Coffee Chains",
    values       = c("Dunkin'", "Starbucks"),
    colors       = c("#FF671F", "#00704A"),
    patch_shape  = "circle",
    position     = "bottom-right",
    layer_id     = "poi-coffee",
    interactive  = TRUE
  )

# --- Spatial operations: from points to a town-level metric ---

# st_intersection assigns each Dunkin' to the town polygon it falls in,
# which lets us count locations per town and join to population for a rate
town_pop_2020 <- map_dfr(ne_states, \(st) get_decennial(
  geography = "county subdivision",
  state     = st,
  variables = "P1_001N",
  year      = 2020,
  geometry  = TRUE
)) %>%
  filter(value > 0) %>%
  st_transform(ne_crs) %>%
  select(town_id = GEOID, town = NAME, pop20 = value)

dunkin_by_town <- coffee_shops %>%
  filter(name == "Dunkin'") %>%
  st_transform(ne_crs) %>%
  st_intersection(town_pop_2020) %>%
  st_drop_geometry() %>%
  count(town_id, name = "dunkins")

dunkin_sf <- town_pop_2020 %>%
  left_join(dunkin_by_town, by = "town_id") %>%
  replace_na(list(dunkins = 0)) %>%
  mutate(dunkins_per_10k = dunkins / pop20 * 10000)

# raw counts: misleading -- bigger places will always look "more Dunkin'"
p1 <- ggplot() +
  geom_sf(data = dunkin_sf, aes(fill = dunkins), color = NA) +
  geom_sf(data = ne_sf, color = "black", linewidth = .25, fill = NA) +
  coord_sf(crs = ne_crs) +
  scale_fill_viridis_c(
    option    = "mako",
    name      = "Dunkin' locations",
    trans     = "log10",
    direction = -1,
    na.value  = "gray95"
  ) +
  theme_void() +
  theme(legend.position = "bottom") +
  labs(title = "Raw counts")

# normalized: a more honest picture of concentration
p2 <- ggplot() +
  geom_sf(data = dunkin_sf, aes(fill = dunkins_per_10k), color = NA) +
  geom_sf(data = ne_sf, color = "black", linewidth = .25, fill = NA) +
  coord_sf(crs = ne_crs) +
  scale_fill_distiller(
    palette   = "Oranges",
    name      = "Per 10,000 residents",
    direction = 1,
    na.value  = "white"
  ) +
  theme_void() +
  theme(legend.position = "bottom") +
  labs(title = "Per capita")

p1 + p2

# which towns top the per-capita list? mostly small towns on highway exits
dunkin_sf %>%
  st_drop_geometry() %>%
  arrange(desc(dunkins_per_10k)) %>%
  head(10)

# --- Buffer analysis: identifying underserved areas ---

# st_buffer creates a polygon of a fixed distance around each point.
# CRS 26919 (UTM zone 19N) uses meters, so 10 miles = 16,093 meters.
maine_grocery_buffers <- grocery_stores %>%
  filter(state == "ME") %>%
  st_transform(26919) %>%
  st_buffer(10 * 1609.34)

maplibre_view(maine_grocery_buffers)

# dense points are hard to read -- a heatmap shows where they concentrate
ma_dunkin <- coffee_shops %>%
  filter(state == "MA", name == "Dunkin'") %>%
  st_jitter(factor = 0.0001)

maplibre(
  style  = carto_style("positron"),
  bounds = filter(ne_sf, STUSPS == "MA")
) %>%
  add_circle_layer(
    id                  = "poi-dunkin",
    source              = ma_dunkin,
    circle_color        = "#FF671F",
    circle_stroke_color = "white",
    circle_stroke_width = 1
  ) %>%
  add_heatmap_layer(
    id             = "heatmap",
    source         = ma_dunkin,
    heatmap_radius = 25,
    heatmap_color  = interpolate(
      property = "heatmap-density",
      values   = seq(0, 1, 0.2),
      stops    = c("transparent", magma(5))
    )
  )


# ============================================================
# GOING FURTHER: MORE THINGS sf CAN DO
# ============================================================

# sf cheat sheet: https://rstudio.github.io/cheatsheets/sf.pdf

# st_distance()        -- distance between features (in CRS units)
# st_nearest_feature() -- index of the nearest feature in another layer
# st_centroid()        -- geometric center of a polygon
# st_area()            -- area of a polygon (in CRS units)
# st_union()           -- merge/dissolve geometries into one
# st_bbox()            -- bounding box of a layer
# st_crop()            -- clip features to a rectangular extent
# st_within()          -- logical: is feature A fully inside feature B?
# st_touches()         -- logical: do features share a boundary?
# st_snap()            -- snap vertices to nearby features (topology cleanup)
