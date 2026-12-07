# Builds data/nh_housing_dots.pmtiles: one dot per housing unit in New
# Hampshire, by tenure / vacancy status, from 2020-2024 ACS block groups.
#
# New Hampshire only because all of New England is 6.8 million dots, and even
# with --coalesce and reduced detail the tiles come to 30 MB or more.
#
# Every dot gets a random draw u. Dots with u < 0.02 appear from zoom 5 (1 dot
# = 50 units), u < 0.10 from zoom 9 (1 = 10), and the rest from zoom 13 (1 = 1).
# The tiers are nested subsets, so dots don't jump around as you zoom in.
#
# The slide shows tidycensus::as_dot_density(), which gives the same result
# but takes far too long at 7 million dots. This script does the same thing
# faster: clip each block group only against the large lakes it touches, then
# st_sample() once per block group.
#
# Run from bostonfed_neppc/data/. Needs tippecanoe (brew install tippecanoe).
# `Rscript build_housing_dots.R --no-water` skips the water clipping.

library(tidyverse)
library(sf)
library(tidycensus)
library(tigris)
options(tigris_use_cache = TRUE)
set.seed(2026)

states    <- "NH"
tenure    <- c("Owner-occupied", "Renter-occupied", "Seasonal/vacation", "Other vacant")

bg <- get_acs(
  geography = "block group", state = states, year = 2024, geometry = TRUE,
  variables = c(owner = "B25003_002", renter = "B25003_003",
                vacant = "B25004_001", seasonal = "B25004_006"),
  output = "wide"
) %>%
  transmute(GEOID, owner = ownerE, renter = renterE,
            seasonal = seasonalE, other_vacant = vacantE - seasonalE) %>%
  mutate(units = owner + renter + seasonal + other_vacant) %>%
  filter(units > 0) %>%
  st_transform(26986)
message("ACS pulled: ", nrow(bg), " block groups, ", sum(bg$units), " units")

if (!"--no-water" %in% commandArgs(trailingOnly = TRUE)) {
  counties <- unique(substr(bg$GEOID, 1, 5))
  water <- map_dfr(counties, \(c) area_water(substr(c, 1, 2), substr(c, 3, 5), year = 2024)) %>%
    st_transform(26986)
  # Same cutoff as tigris::erase_water(area_threshold = 0.9): the largest 10%
  water <- filter(water, AWATER >= quantile(AWATER, 0.9)) %>% st_make_valid()

  hits <- st_intersects(bg, water)
  for (i in which(lengths(hits) > 0)) {
    land <- st_difference(st_geometry(bg)[i], st_union(st_geometry(water)[hits[[i]]]))
    if (length(land) > 0 && !st_is_empty(land)) st_geometry(bg)[i] <- land
  }
  message("Water clipped from ", sum(lengths(hits) > 0), " block groups")
}

pts <- st_sample(bg, size = bg$units, exact = TRUE)
stopifnot(length(pts) == sum(bg$units))

# Points within a block group are already in random order, so labeling the
# first `owner` of them owner-occupied, and so on, is a random assignment.
counts <- as.matrix(st_drop_geometry(bg)[, c("owner", "renter", "seasonal", "other_vacant")])
labels <- rep(rep(tenure, nrow(bg)), times = as.vector(t(counts)))

xy <- st_coordinates(st_transform(pts, 4326))
u  <- runif(nrow(xy))
minzoom <- case_when(u < 0.02 ~ 5L, u < 0.10 ~ 9L, TRUE ~ 13L)
message(format(nrow(xy), big.mark = ","), " dots placed")
print(table(labels))

# GeoJSONSeq, with tippecanoe's per-feature minzoom
geojsonseq <- file.path(tempdir(), "housing_dots.geojsonl")
writeLines(sprintf(
  '{"type":"Feature","tippecanoe":{"minzoom":%d},"properties":{"tenure":"%s"},"geometry":{"type":"Point","coordinates":[%.5f,%.5f]}}',
  minzoom, labels, xy[, 1], xy[, 2]
), geojsonseq)

# -r1 keeps every point at its zooms (no default thinning); the minzoom above
# does the thinning instead. Tiles stop at z13; the map overzooms past that.
system2("tippecanoe", c(
  "-o", "nh_housing_dots.pmtiles", "--force", "-l", "dots", "-q", "--coalesce",
  "-Z5", "-z13", "-r1", "--no-feature-limit", "--no-tile-size-limit",
  "-P", geojsonseq
))
