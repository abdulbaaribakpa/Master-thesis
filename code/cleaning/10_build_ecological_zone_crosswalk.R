# ============================================================
# Script: 12_build_district_ecozone_crosswalk.R
# Project: Market Access Analysis — Ghana
# Purpose: Assign each district to its dominant ecological zone
#          using polygon area overlap.
# ============================================================

#load packages
library(dplyr)
library(sf)
library(readr)
library(here)

# read in data
districts <- st_read(
  here( 'data', 'raw', 'spatial', 'gh_admin2', 'geo2_gh2000.shp'),
  quiet = TRUE
) %>%
  select(DIST2000, IPUM2000, ADMIN_NAME) |> 
  st_make_valid()

eco_zones <- st_read(
  here( 'data', 'raw', 'ecological_zones', 'ghanaAEZ.geojson'),
  quiet = TRUE
) %>%
  select(eco_zone = Name) %>%
  filter(eco_zone != 'Waterbody - Volta lake') |> 
  st_make_valid()




# assign each district to its dominant ecological zone using polygon area overlap
district_ecozone <- st_intersection(districts, eco_zones) %>%
  mutate(overlap_area = as.numeric(st_area(geometry))) %>%
  st_drop_geometry() %>%
  group_by(DIST2000, IPUM2000, ADMIN_NAME) %>%
  slice_max(order_by = overlap_area, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(DIST2000, IPUM2000, ADMIN_NAME, eco_zone)

stopifnot(nrow(district_ecozone) == nrow(districts))

intermediate_path <- here('data', 'intermediate', 'ecological_zones.csv')
final_path <- here('data', 'final', 'ecological_zones.csv')

dir.create(dirname(intermediate_path), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(final_path), recursive = TRUE, showWarnings = FALSE)

write_csv(district_ecozone, intermediate_path)
write_csv(district_ecozone, final_path)
