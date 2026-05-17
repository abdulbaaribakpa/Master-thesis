# ============================================================
# Script: 31_build_forest_reserve_shares.R
# Project: Market Access Analysis - Ghana
# Purpose:
#   Build district-level measures of pre-2001 forest reserve
#   coverage for 2000 districts using the WDPA Ghana polygon
#   download and the 2000 district boundary shapefile.
#
# Outputs:
#   - data/final/forest_reserve_shares_pre2001.csv
#
# Variables created:
#   - forest_reserve_area_ha
#   - district_area_ha
#   - baseline_forest_ha
#   - forest_reserve_share_district
#   - forest_reserve_share_baseline_forest
# ============================================================

library(dplyr)
library(sf)
library(here)

sf_use_s2(FALSE)

wdpa_dir <- here("data", "raw", "WDPA_WDOECM_Apr2026_Public_GHA_shp")
district_shp <- here("data", "raw", "spatial", "gh_admin2", "geo2_gh2000.shp")
panel_file <- here("data", "final", "panel_iv_nforestloss_fixed_pop2000_theta5.csv")
out_file <- here("data", "final", "forest_reserve_shares_pre2001.csv")

wdpa_zip_parts <- file.path(
  wdpa_dir,
  paste0("WDPA_WDOECM_Apr2026_Public_GHA_shp_", 0:2, ".zip")
)

missing_parts <- wdpa_zip_parts[!file.exists(wdpa_zip_parts)]
if (length(missing_parts) > 0) {
  stop("Missing WDPA zip parts: ", paste(basename(missing_parts), collapse = ", "))
}

message("Reading 2000 district boundaries...")
districts <- st_read(district_shp, quiet = TRUE) %>%
  transmute(
    district_id = as.character(DIST2000),
    IPUM2000 = as.character(IPUM2000),
    district_name = ADMIN_NAME,
    geometry
  ) %>%
  st_make_valid() %>%
  st_transform(6933)

message("Reading baseline forest...")
baseline_forest <- read.csv(panel_file, stringsAsFactors = FALSE) %>%
  mutate(
    district_id = as.character(district_id)
  ) %>%
  distinct(district_id, baseline_forest_ha) %>%
  transmute(
    district_id,
    baseline_forest_ha
  )

message("Reading WDPA Ghana polygon parts...")
reserve_polygons <- bind_rows(lapply(wdpa_zip_parts, function(zip_path) {
  shp_path <- paste0("/vsizip/", zip_path, "/WDPA_WDOECM_Apr2026_Public_GHA_shp-polygons.shp")
  st_read(shp_path, quiet = TRUE)
})) %>%
  st_make_valid() %>%
  filter(
    SITE_TYPE == "PA",
    DESIG_ENG == "Forest Reserve",
    STATUS == "Designated",
    STATUS_YR > 0,
    STATUS_YR <= 2001
  ) %>%
  st_transform(6933)

message("Forest reserve polygons kept: ", nrow(reserve_polygons))

if (nrow(reserve_polygons) == 0) {
  stop("No designated pre-2001 forest reserve polygons found in WDPA file.")
}

message("Dissolving overlapping reserve polygons...")
reserve_union <- st_union(st_geometry(reserve_polygons))
reserve_union <- st_as_sf(
  data.frame(id = 1),
  geometry = st_sfc(reserve_union, crs = st_crs(reserve_polygons))
)

message("Computing district and reserve areas...")
district_area <- districts %>%
  mutate(district_area_ha = as.numeric(st_area(geometry)) / 10000) %>%
  st_drop_geometry()

reserve_by_district <- st_intersection(
  districts %>% select(district_id, geometry),
  reserve_union
) %>%
  mutate(forest_reserve_area_ha = as.numeric(st_area(geometry)) / 10000) %>%
  st_drop_geometry() %>%
  group_by(district_id) %>%
  summarise(forest_reserve_area_ha = sum(forest_reserve_area_ha), .groups = "drop")

message("Assembling district-level output...")
out <- district_area %>%
  left_join(baseline_forest, by = "district_id") %>%
  left_join(reserve_by_district, by = "district_id") %>%
  mutate(
    forest_reserve_area_ha = coalesce(forest_reserve_area_ha, 0),
    forest_reserve_share_district = forest_reserve_area_ha / district_area_ha,
    forest_reserve_share_baseline_forest = if_else(
      is.na(baseline_forest_ha) | baseline_forest_ha <= 0,
      NA_real_,
      forest_reserve_area_ha / baseline_forest_ha
    )
  ) %>%
  arrange(district_id) %>%
  select(
    district_id,
    IPUM2000,
    district_name,
    district_area_ha,
    baseline_forest_ha,
    forest_reserve_area_ha,
    forest_reserve_share_district,
    forest_reserve_share_baseline_forest
  )

dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
write.csv(out, out_file, row.names = FALSE)

message("Saved: ", out_file)
message("Districts: ", nrow(out))
message("Districts with positive reserve area: ", sum(out$forest_reserve_area_ha > 0, na.rm = TRUE))
message("Max reserve share of district area: ", round(max(out$forest_reserve_share_district, na.rm = TRUE), 3))
message(
  "Districts with reserve share > baseline forest: ",
  sum(out$forest_reserve_share_baseline_forest > 1, na.rm = TRUE)
)
