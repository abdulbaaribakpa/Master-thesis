#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
})

base_gsps <- file.path("data", "raw", "gsps")
output_dir <- file.path("data", "intermediate", "gsps")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

wave_year <- 2018L

geo <- read_csv(
  file.path(output_dir, "gsps_wave1_household_geo_2010.csv"),
  show_col_types = FALSE
) %>%
  transmute(
    FPrimary = as.numeric(FPrimary),
    regioncode = as.integer(regioncode),
    districtcode = as.integer(districtcode_raw),
    eacode = as.integer(eacode),
    hhweight3 = as.numeric(hhweight3),
    district_id = as.integer(district_id),
    IPUM2000 = as.numeric(IPUM2000),
    ADMIN_NAME_2000 = ADMIN_NAME_2000,
    district_match_basis = district_match_basis
  )

w3_hh_chem <- read_tsv(file.path(base_gsps, "wave3", "04l_chemquestions.tab"), show_col_types = FALSE) %>%
  transmute(
    FPrimary = as.numeric(FPrimary),
    chemtype = as.numeric(chemtype)
  ) %>%
  group_by(FPrimary) %>%
  summarise(
    hh_used_fertilizer = as.integer(any(chemtype == 1, na.rm = TRUE)),
    hh_used_pesticide = as.integer(any(chemtype %in% c(2, 3), na.rm = TRUE)),
    .groups = "drop"
  )

w3_hh_tractor <- read_tsv(file.path(base_gsps, "wave3", "04j_tracploughuse.tab"), show_col_types = FALSE) %>%
  transmute(
    FPrimary = as.numeric(FPrimary),
    ploughanytime = as.numeric(ploughanytime)
  ) %>%
  group_by(FPrimary) %>%
  summarise(
    hh_used_tractor = as.integer(any(ploughanytime == 1, na.rm = TRUE)),
    .groups = "drop"
  )

w3_hh_seed <- read_tsv(file.path(base_gsps, "wave3", "04k_seedquestions.tab"), show_col_types = FALSE) %>%
  transmute(
    FPrimary = as.numeric(FPrimary),
    purchased = as.integer(
      obtainedseedshow_2 == 1 | obtainedseedshow_3 == 1
    )
  ) %>%
  group_by(FPrimary) %>%
  summarise(
    hh_used_purchased_seed = as.integer(any(purchased == 1L, na.rm = TRUE)),
    .groups = "drop"
  )

w3_hh_area <- read_tsv(file.path(base_gsps, "wave3", "04h_agsection.tab"), show_col_types = FALSE) %>%
  transmute(
    FPrimary = as.numeric(FPrimary),
    plotsizeacres = as.numeric(plotsizeacres),
    plotsizeunit = as.numeric(plotsizeunit),
    totalsize = as.numeric(totalsize)
  ) %>%
  mutate(
    area_ha = case_when(
      plotsizeacres == 1 ~ totalsize * 0.4047,
      plotsizeacres == 5 & plotsizeunit == 2 ~ totalsize * 0.002529,
      plotsizeacres == 5 & plotsizeunit == 3 ~ totalsize * 0.0929,
      TRUE ~ NA_real_
    ),
    area_uses_rope = plotsizeacres == 5 & plotsizeunit == 3
  ) %>%
  filter(!is.na(area_ha), area_ha > 0) %>%
  group_by(FPrimary) %>%
  summarise(
    hh_total_area_ha = sum(area_ha, na.rm = TRUE),
    hh_n_plots = n(),
    hh_area_uses_rope = any(area_uses_rope, na.rm = TRUE),
    .groups = "drop"
  )

w3_inputs <- w3_hh_chem %>%
  full_join(w3_hh_tractor, by = "FPrimary") %>%
  full_join(w3_hh_seed, by = "FPrimary") %>%
  full_join(w3_hh_area, by = "FPrimary") %>%
  mutate(
    across(starts_with("hh_used"), ~ replace_na(.x, 0L)),
    hh_area_uses_rope = replace_na(hh_area_uses_rope, FALSE),
    wave = 3L,
    year = wave_year
  )

w3_xwalk <- read_tsv(file.path(base_gsps, "wave3", "00_hh_info.tab"), show_col_types = FALSE) %>%
  transmute(
    FPrimary = as.numeric(FPrimary),
    FPrimary_original = as.numeric(FPrimary_original)
  ) %>%
  filter(!is.na(FPrimary_original), FPrimary_original > 0)

desc_counts <- w3_xwalk %>%
  count(FPrimary_original, name = "n_descendants")

all_w3_ids <- read_tsv(file.path(base_gsps, "wave3", "00_hh_info.tab"), show_col_types = FALSE) %>%
  transmute(FPrimary = as.numeric(FPrimary)) %>%
  distinct(FPrimary) %>%
  pull(FPrimary)

safe_remap_originals <- desc_counts %>%
  filter(n_descendants == 1, !FPrimary_original %in% all_w3_ids) %>%
  pull(FPrimary_original)

w3_full <- w3_inputs %>%
  left_join(w3_xwalk, by = "FPrimary") %>%
  left_join(desc_counts, by = "FPrimary_original") %>%
  mutate(
    is_renumbered = !is.na(FPrimary_original),
    is_split_hh = is_renumbered &
      (n_descendants > 1 | FPrimary_original %in% all_w3_ids),
    geo_link_id = coalesce(FPrimary_original, FPrimary),
    panel_id = if_else(
      is_renumbered & FPrimary_original %in% safe_remap_originals,
      FPrimary_original,
      FPrimary
    )
  ) %>%
  select(-FPrimary_original, -n_descendants) %>%
  left_join(geo, by = c("geo_link_id" = "FPrimary"))

wave3 <- w3_full %>%
  filter(!is_split_hh, !is.na(district_id), !is.na(hhweight3)) %>%
  arrange(FPrimary)

output_file <- file.path(output_dir, "gsps_wave3_inputs_2018.csv")
write_csv(wave3, output_file)

cat("Saved:", output_file, "\n")
cat("Rows:", nrow(wave3), "\n")
cat("Dropped split descendants:", sum(w3_full$is_split_hh, na.rm = TRUE), "\n")
