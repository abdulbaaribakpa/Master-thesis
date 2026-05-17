#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
})

base_gsps <- file.path("data", "raw", "gsps")
output_dir <- file.path("data", "intermediate", "gsps")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

wave_year <- 2014L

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

inorg_fert_patterns <- regex(
  paste0(
    "npk|urea|uria|yara|ammon|sulphate|asasewura|",
    "15.?15|20.?20|23.?10|k20|rubber.?fertil|nitrabor"
  ),
  ignore_case = TRUE
)

w2_hh_chem_used <- read_tsv(file.path(base_gsps, "wave2", "04l_chemquestions.tab"), show_col_types = FALSE) %>%
  mutate(
    FPrimary = as.numeric(FPrimary),
    chem_type_int = floor(as.numeric(chemcode)),
    is_fert = case_when(
      chem_type_int == 1 ~ TRUE,
      chem_type_int == 7 & !is.na(chemname) & str_detect(chemname, inorg_fert_patterns) ~ TRUE,
      TRUE ~ FALSE
    ),
    is_pesticide = case_when(
      chem_type_int %in% 2:6 ~ TRUE,
      chem_type_int == 7 & (is.na(chemname) | !str_detect(chemname, inorg_fert_patterns)) ~ TRUE,
      TRUE ~ FALSE
    )
  ) %>%
  group_by(FPrimary) %>%
  summarise(
    hh_used_fertilizer = as.integer(any(is_fert, na.rm = TRUE)),
    hh_used_pesticide = as.integer(any(is_pesticide, na.rm = TRUE)),
    .groups = "drop"
  )

w2_hh_chem_never <- read_tsv(file.path(base_gsps, "wave2", "04l_inputs.tab"), show_col_types = FALSE) %>%
  transmute(
    FPrimary = as.numeric(FPrimary),
    chemicalsever = as.numeric(chemicalsever)
  ) %>%
  filter(chemicalsever == 5) %>%
  mutate(
    hh_used_fertilizer = 0L,
    hh_used_pesticide = 0L
  ) %>%
  select(FPrimary, hh_used_fertilizer, hh_used_pesticide)

w2_hh_chem <- bind_rows(w2_hh_chem_used, w2_hh_chem_never) %>%
  group_by(FPrimary) %>%
  summarise(
    hh_used_fertilizer = max(hh_used_fertilizer, na.rm = TRUE),
    hh_used_pesticide = max(hh_used_pesticide, na.rm = TRUE),
    .groups = "drop"
  )

w2_hh_tractor <- read_tsv(file.path(base_gsps, "wave2", "04j_tracploughuse.tab"), show_col_types = FALSE) %>%
  transmute(
    FPrimary = as.numeric(FPrimary),
    ploughanytime = as.numeric(ploughanytime)
  ) %>%
  group_by(FPrimary) %>%
  summarise(
    hh_used_tractor = as.integer(any(ploughanytime == 1, na.rm = TRUE)),
    .groups = "drop"
  )

w2_hh_seed <- read_tsv(file.path(base_gsps, "wave2", "04k_seedquestions.tab"), show_col_types = FALSE) %>%
  transmute(
    FPrimary = as.numeric(FPrimary),
    purchased = as.integer(
      obtainedseedshow1 %in% c(2, 3) |
        coalesce(obtainedseedshow2, 0) %in% c(2, 3) |
        coalesce(obtainedseedshow3, 0) %in% c(2, 3)
    )
  ) %>%
  group_by(FPrimary) %>%
  summarise(
    hh_used_purchased_seed = as.integer(any(purchased == 1L, na.rm = TRUE)),
    .groups = "drop"
  )

w2_hh_area <- read_tsv(file.path(base_gsps, "wave2", "04h_agsection.tab"), show_col_types = FALSE) %>%
  transmute(
    FPrimary = as.numeric(FPrimary),
    plotsizeunit = as.numeric(plotsizeunit),
    totalsize = as.numeric(totalsize)
  ) %>%
  mutate(
    area_ha = case_when(
      plotsizeunit == 1 ~ totalsize * 0.4047,
      plotsizeunit == 2 ~ totalsize,
      plotsizeunit == 3 ~ totalsize * 0.002529,
      plotsizeunit == 4 ~ totalsize * 0.0929,
      TRUE ~ NA_real_
    ),
    area_uses_rope = plotsizeunit == 4
  ) %>%
  filter(!is.na(area_ha), area_ha > 0) %>%
  group_by(FPrimary) %>%
  summarise(
    hh_total_area_ha = sum(area_ha, na.rm = TRUE),
    hh_n_plots = n(),
    hh_area_uses_rope = any(area_uses_rope, na.rm = TRUE),
    .groups = "drop"
  )

wave2 <- w2_hh_chem %>%
  full_join(w2_hh_tractor, by = "FPrimary") %>%
  full_join(w2_hh_seed, by = "FPrimary") %>%
  full_join(w2_hh_area, by = "FPrimary") %>%
  left_join(geo, by = "FPrimary") %>%
  mutate(
    across(starts_with("hh_used"), ~ replace_na(.x, 0L)),
    hh_area_uses_rope = replace_na(hh_area_uses_rope, FALSE),
    wave = 2L,
    year = wave_year,
    panel_id = FPrimary,
    geo_link_id = FPrimary,
    is_renumbered = FALSE,
    is_split_hh = FALSE
  ) %>%
  filter(!is.na(district_id), !is.na(hhweight3)) %>%
  arrange(FPrimary)

output_file <- file.path(output_dir, "gsps_wave2_inputs_2014.csv")
write_csv(wave2, output_file)

cat("Saved:", output_file, "\n")
cat("Rows:", nrow(wave2), "\n")
