#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
})

base_gsps <- file.path("data", "raw", "gsps")
output_dir <- file.path("data", "intermediate", "gsps")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

wave_year <- 2010L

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

extract_w1_chem <- function(df) {
  type_vars <- c("s4avi_a163", "s4avi_a171", "s4avi_a179", "s4avi_a187", "s4avi_a195")
  used_vars <- c("s4avi_a162", "s4avi_a170", "s4avi_a178", "s4avi_a186", "s4avi_a194")

  out <- df %>%
    transmute(FPrimary = as.numeric(FPrimary)) %>%
    mutate(plot_used_fertilizer = 0L, plot_used_pesticide = 0L)

  for (i in seq_along(type_vars)) {
    tv <- type_vars[[i]]
    uv <- used_vars[[i]]
    if (tv %in% names(df) && uv %in% names(df)) {
      out <- out %>%
        mutate(
          plot_used_fertilizer = if_else(
            df[[uv]] == 1 & df[[tv]] == 2,
            1L,
            plot_used_fertilizer,
            missing = plot_used_fertilizer
          ),
          plot_used_pesticide = if_else(
            df[[uv]] == 1 & df[[tv]] %in% c(3, 4, 5),
            1L,
            plot_used_pesticide,
            missing = plot_used_pesticide
          )
        )
    }
  }

  out
}

w1_chem <- bind_rows(
  extract_w1_chem(read_dta(file.path(base_gsps, "wave1", "s4avi1.dta"))),
  extract_w1_chem(read_dta(file.path(base_gsps, "wave1", "s4avi2.dta")))
)

w1_hh_chem <- w1_chem %>%
  group_by(FPrimary) %>%
  summarise(
    hh_used_fertilizer = as.integer(any(plot_used_fertilizer == 1L, na.rm = TRUE)),
    hh_used_pesticide = as.integer(any(plot_used_pesticide == 1L, na.rm = TRUE)),
    .groups = "drop"
  )

extract_w1_seed <- function(df) {
  source_vars <- c("s4aviii_250", "s4aviii_255", "s4aviii_260", "s4aviii_265")

  out <- df %>%
    transmute(FPrimary = as.numeric(FPrimary)) %>%
    mutate(plot_used_purchased_seed = 0L)

  for (sv in source_vars) {
    if (sv %in% names(df)) {
      out <- out %>%
        mutate(
          plot_used_purchased_seed = if_else(
            df[[sv]] == 2,
            1L,
            plot_used_purchased_seed,
            missing = plot_used_purchased_seed
          )
        )
    }
  }

  out
}

w1_seed <- bind_rows(
  extract_w1_seed(read_dta(file.path(base_gsps, "wave1", "s4aviii1.dta"))),
  extract_w1_seed(read_dta(file.path(base_gsps, "wave1", "s4aviii2.dta")))
)

w1_hh_seed <- w1_seed %>%
  group_by(FPrimary) %>%
  summarise(
    hh_used_purchased_seed = as.integer(any(plot_used_purchased_seed == 1L, na.rm = TRUE)),
    .groups = "drop"
  )

w1_hh_tractor <- read_dta(file.path(base_gsps, "wave1", "s4avii.dta")) %>%
  transmute(
    FPrimary = as.numeric(FPrimary),
    plot_used_tractor = as.integer(s4avii_243 == 1 | s4avii_245 == 1)
  ) %>%
  group_by(FPrimary) %>%
  summarise(
    hh_used_tractor = as.integer(any(plot_used_tractor == 1L, na.rm = TRUE)),
    .groups = "drop"
  )

w1_hh_area <- read_dta(file.path(base_gsps, "wave1", "s4aii.dta")) %>%
  transmute(
    FPrimary = as.numeric(hhno),
    area_ha = as.numeric(area_ha)
  ) %>%
  filter(!is.na(area_ha), area_ha > 0) %>%
  group_by(FPrimary) %>%
  summarise(
    hh_total_area_ha = sum(area_ha, na.rm = TRUE),
    hh_n_plots = n(),
    hh_area_uses_rope = FALSE,
    .groups = "drop"
  )

wave1 <- w1_hh_chem %>%
  full_join(w1_hh_tractor, by = "FPrimary") %>%
  full_join(w1_hh_seed, by = "FPrimary") %>%
  full_join(w1_hh_area, by = "FPrimary") %>%
  left_join(geo, by = "FPrimary") %>%
  mutate(
    across(starts_with("hh_used"), ~ replace_na(.x, 0L)),
    hh_area_uses_rope = replace_na(hh_area_uses_rope, FALSE),
    wave = 1L,
    year = wave_year,
    panel_id = FPrimary,
    geo_link_id = FPrimary,
    is_renumbered = FALSE,
    is_split_hh = FALSE
  ) %>%
  filter(!is.na(district_id), !is.na(hhweight3)) %>%
  arrange(FPrimary)

output_file <- file.path(output_dir, "gsps_wave1_inputs_2010.csv")
write_csv(wave1, output_file)

cat("Saved:", output_file, "\n")
cat("Rows:", nrow(wave1), "\n")
