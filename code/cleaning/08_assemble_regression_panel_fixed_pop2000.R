# ============================================================
# Script: 26f_assemble_regression_panel_fixed_pop2000.R
# Project: Market Access Analysis - Ghana
# Purpose:
#   Assemble an annual district-year regression panel for
#   2001-2021 using market access constructed with destination
#   population fixed at 2000 GSS levels.
#
# Inputs:
#   - data/final/market_access_panel_fixed_pop2000_theta5.csv
#   - data/intermediate/recentered_iv_panel_fixed_pop2000_theta5.csv
#   - data/raw/deforestation/Ghana_Forest_Loss_Panel_2001_2023.csv
#   - data/raw/deforestation/Ghana_Baseline_Forest_2000.csv
#   - data/raw/population/Ghana_2000_District_Population_GSS_final.csv
#
# Output:
#   - data/intermediate/regression_panel_fixed_pop2000_theta5.csv
# ============================================================

library(dplyr)
library(here)

theta_label <- "5"

ma <- read.csv(
  here("data", "final", sprintf("market_access_panel_fixed_pop2000_theta%s.csv", theta_label)),
  stringsAsFactors = FALSE
) %>%
  mutate(
    origin_id = as.character(origin_id),
    year = as.integer(year)
  )

iv <- read.csv(
  here("data", "intermediate", sprintf("recentered_iv_panel_fixed_pop2000_theta%s.csv", theta_label)),
  stringsAsFactors = FALSE
) %>%
  mutate(
    district_id = as.character(district_id),
    year = as.integer(year)
  )

forest_loss <- read.csv(
  here("data", "raw", "deforestation", "Ghana_Forest_Loss_Panel_2001_2023.csv"),
  stringsAsFactors = FALSE
) %>%
  mutate(
    DIST2000 = as.character(DIST2000),
    IPUM2000 = as.character(IPUM2000),
    Year = as.integer(Year)
  ) %>%
  filter(Year >= 2001, Year <= 2021)

baseline_forest <- read.csv(
  here("data", "raw", "deforestation", "Ghana_Baseline_Forest_2000.csv"),
  stringsAsFactors = FALSE
) %>%
  mutate(IPUM2000 = as.character(IPUM2000))

pop_2000 <- read.csv(
  here("data", "raw", "population", "Ghana_2000_District_Population_GSS_final.csv"),
  stringsAsFactors = FALSE
) %>%
  mutate(
    DIST2000 = as.character(DIST2000),
    IPUM2000 = as.character(IPUM2000)
  ) %>%
  select(
    district_id = DIST2000,
    population_2000 = Population,
    source_population_2000 = Source
  )

message("MA rows: ", nrow(ma))
message("IV rows: ", nrow(iv))
message("Forest loss rows: ", nrow(forest_loss))

panel <- forest_loss %>%
  left_join(
    baseline_forest %>% select(IPUM2000, baseline_forest_ha = Forest_Ha_2000),
    by = "IPUM2000"
  ) %>%
  transmute(
    district_id = DIST2000,
    district_name = ADMIN_NAME,
    IPUM2000,
    year = Year,
    loss_ha = Loss_Hectares,
    baseline_forest_ha
  ) %>%
  left_join(
    ma %>%
      rename(
        district_id = origin_id,
        district_name_ma = ADMIN_NAME
      ),
    by = c("district_id", "year")
  ) %>%
  left_join(
    iv %>%
      select(
        district_id,
        year,
        district_name_iv = district_name,
        log_ma_bilateral_actual_theta,
        log_ma_bilateral_expected_theta,
        iv_recentered_log_ma_bilateral_theta,
        log_ma_metro_actual_theta,
        log_ma_metro_expected_theta,
        iv_recentered_log_ma_metro_theta,
        theta,
        n_sim,
        rng_seed,
        pop_base_year
      ),
    by = c("district_id", "year")
  ) %>%
  left_join(pop_2000, by = "district_id")

tol <- 1e-10

if (any(abs(panel$log_ma_bilateral_5 - panel$log_ma_bilateral_actual_theta) > tol, na.rm = TRUE)) {
  stop("Actual bilateral MA in the IV file does not match the MA panel.")
}

if (any(abs(panel$log_ma_metro_5 - panel$log_ma_metro_actual_theta) > tol, na.rm = TRUE)) {
  stop("Actual metro MA in the IV file does not match the MA panel.")
}

panel <- panel %>%
  mutate(
    population_2000 = coalesce(population_2000.x, population_2000.y),
    pop_base_year = coalesce(pop_base_year.x, pop_base_year.y),
    log_loss = log(loss_ha + 1),
    loss_share = loss_ha / baseline_forest_ha,
    log_pop_2000 = log(population_2000),
    high_forest = as.integer(baseline_forest_ha >= median(baseline_forest_ha, na.rm = TRUE))
  ) %>%
  select(
    district_id,
    district_name,
    IPUM2000,
    year,
    loss_ha,
    log_loss,
    loss_share,
    baseline_forest_ha,
    high_forest,
    ma_bilateral_theta_5,
    ma_metro_theta_5,
    log_ma_bilateral_5,
    log_ma_metro_5,
    log_ma_bilateral_expected_theta,
    iv_recentered_log_ma_bilateral_theta,
    log_ma_metro_expected_theta,
    iv_recentered_log_ma_metro_theta,
    population_2000,
    log_pop_2000,
    source_population_2000,
    theta,
    n_sim,
    rng_seed,
    pop_base_year
  ) %>%
  arrange(district_id, year)

message("Panel rows after merge: ", nrow(panel))
message("Districts: ", n_distinct(panel$district_id))
message("Years: ", min(panel$year), "-", max(panel$year))
message("Missing bilateral MA: ", sum(is.na(panel$log_ma_bilateral_5)))
message("Missing bilateral IV: ", sum(is.na(panel$iv_recentered_log_ma_bilateral_theta)))
message("Missing baseline forest: ", sum(is.na(panel$baseline_forest_ha)))
message("Missing population_2000: ", sum(is.na(panel$population_2000)))

write.csv(
  panel,
  here("data", "intermediate", sprintf("regression_panel_fixed_pop2000_theta%s.csv", theta_label)),
  row.names = FALSE
)

message("Saved: data/intermediate/regression_panel_fixed_pop2000_theta", theta_label, ".csv")
