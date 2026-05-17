#!/usr/bin/env Rscript

# ============================================================
# Script: robustness_section.R
# Project: Thesis2
# Purpose:
#   Build the robustness tables for the estimation/results
#   chapter using the same core empirical design as the main
#   PPML analysis.
#
# What this script does:
#   1. Loads the annual outcome panel.
#   2. Merges in the world-market-access series.
#   3. Merges in the alternative instrument series
#      (100 km, 150 km distant IV, plus recentered IV).
#   4. Estimates:
#      - Main Robustness Table 1:
#        PPML with alternative market-access definitions
#        (bilateral, metro, total incl. world)
#      - Main Robustness Table 2:
#        control-function PPML with alternative IVs
#      - Appendix first-stage table:
#        linear first-stage regressions for each IV
#      - Appendix reduced-form table:
#        PPML reduced-form regressions for each IV
#
# Core specification used throughout:
#   - Outcome: annual forest loss in hectares
#   - Weights: baseline forest cover in 2000
#   - Fixed effects: district and year
#   - Standard errors: clustered by district
#
# Inputs:
#   - data/final/panel_iv_nforestloss_fixed_pop2000_theta5.csv
#   - data/final/market_access_panel_fixed_pop2000_theta5_with_world.csv
#   - data/final/distant_market_access_iv_fixed_pop2000_theta5.csv
#
# Outputs:
#   - output/tables/tab_robust_ma_defs.tex
#   - output/tables/tab_robust_iv_designs.tex
#   - output/tables/tab_app_robust_first_stage.tex
#   - output/tables/tab_app_robust_reduced_form.tex
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(fixest)
  library(modelsummary)
  library(here)
})

# ------------------------------------------------------------
# Settings
# ------------------------------------------------------------

output_dir <- here("output", "tables")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

options(
  modelsummary_factory_latex = "kableExtra",
  modelsummary_format_numeric_latex = "plain"
)

stars_note <- c("*" = 0.10, "**" = 0.05, "***" = 0.01)

table_note <- function(...) {
  paste(..., collapse = " ")
}

wrap_table_notes <- function(path) {
  tex <- readLines(path, warn = FALSE)
  tex <- gsub(
    "^\\\\multicolumn\\{([0-9]+)\\}\\{l\\}\\{",
    "\\\\multicolumn{\\1}{p{0.92\\\\linewidth}}{\\\\raggedright ",
    tex
  )
  writeLines(tex, path)
}

# ------------------------------------------------------------
# Load and merge data
# ------------------------------------------------------------

panel <- read_csv(
  here("data", "final", "panel_iv_nforestloss_fixed_pop2000_theta5.csv"),
  show_col_types = FALSE
) %>%
  mutate(
    district_id = as.character(district_id),
    year = as.integer(year)
  )

world_ma <- read_csv(
  here("data", "final", "market_access_panel_fixed_pop2000_theta5_with_world.csv"),
  show_col_types = FALSE
) %>%
  transmute(
    district_id = as.character(origin_id),
    year = as.integer(year),
    log_ma_total_5
  )

distant_iv <- read_csv(
  here("data", "final", "distant_market_access_iv_fixed_pop2000_theta5.csv"),
  show_col_types = FALSE
) %>%
  transmute(
    district_id = as.character(district_id),
    year = as.integer(year),
    iv_distant_100 = log_ma_distant_theta5_100km,
    iv_distant_150 = log_ma_distant_theta5_150km
  )

reg <- panel %>%
  left_join(world_ma, by = c("district_id", "year")) %>%
  left_join(distant_iv, by = c("district_id", "year"))

message("Rows in merged panel: ", nrow(reg))
message("Districts: ", n_distinct(reg$district_id))
message("Years: ", min(reg$year), "-", max(reg$year))

# ------------------------------------------------------------
# Table 1: Alternative market-access definitions
# ------------------------------------------------------------

ma_bilateral <- fepois(
  loss_ha ~ log_ma_bilateral_5 | district_id + year,
  data = reg,
  weights = ~baseline_forest_ha,
  cluster = ~district_id
)

ma_metro <- fepois(
  loss_ha ~ log_ma_metro_5 | district_id + year,
  data = reg,
  weights = ~baseline_forest_ha,
  cluster = ~district_id
)

ma_total <- fepois(
  loss_ha ~ log_ma_total_5 | district_id + year,
  data = reg,
  weights = ~baseline_forest_ha,
  cluster = ~district_id
)

tab_ma_defs_path <- file.path(output_dir, "tab_robust_ma_defs.tex")

modelsummary(
  list(
    "Bilateral baseline" = ma_bilateral,
    "Metro MA" = ma_metro,
    "Total MA incl. world" = ma_total
  ),
  coef_map = c(
    "log_ma_bilateral_5" = "Log market access",
    "log_ma_metro_5" = "Log market access",
    "log_ma_total_5" = "Log market access"
  ),
  gof_map = c("nobs"),
  stars = stars_note,
  fmt = 3,
  title = "Alternative market-access definitions",
  notes = table_note(
    "Dependent variable: annual forest loss in hectares.",
    "All columns are estimated by PPML with district and year fixed effects, baseline-forest weights, and district-clustered standard errors.",
    "Regressors are log market-access measures: column 1 uses bilateral domestic market access, column 2 uses access to metropolitan destinations, and column 3 uses total market access equal to bilateral plus world-market access."
  ),
  output = tab_ma_defs_path
)

wrap_table_notes(tab_ma_defs_path)

# ------------------------------------------------------------
# Table 2: Alternative IV designs (control-function PPML)
# ------------------------------------------------------------

fs_100 <- feols(
  log_ma_bilateral_5 ~ iv_distant_100 | district_id + year,
  data = reg,
  weights = ~baseline_forest_ha,
  vcov = ~district_id
)

reg_100 <- reg
reg_100$v_hat <- NA_real_
reg_100$v_hat[obs(fs_100)] <- resid(fs_100)

cf_100 <- fepois(
  loss_ha ~ log_ma_bilateral_5 + v_hat | district_id + year,
  data = reg_100,
  weights = ~baseline_forest_ha,
  cluster = ~district_id
)

fs_150 <- feols(
  log_ma_bilateral_5 ~ iv_distant_150 | district_id + year,
  data = reg,
  weights = ~baseline_forest_ha,
  vcov = ~district_id
)

reg_150 <- reg
reg_150$v_hat <- NA_real_
reg_150$v_hat[obs(fs_150)] <- resid(fs_150)

cf_150 <- fepois(
  loss_ha ~ log_ma_bilateral_5 + v_hat | district_id + year,
  data = reg_150,
  weights = ~baseline_forest_ha,
  cluster = ~district_id
)

fs_recentered <- feols(
  log_ma_bilateral_5 ~ iv_recentered_log_ma_bilateral_theta | district_id + year,
  data = reg,
  weights = ~baseline_forest_ha,
  vcov = ~district_id
)

reg_recentered <- reg
reg_recentered$v_hat <- NA_real_
reg_recentered$v_hat[obs(fs_recentered)] <- resid(fs_recentered)

cf_recentered <- fepois(
  loss_ha ~ log_ma_bilateral_5 + v_hat | district_id + year,
  data = reg_recentered,
  weights = ~baseline_forest_ha,
  cluster = ~district_id
)

fstat <- function(model) {
  formatC(fitstat(model, "wf")$wf$stat, digits = 1, format = "f")
}

fmt_value <- function(x, digits = 3) {
  ifelse(is.na(x), "", formatC(x, digits = digits, format = "f"))
}

iv_add_rows <- tibble::tribble(
  ~term, ~`100 km`, ~`150 km`, ~`Recentered IV`,
  "First-stage F", fstat(fs_100), fstat(fs_150), fstat(fs_recentered)
)

tab_iv_designs_path <- file.path(output_dir, "tab_robust_iv_designs.tex")

modelsummary(
  list(
    "100 km" = cf_100,
    "150 km" = cf_150,
    "Recentered IV" = cf_recentered
  ),
  coef_map = c(
    "log_ma_bilateral_5" = "Log market access",
    "v_hat" = "$\\hat v_{it}$"
  ),
  gof_map = c("nobs"),
  add_rows = iv_add_rows,
  stars = stars_note,
  fmt = 3,
  escape = FALSE,
  title = "Alternative IV designs",
  notes = table_note(
    "Dependent variable: annual forest loss in hectares.",
    "All columns are control-function PPML estimates with district and year fixed effects, baseline-forest weights, and district-clustered standard errors.",
    "The 100 km and 150 km instruments are log distant-market-access measures excluding destinations within the indicated radius; the recentered IV is realized log market access net of its expected value under reshuffled road-project completion years.",
    "Each column uses the corresponding linear first stage to recover the residual $\\\\hat v_{it}$, which is then included in the PPML equation."
  ),
  output = tab_iv_designs_path
)

wrap_table_notes(tab_iv_designs_path)

# ------------------------------------------------------------
# Appendix first-stage table
# ------------------------------------------------------------

extract_within_r2 <- function(model) {
  stat <- fitstat(model, "wr2")
  stat <- as.numeric(unlist(stat))
  stat <- stat[is.finite(stat)]
  if (length(stat) == 0) return(NA_real_)
  round(stat[[1]], 3)
}

fs_add_rows <- tibble::tribble(
  ~term, ~`100 km`, ~`150 km`, ~`Recentered IV`,
  "First-stage F", fstat(fs_100), fstat(fs_150), fstat(fs_recentered),
  "Within R2", fmt_value(extract_within_r2(fs_100), 3), fmt_value(extract_within_r2(fs_150), 3), fmt_value(extract_within_r2(fs_recentered), 3)
)

tab_app_fs_path <- file.path(output_dir, "tab_app_robust_first_stage.tex")

modelsummary(
  list(
    "100 km" = fs_100,
    "150 km" = fs_150,
    "Recentered IV" = fs_recentered
  ),
  coef_map = c(
    "iv_distant_100" = "Instrument",
    "iv_distant_150" = "Instrument",
    "iv_recentered_log_ma_bilateral_theta" = "Instrument"
  ),
  gof_map = c("nobs", "r.squared"),
  add_rows = fs_add_rows,
  stars = stars_note,
  fmt = 3,
  title = "Appendix: First-stage results for alternative IV designs",
  notes = table_note(
    "Dependent variable: log bilateral market access.",
    "All columns use district and year fixed effects, baseline-forest weights, and district-clustered standard errors.",
    "The 100 km and 150 km instruments are log distant-market-access measures excluding destinations within the indicated radius; the recentered IV is realized log market access net of its expected value under reshuffled road-project completion years.",
    "First-stage F is the cluster-robust Wald statistic on the excluded instrument."
  ),
  output = tab_app_fs_path
)

wrap_table_notes(tab_app_fs_path)

# ------------------------------------------------------------
# Appendix reduced-form table
# ------------------------------------------------------------

rf_100 <- fepois(
  loss_ha ~ iv_distant_100 | district_id + year,
  data = reg,
  weights = ~baseline_forest_ha,
  cluster = ~district_id
)

rf_150 <- fepois(
  loss_ha ~ iv_distant_150 | district_id + year,
  data = reg,
  weights = ~baseline_forest_ha,
  cluster = ~district_id
)

rf_recentered <- fepois(
  loss_ha ~ iv_recentered_log_ma_bilateral_theta | district_id + year,
  data = reg,
  weights = ~baseline_forest_ha,
  cluster = ~district_id
)

tab_app_rf_path <- file.path(output_dir, "tab_app_robust_reduced_form.tex")

modelsummary(
  list(
    "100 km" = rf_100,
    "150 km" = rf_150,
    "Recentered IV" = rf_recentered
  ),
  coef_map = c(
    "iv_distant_100" = "Instrument",
    "iv_distant_150" = "Instrument",
    "iv_recentered_log_ma_bilateral_theta" = "Instrument"
  ),
  gof_map = c("nobs"),
  stars = stars_note,
  fmt = 3,
  escape = FALSE,
  title = "Appendix: Reduced-form results for alternative IV designs",
  notes = table_note(
    "Dependent variable: annual forest loss in hectares.",
    "All columns are reduced-form PPML estimates with district and year fixed effects, baseline-forest weights, and district-clustered standard errors.",
    "The 100 km and 150 km instruments are log distant-market-access measures excluding destinations within the indicated radius; the recentered IV is realized log market access net of its expected value under reshuffled road-project completion years."
  ),
  output = tab_app_rf_path
)

wrap_table_notes(tab_app_rf_path)

message("Saved:")
message("  - ", tab_ma_defs_path)
message("  - ", tab_iv_designs_path)
message("  - ", tab_app_fs_path)
message("  - ", tab_app_rf_path)
