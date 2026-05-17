#!/usr/bin/env Rscript

# ============================================================
# Script: placebo.R
# Project: Thesis2
# Purpose:
#   Future-market-access placebo tests for the deforestation
#   analysis and input-use mechanism. The deforestation test
#   asks whether districts that gained more market access after
#   2010 already had higher cumulative deforestation before 2011.
#   The input-use test asks whether subsequent market-access
#   gains predict prior fertilizer or pesticide use.
#
# Inputs:
#   - data/final/panel_iv_nforestloss_fixed_pop2000_theta5.csv
#   - data/final/gsps_analysis_panel.csv
#   - data/final/market_access_panel_fixed_pop2000_theta5.csv
#
# Outputs:
#   - output/tables/tab_app_placebo_future_ma.tex
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(fixest)
  library(here)
  library(modelsummary)
  library(readr)
  library(tidyr)
})

output_dir <- here("output", "tables")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

options(
  modelsummary_factory_latex = "kableExtra",
  modelsummary_format_numeric_latex = "plain"
)

stars <- c("*" = 0.10, "**" = 0.05, "***" = 0.01)

# ------------------------------------------------------------
# Load annual deforestation and market-access panel
# ------------------------------------------------------------

panel <- read_csv(
  here("data", "final", "panel_iv_nforestloss_fixed_pop2000_theta5.csv"),
  show_col_types = FALSE
) |>
  mutate(
    district_id = as.character(district_id),
    year = as.integer(year)
  )

stopifnot(
  all(c("district_id", "year", "loss_ha", "baseline_forest_ha",
        "log_ma_bilateral_5") %in% names(panel)),
  all(c(2001L, 2010L, 2021L) %in% panel$year)
)

# ------------------------------------------------------------
# Construct future market-access change and pre-period outcomes
# ------------------------------------------------------------

market_access_changes <- panel |>
  filter(year %in% c(2001L, 2010L, 2021L)) |>
  select(district_id, year, log_ma_bilateral_5) |>
  pivot_wider(
    names_from = year,
    values_from = log_ma_bilateral_5,
    names_prefix = "log_ma_"
  ) |>
  mutate(
    future_d_log_ma_2010_2021 = log_ma_2021 - log_ma_2010
  )

placebo <- panel |>
  filter(year >= 2001L, year <= 2010L) |>
  summarise(
    pre_cum_loss_ha = sum(loss_ha, na.rm = TRUE),
    baseline_forest_ha = first(baseline_forest_ha),
    pre_cum_loss_share = if_else(
      baseline_forest_ha > 0,
      pre_cum_loss_ha / baseline_forest_ha,
      NA_real_
    ),
    .by = district_id
  ) |>
  left_join(
    market_access_changes,
    by = "district_id",
    relationship = "one-to-one"
  )

message("Placebo districts: ", nrow(placebo))
message(
  "Districts with zero baseline forest dropped from loss-share models: ",
  sum(is.na(placebo$pre_cum_loss_share))
)

# ------------------------------------------------------------
# Estimate future-market-access placebo regressions
# ------------------------------------------------------------

loss_share_raw <- feols(
  pre_cum_loss_share ~ future_d_log_ma_2010_2021,
  data = placebo,
  vcov = "hetero"
)

loss_share_controls <- feols(
  pre_cum_loss_share ~ future_d_log_ma_2010_2021 + log_ma_2001,
  data = placebo,
  vcov = "hetero"
)

loss_ha_raw <- feols(
  pre_cum_loss_ha ~ future_d_log_ma_2010_2021,
  data = placebo,
  vcov = "hetero"
)

loss_ha_controls <- feols(
  pre_cum_loss_ha ~ future_d_log_ma_2010_2021 + log_ma_2001,
  data = placebo,
  vcov = "hetero"
)

tab_placebo_path <- file.path(output_dir, "tab_app_placebo_future_ma.tex")

# ------------------------------------------------------------
# Mechanism placebo: future market access and input use
# ------------------------------------------------------------

gsps <- read_csv(
  here("data", "final", "gsps_analysis_panel.csv"),
  show_col_types = FALSE
) |>
  mutate(
    district_id = as.character(district_id),
    year = as.integer(year)
  )

required_gsps_cols <- c(
  "district_id", "year", "hh_used_fertilizer", "hh_used_pesticide"
)

stopifnot(
  all(required_gsps_cols %in% names(gsps)),
  all(c(2010L, 2014L, 2018L) %in% gsps$year)
)

input_cells <- gsps |>
  filter(year %in% c(2010L, 2014L, 2018L)) |>
  summarise(
    hh_used_fertilizer = mean(hh_used_fertilizer, na.rm = TRUE),
    hh_used_pesticide = mean(hh_used_pesticide, na.rm = TRUE),
    .by = c(district_id, year)
  )

annual_ma <- read_csv(
  here("data", "final", "market_access_panel_fixed_pop2000_theta5.csv"),
  show_col_types = FALSE
) |>
  transmute(
    district_id = as.character(origin_id),
    year = as.integer(year),
    log_ma_bilateral_5 = log_ma_bilateral_5
  )

stopifnot(
  all(c("district_id", "year", "log_ma_bilateral_5") %in% names(annual_ma)),
  all(c(2010L, 2014L, 2018L, 2021L) %in% annual_ma$year)
)

input_future_ma <- annual_ma |>
  filter(year %in% c(2010L, 2014L, 2018L, 2021L)) |>
  pivot_wider(
    names_from = year,
    values_from = log_ma_bilateral_5,
    names_prefix = "log_ma_"
  ) |>
  transmute(
    district_id,
    future_d_log_ma_2010 = log_ma_2014 - log_ma_2010,
    future_d_log_ma_2014 = log_ma_2018 - log_ma_2014,
    future_d_log_ma_2018 = log_ma_2021 - log_ma_2018
  ) |>
  pivot_longer(
    cols = starts_with("future_d_log_ma_"),
    names_to = "year",
    values_to = "future_d_log_ma"
  ) |>
  mutate(
    year = as.integer(sub("future_d_log_ma_", "", year))
  )

input_placebo <- input_cells |>
  left_join(
    input_future_ma,
    by = c("district_id", "year"),
    relationship = "many-to-one"
  ) |>
  filter(is.finite(future_d_log_ma))

message("Input placebo district-wave cells: ", nrow(input_placebo))

fertilizer_placebo <- feols(
  hh_used_fertilizer ~ future_d_log_ma | district_id + year,
  data = input_placebo,
  vcov = ~district_id
)

pesticide_placebo <- feols(
  hh_used_pesticide ~ future_d_log_ma | district_id + year,
  data = input_placebo,
  vcov = ~district_id
)

# ------------------------------------------------------------
# Export combined placebo table
# ------------------------------------------------------------

combined_placebo_rows <- tibble::tribble(
  ~term, ~`Forest loss share`, ~`Fertilizer`, ~`Pesticide`,
  "Baseline MA control", "Yes", "", "",
  "District FE", "", "Yes", "Yes",
  "Year FE", "", "Yes", "Yes"
)

modelsummary(
  list(
    "Forest loss share" = loss_share_controls,
    "Fertilizer" = fertilizer_placebo,
    "Pesticide" = pesticide_placebo
  ),
  coef_map = c(
    "future_d_log_ma_2010_2021" = "Future $\\Delta$ log MA, 2010--2021",
    "future_d_log_ma" = "Future $\\Delta$ log MA, next period"
  ),
  gof_map = c("nobs", "r.squared"),
  add_rows = combined_placebo_rows,
  stars = stars,
  fmt = 3,
  escape = FALSE,
  title = "Future Market-Access Placebo Checks",
  notes = paste(
    "Column 1 reports a cross-sectional placebo for forest loss.",
    "The dependent variable is cumulative forest loss from 2001 to 2010 divided by baseline forest cover in 2000.",
    "The placebo regressor is future log market-access growth from 2010 to 2021.",
    "The forest-loss specification controls for log market access in 2001.",
    "Columns 2 and 3 report panel placebo tests for the input-use mechanism.",
    "The dependent variables are district-wave shares of sampled GSPS households using fertilizer or pesticide.",
    "For these columns, the placebo regressor is the subsequent change in log market access after each survey wave:",
    "2010 outcomes are paired with 2010--2014 growth, 2014 outcomes with 2014--2018 growth, and 2018 outcomes with 2018--2021 growth.",
    "Input-use specifications include district and wave fixed effects, with standard errors clustered by district.",
    "The forest-loss specification uses heteroskedasticity-robust standard errors and excludes districts with zero baseline forest cover."
  ),
  output = tab_placebo_path
)

table_tex <- readLines(tab_placebo_path, warn = FALSE)
table_tex <- sub(
  "^\\\\caption\\{Future Market-Access Placebo Checks\\}$",
  "\\\\caption{Future Market-Access Placebo Checks}\n\\\\label{tab:app_placebo_future_ma}",
  table_tex
)
table_tex <- sub(
  "^\\\\begin\\{tabular\\}\\[t\\]\\{lccc\\}$",
  "\\\\small\n\\\\begin{tabular}[t]{lccc}",
  table_tex
)
table_tex <- sub(
  "\\\\multicolumn\\{4\\}\\{l\\}\\{\\\\rule\\{0pt\\}\\{1em\\}",
  "\\\\multicolumn{4}{p{0.92\\\\linewidth}}{\\\\raggedright \\\\footnotesize \\\\rule{0pt}{1em}",
  table_tex
)
writeLines(table_tex, tab_placebo_path)

message("Saved:")
message("  - ", tab_placebo_path)
