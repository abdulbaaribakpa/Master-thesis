# ============================================================
# Script: 09_build_final_deforestation_panel.R
# Project: Market Access Analysis - Ghana
# Purpose:
#   Promote the annual fixed-population 2000 regression panel to
#   the final analysis panel used by the thesis scripts.
#
# Inputs:
#   - data/intermediate/regression_panel_fixed_pop2000_theta5.csv
#
# Output:
#   - data/final/panel_iv_nforestloss_fixed_pop2000_theta5.csv
# ============================================================

library(dplyr)
library(here)

theta_label <- "5"

panel_iv_nforestloss <- read.csv(
  here("data", "intermediate", sprintf("regression_panel_fixed_pop2000_theta%s.csv", theta_label)),
  stringsAsFactors = FALSE
) %>%
  mutate(
    district_id = as.character(district_id),
    year = as.integer(year)
  )

write.csv(
  panel_iv_nforestloss,
  here("data", "final", sprintf("panel_iv_nforestloss_fixed_pop2000_theta%s.csv", theta_label)),
  row.names = FALSE
)

message("Saved: data/final/panel_iv_nforestloss_fixed_pop2000_theta", theta_label, ".csv")
