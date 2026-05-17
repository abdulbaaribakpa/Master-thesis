#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(tidyverse)
})

# Build the final GSPS analysis panel used in household regressions. This now
# starts from the non-farm panel so the final file contains both the original
# agricultural outcomes and the Section 5 non-farm enterprise variables.

intermediate_dir <- file.path("data", "intermediate", "gsps")
final_dir <- file.path("data", "final")
dir.create(intermediate_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(final_dir, recursive = TRUE, showWarnings = FALSE)

input_panel <- read_csv(
  file.path(intermediate_dir, "gsps_nonfarm_panel.csv"),
  show_col_types = FALSE
)

market_access <- read_csv(
  file.path(final_dir, "panel_iv_nforestloss_fixed_pop2000_theta5.csv"),
  show_col_types = FALSE
) %>%
  transmute(
    district_id = as.numeric(district_id),
    ma_year = as.integer(year),
    district_name_ma = district_name,
    IPUM2000_ma = as.numeric(IPUM2000),
    ma_bilateral_theta_5 = as.numeric(ma_bilateral_theta_5),
    log_ma_bilateral_5 = as.numeric(log_ma_bilateral_5)
  ) %>%
  filter(ma_year %in% c(2008L, 2012L, 2016L)) %>%
  distinct(district_id, ma_year, .keep_all = TRUE)

merged <- input_panel %>%
  mutate(
    district_id = as.numeric(district_id),
    year = as.integer(year),
    ma_year = case_when(
      year == 2010L ~ 2008L,
      year == 2014L ~ 2012L,
      year == 2018L ~ 2016L,
      TRUE ~ NA_integer_
    )
  ) %>%
  left_join(market_access, by = c("district_id", "ma_year"))

ma_file <- file.path(intermediate_dir, "market_access_gsps_ma_years_2008_2012_2016.csv")
merged_file <- file.path(final_dir, "gsps_analysis_panel.csv")

write_csv(market_access, ma_file)
write_csv(merged, merged_file)

cat("Saved:", ma_file, "\n")
cat("Saved:", merged_file, "\n")
cat("Matched MA rows:", sum(!is.na(merged$log_ma_bilateral_5)), "of", nrow(merged), "\n")
