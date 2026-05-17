#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(tidyverse)
})

# Build a household-wave panel of non-farm enterprise outcomes from GSPS Section 5.
# The file is merged onto the existing agriculture-based panel, so the resulting
# sample measures diversification among agricultural households rather than full
# exit from farming.

base_gsps <- file.path("data", "raw", "gsps")
output_dir <- file.path("data", "intermediate", "gsps")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# Start from the already-built agricultural panel so the output inherits the
# same sample definition and the same `panel_id` convention used elsewhere.
input_panel <- read_csv(
  file.path(output_dir, "gsps_input_panel_2010_2014_2018.csv"),
  show_col_types = FALSE
)

# Household financial outcomes are sums across enterprises, but if every
# enterprise-level value is missing we want the household total to remain missing.
sum_or_na <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  sum(x, na.rm = TRUE)
}

# Profit is reported in mixed time units in Waves 2-3 (day/week/two weeks/month/year).
# Following the agreed rule, first convert profit to a monthly equivalent and then
# scale by the reported number of months operated during the last 12 months.
annualize_profit <- function(profit, timeperiod, months_operated) {
  case_when(
    is.na(profit) ~ NA_real_,
    timeperiod == 1 & !is.na(months_operated) ~ profit * (365 / 12) * months_operated,
    timeperiod == 2 & !is.na(months_operated) ~ profit * (52 / 12) * months_operated,
    timeperiod == 3 & !is.na(months_operated) ~ profit * (26 / 12) * months_operated,
    timeperiod == 4 & !is.na(months_operated) ~ profit * months_operated,
    timeperiod == 5 ~ profit,
    TRUE ~ NA_real_
  )
}

count_wave2_months <- function(df) {
  # Wave 2 stores months operated as a set of checkboxes. `ELM_13 == 1` means
  # the enterprise operated all year; otherwise count the checked months 1-12.
  month_cols <- paste0("operatedduringlast12_ELM_", 1:12)
  all_year_col <- "operatedduringlast12_ELM_13"

  month_matrix <- as.matrix(df[, month_cols])
  month_counts <- rowSums(month_matrix, na.rm = TRUE)

  if_else(
    df[[all_year_col]] == 1,
    12L,
    if_else(month_counts > 0, as.integer(month_counts), NA_integer_)
  )
}

parse_month_string <- function(x) {
  # Some Wave 3 rows keep the month history in a free-form string, so parse the
  # month numbers rather than dropping those enterprises.
  map_int(x, function(value) {
    if (is.na(value)) {
      return(NA_integer_)
    }

    numbers <- str_extract_all(as.character(value), "\\d+")[[1]] %>%
      as.integer()
    numbers <- numbers[!is.na(numbers) & numbers >= 1 & numbers <= 12]

    if (length(numbers) == 0) {
      return(NA_integer_)
    }

    length(unique(numbers))
  })
}

count_wave3_months <- function(df) {
  # Prefer the Wave 3 month dummies when present, but fall back to parsing the
  # raw month string if the dummy fields are empty.
  month_cols <- paste0("monthsoperated_", 1:12)
  month_matrix <- as.matrix(df[, month_cols])
  month_counts <- rowSums(month_matrix, na.rm = TRUE)
  parsed_counts <- parse_month_string(df$monthsoperated)

  if_else(
    month_counts > 0,
    as.integer(month_counts),
    parsed_counts
  )
}

build_wave3_panel_map <- function() {
  # Reuse the exact Wave 3 remapping rule from the agricultural input build so
  # the non-farm panel lines up with the existing `panel_id` definition.
  w3_xwalk <- read_tsv(
    file.path(base_gsps, "wave3", "00_hh_info.tab"),
    show_col_types = FALSE
  ) %>%
    transmute(
      FPrimary = as.numeric(FPrimary),
      FPrimary_original = as.numeric(FPrimary_original)
    ) %>%
    filter(!is.na(FPrimary_original), FPrimary_original > 0)

  desc_counts <- w3_xwalk %>%
    count(FPrimary_original, name = "n_descendants")

  all_w3_ids <- read_tsv(
    file.path(base_gsps, "wave3", "00_hh_info.tab"),
    show_col_types = FALSE
  ) %>%
    transmute(FPrimary = as.numeric(FPrimary)) %>%
    distinct(FPrimary) %>%
    pull(FPrimary)

  safe_remap_originals <- desc_counts %>%
    filter(n_descendants == 1, !FPrimary_original %in% all_w3_ids) %>%
    pull(FPrimary_original)

  list(
    w3_xwalk = w3_xwalk,
    desc_counts = desc_counts,
    safe_remap_originals = safe_remap_originals
  )
}

remap_wave3_panel_id <- function(df, panel_map) {
  df %>%
    left_join(panel_map$w3_xwalk, by = "FPrimary") %>%
    left_join(panel_map$desc_counts, by = "FPrimary_original") %>%
    mutate(
      is_renumbered = !is.na(FPrimary_original),
      panel_id = if_else(
        is_renumbered & FPrimary_original %in% panel_map$safe_remap_originals,
        FPrimary_original,
        FPrimary
      )
    ) %>%
    select(-FPrimary_original, -n_descendants, -is_renumbered)
}

panel_map <- build_wave3_panel_map()

# Wave 1 has a clean household-level screener for any non-farm enterprise, but
# the financial fields are too sparse to support a consistent household outcome.
w1_nonfarm <- read_tsv(
  file.path(base_gsps, "wave1", "nonfarm_enterprise", "s5a0.tab"),
  show_col_types = FALSE
) %>%
  transmute(
    panel_id = as.numeric(FPrimary),
    wave = 1L,
    hh_has_nonfarm_enterprise = as.integer(as.numeric(s5a_0) == 1),
    nonfarm_profit_annual_raw = NA_real_,
    nonfarm_revenue_annual_raw = NA_real_
  )

# In Wave 2, appearance in the detailed enterprise file is the most reliable
# indicator that the household operated a non-farm enterprise. The preroster
# `knowbiz` codes do not align cleanly with the detailed file, so they are not
# used to define the main binary.
w2_financials <- read_tsv(
  file.path(base_gsps, "wave2", "nonfarm_enterprise", "05ai_basicinfo.tab"),
  show_col_types = FALSE
) %>%
  mutate(
    FPrimary = as.numeric(FPrimary),
    months_operated = count_wave2_months(pick(everything())),
    annual_profit = annualize_profit(
      profit = as.numeric(profit),
      timeperiod = as.numeric(timeperiod),
      months_operated = months_operated
    ),
    annual_revenue = if_else(
      !is.na(averagesalesaverage) & !is.na(months_operated),
      as.numeric(averagesalesaverage) * months_operated,
      NA_real_
    )
  ) %>%
  group_by(FPrimary) %>%
  summarise(
    panel_id = first(FPrimary),
    wave = 2L,
    hh_has_nonfarm_enterprise = 1L,
    nonfarm_profit_annual_raw = sum_or_na(annual_profit),
    nonfarm_revenue_annual_raw = sum_or_na(annual_revenue),
    .groups = "drop"
  ) %>%
  select(
    panel_id, wave, hh_has_nonfarm_enterprise,
    nonfarm_profit_annual_raw, nonfarm_revenue_annual_raw
  )

# Wave 3 enterprise participation comes from the business roster and must be
# remapped through the Wave 3 crosswalk before it can merge back to `panel_id`.
w3_binary <- read_tsv(
  file.path(base_gsps, "wave3", "nonfarm_enterprise", "05_bizsection.tab"),
  show_col_types = FALSE
) %>%
  transmute(FPrimary = as.numeric(FPrimary)) %>%
  distinct(FPrimary) %>%
  remap_wave3_panel_id(panel_map) %>%
  distinct(panel_id) %>%
  transmute(
    panel_id = as.numeric(panel_id),
    wave = 3L,
    hh_has_nonfarm_enterprise = 1L
  )

# Financial outcomes in Wave 3 come from the detailed enterprise file and are
# aggregated to the remapped household identifier.
w3_financials <- read_tsv(
  file.path(base_gsps, "wave3", "nonfarm_enterprise", "05ai_basicinfo.tab"),
  show_col_types = FALSE
) %>%
  mutate(
    FPrimary = as.numeric(FPrimary),
    months_operated = count_wave3_months(pick(everything())),
    annual_profit = annualize_profit(
      profit = as.numeric(profit),
      timeperiod = as.numeric(timeperiod),
      months_operated = months_operated
    ),
    annual_revenue = if_else(
      !is.na(averagesalesaverage) & !is.na(months_operated),
      as.numeric(averagesalesaverage) * months_operated,
      NA_real_
    )
  ) %>%
  select(FPrimary, annual_profit, annual_revenue) %>%
  remap_wave3_panel_id(panel_map) %>%
  group_by(panel_id) %>%
  summarise(
    wave = 3L,
    nonfarm_profit_annual_raw = sum_or_na(annual_profit),
    nonfarm_revenue_annual_raw = sum_or_na(annual_revenue),
    .groups = "drop"
  )

w3_nonfarm <- w3_binary %>%
  left_join(w3_financials, by = c("panel_id", "wave"))

nonfarm_vars <- bind_rows(w1_nonfarm, w2_financials, w3_nonfarm) %>%
  arrange(panel_id, wave)

stopifnot(!any(duplicated(nonfarm_vars %>% select(panel_id, wave))))

# Merge back to the agriculture panel and enforce the coding rule:
# - no enterprise => binary = 0 and financial outcomes = 0 in Waves 2-3
# - Wave 1 financial outcomes stay NA because the source data are too sparse
# - enterprise households with unusable financial fields remain NA
nonfarm_panel <- input_panel %>%
  left_join(nonfarm_vars, by = c("panel_id", "wave")) %>%
  mutate(
    hh_has_nonfarm_enterprise = replace_na(hh_has_nonfarm_enterprise, 0L),
    nonfarm_profit_annual_raw = case_when(
      wave == 1L ~ NA_real_,
      hh_has_nonfarm_enterprise == 0L ~ 0,
      TRUE ~ nonfarm_profit_annual_raw
    ),
    nonfarm_revenue_annual_raw = case_when(
      wave == 1L ~ NA_real_,
      hh_has_nonfarm_enterprise == 0L ~ 0,
      TRUE ~ nonfarm_revenue_annual_raw
    )
  ) %>%
  arrange(panel_id, year)

stopifnot(nrow(nonfarm_panel) == nrow(input_panel))
stopifnot(!any(duplicated(nonfarm_panel %>% select(panel_id, wave))))

output_file <- file.path(output_dir, "gsps_nonfarm_panel.csv")
write_csv(nonfarm_panel, output_file)

# Report simple build diagnostics so it is easy to check whether future edits
# still reproduce the expected enterprise counts by wave.
wave_counts <- nonfarm_panel %>%
  group_by(wave) %>%
  summarise(
    households = n(),
    enterprise_households = sum(hh_has_nonfarm_enterprise, na.rm = TRUE),
    enterprise_hh_with_profit = sum(
      hh_has_nonfarm_enterprise == 1L & !is.na(nonfarm_profit_annual_raw),
      na.rm = TRUE
    ),
    enterprise_hh_with_revenue = sum(
      hh_has_nonfarm_enterprise == 1L & !is.na(nonfarm_revenue_annual_raw),
      na.rm = TRUE
    ),
    .groups = "drop"
  )

cat("Saved:", output_file, "\n")
cat("Rows:", nrow(nonfarm_panel), "\n")
cat("Households:", n_distinct(nonfarm_panel$panel_id), "\n")
print(wave_counts)
