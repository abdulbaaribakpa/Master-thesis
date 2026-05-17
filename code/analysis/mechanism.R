# ============================================================
# Mechanism tables for Chapter 4
#   Main:         tab_mechanism.tex      (district-year FE)
#   Robustness:   tab_mechanism_fd.tex   (first differences)
# ============================================================

library(dplyr)
library(readr)
library(fixest)
library(modelsummary)
library(here)

dir.create(here("output", "tables"), recursive = TRUE, showWarnings = FALSE)

fit_talltblr_to_linewidth <- function(path, stub_weight = 1.8) {
  tex <- readLines(path)

  centering_idx <- grep("^\\\\centering\\s*$", tex)[1]
  if (!is.na(centering_idx)) {
    next_idx <- centering_idx + 1L
    if (next_idx > length(tex) || !grepl("^\\\\small\\s*$", tex[next_idx])) {
      tex <- append(tex, "\\small", after = centering_idx)
    }
  }

  opts_close <- grep("^\\s*\\]", tex)[1]
  end_idx <- grep("\\\\end\\{talltblr\\}", tex)[1]
  if (is.na(opts_close) || is.na(end_idx)) {
    writeLines(tex, path)
    return(invisible(path))
  }

  spec_open <- opts_close + grep("^\\s*\\{", tex[(opts_close + 1):end_idx])[1]
  spec_close <- spec_open + grep("^\\s*\\}", tex[(spec_open + 1):end_idx])[1]

  if (is.na(spec_open) || is.na(spec_close) || spec_close <= spec_open + 1) {
    writeLines(tex, path)
    return(invisible(path))
  }

  spec <- tex[(spec_open + 1):(spec_close - 1)]

  width_idx <- grep("^\\s*width\\s*=\\{.*\\},\\s*$", spec)[1]
  if (is.na(width_idx)) {
    spec <- append(spec, "width={1\\linewidth},", after = 0)
  } else {
    spec[width_idx] <- "width={1\\linewidth},"
  }

  colspec_idx <- grep("^\\s*colspec\\s*=\\{.*\\},\\s*$", spec)[1]
  if (!is.na(colspec_idx)) {
    col_count <- lengths(regmatches(spec[colspec_idx], gregexpr("Q\\[|X\\[", spec[colspec_idx], perl = TRUE)))
    model_cols <- max(col_count - 1L, 1L)
    spec[colspec_idx] <- sprintf(
      "colspec={X[%s,l]%s},",
      format(stub_weight, trim = TRUE),
      paste(rep("X[1,c]", model_cols), collapse = "")
    )
  }

  tex <- c(tex[seq_len(spec_open)], spec, tex[spec_close:length(tex)])
  writeLines(tex, path)
  invisible(path)
}

# ------------------------------------------------------------
# 1. Load household panel
# ------------------------------------------------------------
df <- read_csv(here("data", "final", "gsps_analysis_panel.csv"), show_col_types = FALSE)

# ------------------------------------------------------------
# 2. Collapse to district-year sample means
# ------------------------------------------------------------
cell <- df %>%
  group_by(district_id, year) %>%
  summarise(
    log_ma_bilateral_5        = first(log_ma_bilateral_5),
    hh_used_fertilizer        = mean(hh_used_fertilizer, na.rm = TRUE),
    hh_used_pesticide         = mean(hh_used_pesticide, na.rm = TRUE),
    hh_used_purchased_seed    = mean(hh_used_purchased_seed, na.rm = TRUE),
    hh_used_tractor           = mean(hh_used_tractor, na.rm = TRUE),
    hh_total_area_ha          = mean(hh_total_area_ha, na.rm = TRUE),
    hh_has_nonfarm_enterprise = mean(hh_has_nonfarm_enterprise, na.rm = TRUE),
    .groups = "drop"
  )

message("District-year cells: ", nrow(cell))

# ------------------------------------------------------------
# 3. Main regressions: district-year FE
# ------------------------------------------------------------
m1 <- feols(hh_used_fertilizer        ~ log_ma_bilateral_5 | district_id + year, cell, vcov = ~district_id)
m2 <- feols(hh_used_pesticide         ~ log_ma_bilateral_5 | district_id + year, cell, vcov = ~district_id)
m3 <- feols(hh_used_purchased_seed    ~ log_ma_bilateral_5 | district_id + year, cell, vcov = ~district_id)
m4 <- feols(hh_used_tractor           ~ log_ma_bilateral_5 | district_id + year, cell, vcov = ~district_id)
m5 <- feols(hh_total_area_ha          ~ log_ma_bilateral_5 | district_id + year, cell, vcov = ~district_id)
m6 <- feols(hh_has_nonfarm_enterprise ~ log_ma_bilateral_5 | district_id + year, cell, vcov = ~district_id)

main_models <- list(
  "Fertilizer"     = m1,
  "Pesticide"      = m2,
  "Purchased seed" = m3,
  "Tractor"        = m4,
  "Area (ha)"      = m5,
  "Non-farm"       = m6
)

# ------------------------------------------------------------
# 4. First-difference panel
# ------------------------------------------------------------
fd <- cell %>%
  arrange(district_id, year) %>%
  group_by(district_id) %>%
  mutate(
    period = paste0(lag(year), "-", year),
    d_log_ma_bilateral_5        = log_ma_bilateral_5        - lag(log_ma_bilateral_5),
    d_hh_used_fertilizer        = hh_used_fertilizer        - lag(hh_used_fertilizer),
    d_hh_used_pesticide         = hh_used_pesticide         - lag(hh_used_pesticide),
    d_hh_used_purchased_seed    = hh_used_purchased_seed    - lag(hh_used_purchased_seed),
    d_hh_used_tractor           = hh_used_tractor           - lag(hh_used_tractor),
    d_hh_total_area_ha          = hh_total_area_ha          - lag(hh_total_area_ha),
    d_hh_has_nonfarm_enterprise = hh_has_nonfarm_enterprise - lag(hh_has_nonfarm_enterprise)
  ) %>%
  ungroup() %>%
  filter(period %in% c("2010-2014", "2014-2018"))

# ------------------------------------------------------------
# 5. First-difference regressions
# ------------------------------------------------------------
f1 <- feols(d_hh_used_fertilizer        ~ d_log_ma_bilateral_5 | period, fd, vcov = ~district_id)
f2 <- feols(d_hh_used_pesticide         ~ d_log_ma_bilateral_5 | period, fd, vcov = ~district_id)
f3 <- feols(d_hh_used_purchased_seed    ~ d_log_ma_bilateral_5 | period, fd, vcov = ~district_id)
f4 <- feols(d_hh_used_tractor           ~ d_log_ma_bilateral_5 | period, fd, vcov = ~district_id)
f5 <- feols(d_hh_total_area_ha          ~ d_log_ma_bilateral_5 | period, fd, vcov = ~district_id)
f6 <- feols(d_hh_has_nonfarm_enterprise ~ d_log_ma_bilateral_5 | period, fd, vcov = ~district_id)

fd_models <- list(
  "Fertilizer"     = f1,
  "Pesticide"      = f2,
  "Purchased seed" = f3,
  "Tractor"        = f4,
  "Area (ha)"      = f5,
  "Non-farm"       = f6
)

# ------------------------------------------------------------
# 6. Export LaTeX tables with modelsummary
# ------------------------------------------------------------
gof <- tibble::tribble(
  ~raw,       ~clean,        ~fmt,
  "nobs",     "N",           0,
  "r.squared","R$^2$",       3,
  "FE: district_id", "District FE", 0,
  "FE: year",        "Year FE",     0,
  "FE: period",      "Period FE",   0
)

note_main <- paste(
  "Each column reports an OLS regression of a district-wave outcome mean on lagged log market access.",
  "The sample consists of district-wave cells from matched GSPS agricultural households observed in the 2010, 2014, and 2018 waves.",
  "For binary outcomes (all except cultivated area), the outcome is the share of sampled households in the district-wave cell; cultivated area is measured as mean hectares.",
  "Market access is measured two years before the coded survey year, matching the 2010, 2014, and 2018 waves to the 2008, 2012, and 2016 road-network measures.",
  "All specifications include district and year fixed effects.",
  "Standard errors, clustered at the district level, are in parentheses."
)

note_fd <- paste(
  "Each column reports an OLS regression of the first difference of a district-wave outcome mean on the first difference of lagged log market access,",
  "stacked across the 2010--2014 and 2014--2018 intervals.",
  "Outcomes, market-access lag, and sample are defined as in the preceding table.",
  "Period fixed effects absorb common shifts between the two differenced intervals;",
  "differencing absorbs time-invariant district heterogeneity.",
  "Standard errors, clustered at the district level, are in parentheses.",
  "$^{*}p<0.10$, $^{**}p<0.05$, $^{***}p<0.01$."
)

tab_main_path <- here("output", "tables", "tab_mechanism.tex")

modelsummary(
  main_models,
  coef_map  = c("log_ma_bilateral_5" = "Log market access"),
  gof_map   = gof,
  stars     = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
  output    = tab_main_path,
  title     = "Market Access and Agricultural Input Use",
  escape    = FALSE,
  notes     = note_main
)
fit_talltblr_to_linewidth(tab_main_path)

tab_fd_path <- here("output", "tables", "tab_mechanism_fd.tex")

modelsummary(
  fd_models,
  coef_map  = c("d_log_ma_bilateral_5" = "$\\Delta$ log market access"),
  gof_map   = gof,
  stars     = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
  output    = tab_fd_path,
  title     = "Market Access and Agricultural Input Use: District First Differences, 2010--2018",
  escape    = FALSE,
  notes     = note_fd
)
fit_talltblr_to_linewidth(tab_fd_path)

message("Mechanism tables complete.")
