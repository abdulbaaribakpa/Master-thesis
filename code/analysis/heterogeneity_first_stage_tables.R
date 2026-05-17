#!/usr/bin/env Rscript

# ============================================================
# Script: heterogeneity_first_stage_tables.R
# Project: Thesis2
# Purpose:
#   Rebuild appendix first-stage tables for heterogeneity
#   specifications on the exact PPML estimation samples used by
#   the corresponding outcome columns.
#
# Outputs:
#   - output/tables/tab_app_ecozone_first_stage.tex
#   - output/tables/tab_app_reserve_first_stage.tex
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(fixest)
  library(here)
  library(readr)
})

output_dir <- here("output", "tables")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

panel <- readr::read_csv(
  here("data", "final", "panel_iv_nforestloss_fixed_pop2000_theta5.csv"),
  show_col_types = FALSE
) |>
  dplyr::mutate(
    district_id = as.character(district_id),
    year = as.integer(year)
  )

distant_iv <- readr::read_csv(
  here("data", "final", "distant_market_access_iv_fixed_pop2000_theta5.csv"),
  show_col_types = FALSE
) |>
  dplyr::transmute(
    district_id = as.character(district_id),
    year = as.integer(year),
    log_ma_actual_theta,
    log_ma_distant_theta5_100km
  )

reg <- panel |>
  dplyr::left_join(distant_iv, by = c("district_id", "year"))

star <- function(p_value) {
  dplyr::case_when(
    is.na(p_value) ~ "",
    p_value < 0.01 ~ "***",
    p_value < 0.05 ~ "**",
    p_value < 0.10 ~ "*",
    TRUE ~ ""
  )
}

coef_cell <- function(model, term) {
  ct <- fixest::coeftable(model)
  paste0(formatC(ct[term, "Estimate"], digits = 3, format = "f"),
         star(ct[term, "Pr(>|t|)"]))
}

se_cell <- function(model, term) {
  ct <- fixest::coeftable(model)
  paste0("(", formatC(ct[term, "Std. Error"], digits = 3, format = "f"), ")")
}

fstat <- function(model) {
  formatC(fixest::fitstat(model, "wf")$wf$stat, digits = 1, format = "f")
}

fmt_n <- function(model) {
  formatC(stats::nobs(model), format = "d", big.mark = ",")
}

# ------------------------------------------------------------
# Ecological-zone heterogeneity first stage
# ------------------------------------------------------------

ecozones <- readr::read_csv(
  here("data", "final", "ecological_zones.csv"),
  show_col_types = FALSE
) |>
  dplyr::transmute(
    district_id = as.character(DIST2000),
    zone4 = dplyr::case_when(
      eco_zone %in% c("Wet evergreen", "Moist evergreen", "Decidous forest") ~ "Forest belt",
      eco_zone == "Transitional zone" ~ "Transition",
      eco_zone == "Coastal savanna" ~ "Coastal savanna",
      eco_zone %in% c("Guinea savanna", "Sudan savanna") ~ "Northern savanna",
      TRUE ~ NA_character_
    )
  )

eco_reg <- reg |>
  dplyr::left_join(ecozones, by = "district_id") |>
  dplyr::mutate(
    zone4 = factor(
      zone4,
      levels = c("Forest belt", "Transition", "Coastal savanna", "Northern savanna")
    )
  ) |>
  dplyr::filter(!is.na(zone4))

eco_ppml_unweighted <- fixest::fepois(
  loss_ha ~ log_ma_actual_theta * zone4 | district_id + year,
  data = eco_reg,
  cluster = ~district_id,
  notes = FALSE
)

eco_ppml_weighted <- fixest::fepois(
  loss_ha ~ log_ma_actual_theta * zone4 | district_id + year,
  data = eco_reg,
  weights = ~baseline_forest_ha,
  cluster = ~district_id,
  notes = FALSE
)

eco_fs_unweighted <- fixest::feols(
  log_ma_actual_theta ~ log_ma_distant_theta5_100km * zone4 | district_id + year,
  data = eco_reg[fixest::obs(eco_ppml_unweighted), , drop = FALSE],
  vcov = ~district_id,
  notes = FALSE
)

eco_fs_weighted <- fixest::feols(
  log_ma_actual_theta ~ log_ma_distant_theta5_100km * zone4 | district_id + year,
  data = eco_reg[fixest::obs(eco_ppml_weighted), , drop = FALSE],
  weights = ~baseline_forest_ha,
  vcov = ~district_id,
  notes = FALSE
)

eco_terms <- c(
  "log_ma_distant_theta5_100km",
  "log_ma_distant_theta5_100km:zone4Transition",
  "log_ma_distant_theta5_100km:zone4Coastal savanna",
  "log_ma_distant_theta5_100km:zone4Northern savanna"
)

eco_tex <- c(
  "\\begin{table}",
  "\\centering",
  "\\begin{talltblr}[         %% tabularray outer open",
  "caption={First stage for ecological-zone heterogeneity},",
  "label={tab:app_ecozone_first_stage},",
  "note{}={* p \\num{< 0.1}, ** p \\num{< 0.05}, *** p \\num{< 0.01}},",
  "note{ }={Dependent variable is log market access. Standard errors are clustered at the district level. The omitted ecological-zone group is the forest belt. Each first stage is estimated on the exact PPML estimation sample used by the corresponding heterogeneity column.},",
  "]                     %% tabularray outer close",
  "{                     %% tabularray inner open",
  "colspec={Q[]Q[]Q[]},",
  "hline{2}={1-3}{solid, black, 0.05em},",
  "hline{1}={1-3}{solid, black, 0.1em},",
  "hline{10}={1-3}{solid, black, 0.03em},",
  "hline{15}={1-3}{solid, black, 0.1em},",
  "column{2-3}={}{halign=c},",
  "column{1}={}{halign=l},",
  "}                     %% tabularray inner close",
  "& (1) & (2) \\\\",
  paste0("Distant IV (Forest belt) & ", coef_cell(eco_fs_unweighted, eco_terms[1]), " & ", coef_cell(eco_fs_weighted, eco_terms[1]), " \\\\"),
  paste0("& ", se_cell(eco_fs_unweighted, eco_terms[1]), " & ", se_cell(eco_fs_weighted, eco_terms[1]), " \\\\"),
  paste0("Distant IV $\\times$ Transition & ", coef_cell(eco_fs_unweighted, eco_terms[2]), " & ", coef_cell(eco_fs_weighted, eco_terms[2]), " \\\\"),
  paste0("& ", se_cell(eco_fs_unweighted, eco_terms[2]), " & ", se_cell(eco_fs_weighted, eco_terms[2]), " \\\\"),
  paste0("Distant IV $\\times$ Coastal savanna & ", coef_cell(eco_fs_unweighted, eco_terms[3]), " & ", coef_cell(eco_fs_weighted, eco_terms[3]), " \\\\"),
  paste0("& ", se_cell(eco_fs_unweighted, eco_terms[3]), " & ", se_cell(eco_fs_weighted, eco_terms[3]), " \\\\"),
  paste0("Distant IV $\\times$ Northern savanna & ", coef_cell(eco_fs_unweighted, eco_terms[4]), " & ", coef_cell(eco_fs_weighted, eco_terms[4]), " \\\\"),
  paste0("& ", se_cell(eco_fs_unweighted, eco_terms[4]), " & ", se_cell(eco_fs_weighted, eco_terms[4]), " \\\\"),
  paste0("Observations & ", fmt_n(eco_fs_unweighted), " & ", fmt_n(eco_fs_weighted), " \\\\"),
  paste0("Joint Wald F & ", fstat(eco_fs_unweighted), " & ", fstat(eco_fs_weighted), " \\\\"),
  "District FE & Yes & Yes \\\\",
  "Year FE & Yes & Yes \\\\",
  "Baseline-forest weights & No & Yes \\\\",
  "\\end{talltblr}",
  "\\end{table}"
)

writeLines(eco_tex, file.path(output_dir, "tab_app_ecozone_first_stage.tex"))

# ------------------------------------------------------------
# Forest-reserve heterogeneity first stage
# ------------------------------------------------------------

reserve <- readr::read_csv(
  here("data", "final", "forest_reserve_shares_pre2001.csv"),
  show_col_types = FALSE
) |>
  dplyr::transmute(
    district_id = as.character(district_id),
    reserve_exposure_std = as.numeric(scale(forest_reserve_share_district))
  )

reserve_reg <- reg |>
  dplyr::left_join(reserve, by = "district_id") |>
  dplyr::mutate(
    iv_x_reserve = log_ma_distant_theta5_100km * reserve_exposure_std
  ) |>
  dplyr::filter(!is.na(reserve_exposure_std), !is.na(iv_x_reserve))

reserve_ppml_unweighted <- fixest::fepois(
  loss_ha ~ log_ma_actual_theta * reserve_exposure_std | district_id + year,
  data = reserve_reg,
  cluster = ~district_id,
  notes = FALSE
)

reserve_ppml_weighted <- fixest::fepois(
  loss_ha ~ log_ma_actual_theta * reserve_exposure_std | district_id + year,
  data = reserve_reg,
  weights = ~baseline_forest_ha,
  cluster = ~district_id,
  notes = FALSE
)

reserve_fs_unweighted <- fixest::feols(
  log_ma_actual_theta ~ log_ma_distant_theta5_100km + iv_x_reserve | district_id + year,
  data = reserve_reg[fixest::obs(reserve_ppml_unweighted), , drop = FALSE],
  vcov = ~district_id,
  notes = FALSE
)

reserve_fs_weighted <- fixest::feols(
  log_ma_actual_theta ~ log_ma_distant_theta5_100km + iv_x_reserve | district_id + year,
  data = reserve_reg[fixest::obs(reserve_ppml_weighted), , drop = FALSE],
  weights = ~baseline_forest_ha,
  vcov = ~district_id,
  notes = FALSE
)

reserve_tex <- c(
  "\\begin{table}",
  "\\centering",
  "\\begin{talltblr}[         %% tabularray outer open",
  "caption={First stage for forest-reserve heterogeneity},",
  "label={tab:app_reserve_first_stage},",
  "note{}={* p \\num{< 0.1}, ** p \\num{< 0.05}, *** p \\num{< 0.01}},",
  "note{ }={Dependent variable is log market access. Standard errors are clustered at the district level. Reserve exposure is pre-2001 forest reserve area divided by district area, standardized to mean zero and unit standard deviation. Each first stage is estimated on the exact PPML estimation sample used by the corresponding heterogeneity column.},",
  "]                     %% tabularray outer close",
  "{                     %% tabularray inner open",
  "colspec={Q[]Q[]Q[]},",
  "hline{2}={1-3}{solid, black, 0.05em},",
  "hline{1}={1-3}{solid, black, 0.1em},",
  "hline{6}={1-3}{solid, black, 0.05em},",
  "hline{11}={1-3}{solid, black, 0.1em},",
  "column{2-3}={}{halign=c},",
  "column{1}={}{halign=l},",
  "}                     %% tabularray inner close",
  "& (1) & (2) \\\\",
  paste0("Distant IV & ", coef_cell(reserve_fs_unweighted, "log_ma_distant_theta5_100km"), " & ", coef_cell(reserve_fs_weighted, "log_ma_distant_theta5_100km"), " \\\\"),
  paste0("& ", se_cell(reserve_fs_unweighted, "log_ma_distant_theta5_100km"), " & ", se_cell(reserve_fs_weighted, "log_ma_distant_theta5_100km"), " \\\\"),
  paste0("Distant IV $\\times$ reserve exposure (std) & ", coef_cell(reserve_fs_unweighted, "iv_x_reserve"), " & ", coef_cell(reserve_fs_weighted, "iv_x_reserve"), " \\\\"),
  paste0("& ", se_cell(reserve_fs_unweighted, "iv_x_reserve"), " & ", se_cell(reserve_fs_weighted, "iv_x_reserve"), " \\\\"),
  paste0("Observations & ", fmt_n(reserve_fs_unweighted), " & ", fmt_n(reserve_fs_weighted), " \\\\"),
  paste0("Joint Wald F & ", fstat(reserve_fs_unweighted), " & ", fstat(reserve_fs_weighted), " \\\\"),
  "District FE & Yes & Yes \\\\",
  "Year FE & Yes & Yes \\\\",
  "Baseline-forest weights & No & Yes \\\\",
  "\\end{talltblr}",
  "\\end{table}"
)

writeLines(reserve_tex, file.path(output_dir, "tab_app_reserve_first_stage.tex"))

message("Saved: output/tables/tab_app_ecozone_first_stage.tex")
message("Saved: output/tables/tab_app_reserve_first_stage.tex")
