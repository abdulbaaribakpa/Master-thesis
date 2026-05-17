#!/usr/bin/env Rscript

# Master replication script for the thesis project.
#
# Usage:
#   Rscript run_reproduction.R
#   Rscript run_reproduction.R --dry-run
#
# This script rebuilds the local data pipeline and thesis-facing tables/figures
# from the source files already stored in data/raw/. Earth Engine exports are
# external inputs; this script verifies their presence but does not run Earth
# Engine.

get_script_path <- function() {
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(file_arg) == 0) {
    return(normalizePath("run_reproduction.R", mustWork = FALSE))
  }
  normalizePath(sub("^--file=", "", file_arg[1]))
}

script_path <- get_script_path()
project_root <- normalizePath(dirname(script_path))
setwd(project_root)

args <- commandArgs(trailingOnly = TRUE)
dry_run <- "--dry-run" %in% args

run_step <- function(label, command, args) {
  message("\n==> ", label)
  message("    ", paste(c(command, args), collapse = " "))
  if (dry_run) {
    return(invisible(TRUE))
  }
  status <- system2(command, args)
  if (!identical(status, 0L)) {
    stop("Step failed: ", label, call. = FALSE)
  }
}

require_files <- function(files, label) {
  missing <- files[!file.exists(files)]
  if (length(missing) > 0) {
    stop(
      label, " missing required files:\n- ",
      paste(missing, collapse = "\n- "),
      call. = FALSE
    )
  }
}

run_r <- function(path) run_step(path, "Rscript", path)
run_node <- function(path) run_step(path, "node", path)

message("Project root: ", project_root)
if (dry_run) {
  message("Dry run: commands will be printed but not executed.")
}

# Earth Engine exports are external to the local R pipeline.
require_files(
  c(
    "data/raw/deforestation/Ghana_Baseline_Forest_2000.csv",
    "data/raw/deforestation/Ghana_Forest_Loss_Panel_2001_2023.csv"
  ),
  "Earth Engine source exports"
)

run_r("code/cleaning/04_build_ghana_2000_population.R")

require_files(
  c(
    "data/raw/world_bank/ghana_exports_goods_services_current_usd_page.html",
    "data/raw/world_bank/ghana_gdp_per_capita_current_usd_page.html"
  ),
  "World Bank cached HTML inputs"
)
run_node("code/cleaning/05_build_world_market_inputs_wdi.js")

run_r("code/cleaning/01_prepare_road_upgrade_network.R")
run_r("code/cleaning/02_compute_year_varying_road_weights.R")
run_r("code/cleaning/03_build_travel_time_panel.R")

run_r("code/cleaning/06_build_market_access_recentered_iv_fixed_pop2000.R")
run_r("code/cleaning/07_build_distant_market_access_iv_fixed_pop2000.R")
run_r("code/cleaning/08_assemble_regression_panel_fixed_pop2000.R")
run_r("code/cleaning/09_build_final_deforestation_panel.R")
run_r("code/cleaning/10_build_ecological_zone_crosswalk.R")
run_r("code/cleaning/11_build_forest_reserve_shares.R")
run_r("code/cleaning/12_add_world_market_access.R")

run_r("code/cleaning/13_build_gsps_district_concordance.R")
run_r("code/cleaning/14_build_gsps_wave1_inputs.R")
run_r("code/cleaning/15_build_gsps_wave2_inputs.R")
run_r("code/cleaning/16_build_gsps_wave3_inputs.R")
run_r("code/cleaning/17_stack_gsps_input_panel.R")
run_r("code/cleaning/18_add_gsps_nonfarm_outcomes.R")
run_r("code/cleaning/19_merge_gsps_market_access.R")

run_r("code/analysis/road_upgrade_summary_table.R")
run_r("code/analysis/fig_data_section.R")
run_r("code/analysis/estimation.R")
run_r("code/analysis/robustness_section.R")
run_r("code/analysis/placebo.R")
run_r("code/analysis/mechanism.R")
run_r("code/analysis/hetero_nonfarm_zone_mechanism.R")
run_r("code/analysis/heterogeneity_first_stage_tables.R")

message("\nFinal thesis pipeline complete.")
