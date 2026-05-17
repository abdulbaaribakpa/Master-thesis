#!/usr/bin/env Rscript

# ============================================================
# Script: road_upgrade_summary_table.R
# Project: Thesis2
# Purpose:
#   Summarize road-upgrade projects used in the travel-time
#   network by completion-period and project type.
#
# Inputs:
#   - data/raw/roads/road_upgrades.gpkg
#   - data/intermediate/roads_split_tagged.gpkg
#
# Outputs:
#   - output/tables/road_upgrade_summary.csv
#   - output/tables/road_upgrade_summary.tex
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(here)
  library(readr)
  library(sf)
  library(tidyr)
})

output_dir <- here("output", "tables")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

period_levels <- c(
  "2001-2004",
  "2005-2008",
  "2009-2012",
  "2013-2016",
  "2017-2021"
)

assign_period <- function(year) {
  dplyr::case_when(
    year >= 2001 & year <= 2004 ~ "2001-2004",
    year >= 2005 & year <= 2008 ~ "2005-2008",
    year >= 2009 & year <= 2012 ~ "2009-2012",
    year >= 2013 & year <= 2016 ~ "2013-2016",
    year >= 2017 & year <= 2021 ~ "2017-2021",
    TRUE ~ NA_character_
  )
}

project_type_levels <- c(
  "upgrading",
  "rehabilitation",
  "graveling",
  "resealing",
  "dualisation"
)

# ------------------------------------------------------------
# Load data
# ------------------------------------------------------------

road_upgrades <- sf::st_read(
  here("data", "raw", "roads", "road_upgrades.gpkg"),
  quiet = TRUE
) |>
  dplyr::rename_with(~ sub("\\.$", "", .x)) |>
  sf::st_drop_geometry() |>
  dplyr::mutate(
    end_year = as.integer(end_year),
    project_type = as.character(project_type),
    period = factor(assign_period(end_year), levels = period_levels)
  ) |>
  dplyr::filter(!is.na(period))

roads_tagged <- sf::st_read(
  here("data", "intermediate", "roads_split_tagged.gpkg"),
  quiet = TRUE
) |>
  sf::st_drop_geometry() |>
  dplyr::mutate(
    end_year = as.integer(end_year),
    project_type = as.character(project_type),
    period = factor(assign_period(end_year), levels = period_levels)
  ) |>
  dplyr::filter(upgraded, !is.na(period))

required_project_cols <- c("project_id", "end_year", "project_type", "period")
missing_project_cols <- setdiff(required_project_cols, names(road_upgrades))
if (length(missing_project_cols) > 0) {
  stop(
    "Missing required columns in road_upgrades.gpkg: ",
    paste(missing_project_cols, collapse = ", "),
    call. = FALSE
  )
}

required_edge_cols <- c("length_km", "end_year", "project_type", "period", "upgraded")
missing_edge_cols <- setdiff(required_edge_cols, names(roads_tagged))
if (length(missing_edge_cols) > 0) {
  stop(
    "Missing required columns in roads_split_tagged.gpkg: ",
    paste(missing_edge_cols, collapse = ", "),
    call. = FALSE
  )
}

# ------------------------------------------------------------
# Build summary table
# ------------------------------------------------------------

project_counts <- road_upgrades |>
  dplyr::count(period, name = "n_projects") |>
  tidyr::complete(
    period = factor(period_levels, levels = period_levels),
    fill = list(n_projects = 0L)
  )

km_by_type <- roads_tagged |>
  dplyr::filter(project_type %in% project_type_levels) |>
  dplyr::summarise(
    km = sum(length_km, na.rm = TRUE),
    .by = c(period, project_type)
  ) |>
  tidyr::complete(
    period = factor(period_levels, levels = period_levels),
    project_type = project_type_levels,
    fill = list(km = 0)
  ) |>
  tidyr::pivot_wider(
    names_from = project_type,
    values_from = km,
    values_fill = 0
  )

summary_table <- project_counts |>
  dplyr::left_join(km_by_type, by = "period") |>
  dplyr::mutate(
    total_km = rowSums(dplyr::pick(dplyr::all_of(project_type_levels)), na.rm = TRUE)
  ) |>
  dplyr::arrange(period)

total_row <- summary_table |>
  dplyr::summarise(
    period = "Total",
    n_projects = sum(n_projects),
    dplyr::across(dplyr::all_of(c(project_type_levels, "total_km")), sum)
  )

summary_table <- summary_table |>
  dplyr::mutate(period = as.character(period)) |>
  dplyr::bind_rows(total_row) |>
  dplyr::mutate(
    dplyr::across(dplyr::all_of(c(project_type_levels, "total_km")), ~ round(.x, 1))
  ) |>
  dplyr::rename(
    `Completion period` = period,
    `No. projects` = n_projects,
    `Upgrading km` = upgrading,
    `Rehabilitation km` = rehabilitation,
    `Graveling km` = graveling,
    `Resealing km` = resealing,
    `Dualisation km` = dualisation,
    `Total km` = total_km
  ) |>
  dplyr::select(
    `Completion period`,
    `No. projects`,
    `Upgrading km`,
    `Rehabilitation km`,
    `Graveling km`,
    `Resealing km`,
    `Dualisation km`,
    `Total km`
  )

readr::write_csv(
  summary_table,
  file.path(output_dir, "road_upgrade_summary.csv")
)

# ------------------------------------------------------------
# Export LaTeX table
# ------------------------------------------------------------

format_km <- function(x) {
  formatC(x, digits = 1, format = "f", big.mark = ",")
}

format_n <- function(x) {
  formatC(x, format = "d", big.mark = ",")
}

body_rows <- vapply(seq_len(nrow(summary_table)), function(i) {
  row <- summary_table[i, ]
  sprintf(
    "    %s & %s & %s & %s & %s & %s & %s & %s \\\\",
    row[["Completion period"]],
    format_n(row[["No. projects"]]),
    format_km(row[["Upgrading km"]]),
    format_km(row[["Rehabilitation km"]]),
    format_km(row[["Graveling km"]]),
    format_km(row[["Resealing km"]]),
    format_km(row[["Dualisation km"]]),
    format_km(row[["Total km"]])
  )
}, character(1))

total_idx <- which(summary_table[["Completion period"]] == "Total")
if (length(total_idx) == 1 && total_idx > 1) {
  body_rows <- append(body_rows, "    \\midrule", after = total_idx - 1)
}

latex_table <- c(
  "\\begin{table}[H]",
  "  \\centering",
  "  \\begin{threeparttable}",
  "  \\caption{Road Upgrade Projects by Completion Period}",
  "  \\label{tab:road_upgrade_summary}",
  "  \\small",
  "  \\setlength{\\tabcolsep}{3pt}",
  "  \\begin{tabular}{@{}lrrrrrrr@{}}",
  "    \\toprule",
  "    Completion & No. & Upgrading & Rehab. & Graveling & Resealing & Dualisation & Total \\\\",
  "    period & projects & km & km & km & km & km & km \\\\",
  "    \\midrule",
  body_rows,
  "    \\bottomrule",
  "  \\end{tabular}",
  "  \\begin{tablenotes}[flushleft]\\footnotesize",
  "    \\item \\textit{Notes:} The table summarizes road-upgrade projects completed during 2001--2021 and matched to the baseline routing network. Kilometers are summed over split road-network edges used in the travel-time calculations. Project counts are based on the digitized project geometries in the upgrade layer. Rehab. denotes rehabilitation.",
  "  \\end{tablenotes}",
  "  \\end{threeparttable}",
  "\\end{table}"
)

writeLines(
  latex_table,
  file.path(output_dir, "road_upgrade_summary.tex")
)

message("Saved: output/tables/road_upgrade_summary.csv")
message("Saved: output/tables/road_upgrade_summary.tex")
