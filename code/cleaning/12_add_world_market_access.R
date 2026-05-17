#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
})

args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)

if (length(file_arg) > 0) {
  script_path <- normalizePath(sub("^--file=", "", file_arg[1]))
  project_root <- normalizePath(file.path(dirname(script_path), "..", ".."))
} else {
  project_root <- normalizePath(".")
}

theta <- 5
wedge <- 1.15
year_window <- "1996-2000"

bilateral_path <- file.path(
  project_root,
  "data",
  "final",
  "market_access_panel_fixed_pop2000_theta5.csv"
)

port_travel_path <- file.path(
  project_root,
  "data",
  "intermediate",
  "travel_times_port.csv"
)

world_market_path <- file.path(
  project_root,
  "data",
  "intermediate",
  "world_market_1996_2000_avg.csv"
)

output_path <- file.path(
  project_root,
  "data",
  "final",
  "market_access_panel_fixed_pop2000_theta5_with_world.csv"
)

bilateral_ma <- read_csv(bilateral_path, show_col_types = FALSE)
port_travel <- read_csv(port_travel_path, show_col_types = FALSE)
world_market <- read_csv(world_market_path, show_col_types = FALSE)

n_world <- world_market %>%
  filter(country == "Ghana", year_window == !!year_window) %>%
  pull(n_world_ratio_of_averages)

if (length(n_world) != 1 || is.na(n_world)) {
  stop("Could not read a single N_world value from ", world_market_path)
}

port_counts <- port_travel %>%
  filter(destination_id %in% c("TEMA", "SEKONDI_TAKORADI")) %>%
  count(origin_id, year, name = "n_ports")

if (any(port_counts$n_ports != 2)) {
  stop("Each district-year should have exactly two port observations.")
}

world_ma <- port_travel %>%
  filter(destination_id %in% c("TEMA", "SEKONDI_TAKORADI")) %>%
  mutate(
    port_weight = 0.5,
    world_component = port_weight / ((wedge * travel_time_min) ^ theta)
  ) %>%
  group_by(origin_id, year) %>%
  summarise(
    ma_world_theta_5 = n_world * sum(world_component, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    log_ma_world_5 = log(ma_world_theta_5),
    world_market_n_world = n_world,
    world_market_wedge = wedge,
    world_market_theta = theta,
    world_market_year_window = year_window
  )

market_access_with_world <- bilateral_ma %>%
  left_join(world_ma, by = c("origin_id", "year")) %>%
  mutate(
    ma_total_theta_5 = ma_bilateral_theta_5 + ma_world_theta_5,
    log_ma_total_5 = log(ma_total_theta_5)
  )

if (any(is.na(market_access_with_world$ma_world_theta_5))) {
  stop("Missing world market access values after merge.")
}

if (any(!is.finite(market_access_with_world$log_ma_total_5))) {
  stop("Non-finite total market access values found.")
}

write_csv(market_access_with_world, output_path)

message("Wrote: ", output_path)
