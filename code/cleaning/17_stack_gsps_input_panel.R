#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(tidyverse)
})

intermediate_dir <- file.path("data", "intermediate", "gsps")
dir.create(intermediate_dir, recursive = TRUE, showWarnings = FALSE)

wave1_file <- file.path(intermediate_dir, "gsps_wave1_inputs_2010.csv")
wave2_file <- file.path(intermediate_dir, "gsps_wave2_inputs_2014.csv")
wave3_file <- file.path(intermediate_dir, "gsps_wave3_inputs_2018.csv")

wave1 <- read_csv(wave1_file, show_col_types = FALSE)
wave2 <- read_csv(wave2_file, show_col_types = FALSE)
wave3 <- read_csv(wave3_file, show_col_types = FALSE)

gsps_panel <- bind_rows(wave1, wave2, wave3) %>%
  arrange(panel_id, year)

stopifnot(!any(duplicated(gsps_panel %>% select(panel_id, year))))

output_file <- file.path(intermediate_dir, "gsps_input_panel_2010_2014_2018.csv")
write_csv(gsps_panel, output_file)

cat("Saved:", output_file, "\n")
cat("Rows:", nrow(gsps_panel), "\n")
cat("Households:", n_distinct(gsps_panel$panel_id), "\n")
