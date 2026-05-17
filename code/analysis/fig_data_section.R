# =============================================================================
# Script:  fig_data_section.R
# Project: Market Access and Forest Loss in Ghana
# Purpose: Produce all figures and tables for the Data section (Chapter 3).
#
# Outputs:
#   output/figures/ma_change_map.pdf           -- MA change choropleth + roads
#   output/figures/forest_loss_map.pdf         -- Cumulative forest loss + roads
#   output/tables/travel_time_descriptives.tex
#   output/tables/ma_descriptives.tex
#   output/tables/forest_loss_descriptives_bare.tex
#   output/tables/loss_descriptives_bare.tex  -- bare tabular for appendix wrap
# =============================================================================

library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)
library(here)
library(readr)
library(patchwork)
library(RColorBrewer)
library(scales)
library(kableExtra)

# =============================================================================
# 0. Load common spatial layers
# =============================================================================

# ---- District boundaries (110 IPUMS 2000 units) ----------------------------
districts_base <- st_read(
  here("data", "raw", "spatial", "gh_admin2", "geo2_gh2000.shp"),
  quiet = TRUE
) %>%
  select(DIST2000, IPUM2000, ADMIN_NAME) %>%
  st_make_valid() %>%
  mutate(DIST2000 = as.character(DIST2000))

# ---- Road network -----------------------------------------------------------
roads_core <- st_read(
  here("data", "raw", "roads", "roads_core.gpkg"),
  quiet = TRUE
) %>%
  st_transform(st_crs(districts_base))

# ---- Road upgrades (2001-2021) ----------------------------------------------
road_upgrades <- st_read(
  here("data", "raw", "roads", "road_upgrades.gpkg"),
  quiet = TRUE
)
names(road_upgrades) <- gsub("\\.$", "", names(road_upgrades))
road_upgrades <- road_upgrades %>%
  st_transform(st_crs(districts_base)) %>%
  filter(end_year > 2000, end_year <= 2021)

# ---- Ghana outline ----------------------------------------------------------
sf_use_s2(FALSE)
ghana_outline <- districts_base %>%
  st_union() %>%
  st_buffer(0.001) %>%
  st_buffer(-0.001)
sf_use_s2(TRUE)

# ---- Panel data --------------------------------------------------------------
panel <- read_csv(
  here("data", "final", "panel_iv_nforestloss_fixed_pop2000_theta5.csv"),
  show_col_types = FALSE
) %>%
  mutate(district_id = as.character(district_id))

# ---- Travel time data -------------------------------------------------------
tt <- read_csv(
  here("data", "final", "travel_times_bilateral.csv"),
  show_col_types = FALSE
)

# =============================================================================
# 1. Common map theme
# =============================================================================

theme_map <- theme_void(base_size = 10) +
  theme(
    plot.title       = element_text(size = 11, face = "bold", hjust = 0.5,
                                    margin = margin(b = 4)),
    plot.subtitle    = element_text(size = 8, hjust = 0.5, colour = "grey30",
                                    margin = margin(b = 6)),
    legend.position  = "bottom",
    legend.direction = "horizontal",
    legend.title     = element_text(size = 8, face = "bold"),
    legend.text      = element_text(size = 7),
    legend.key.width  = unit(1.0, "cm"),
    legend.key.height = unit(0.3, "cm"),
    plot.background  = element_rect(fill = "white", colour = NA),
    panel.background = element_rect(fill = "white", colour = NA),
    plot.margin      = margin(4, 4, 4, 4)
  )


# =============================================================================
# 2. Travel time descriptive statistics table (Appendix)
# =============================================================================

tt_desc <- tt %>%
  filter(year %in% c(2001, 2011, 2021)) %>%
  group_by(year) %>%
  summarise(
    Mean   = mean(travel_time_min, na.rm = TRUE),
    P25    = quantile(travel_time_min, 0.25, na.rm = TRUE),
    Median = median(travel_time_min, na.rm = TRUE),
    P75    = quantile(travel_time_min, 0.75, na.rm = TRUE),
    SD     = sd(travel_time_min, na.rm = TRUE),
    Min    = min(travel_time_min, na.rm = TRUE),
    Max    = max(travel_time_min, na.rm = TRUE),
    N      = n(),
    .groups = "drop"
  ) %>%
  mutate(across(c(Mean, P25, Median, P75, SD, Min, Max), ~ round(.x, 1)))

# Build LaTeX table
tt_latex <- c(
  "\\begin{table}[H]",
  "  \\centering",
  "  \\begin{threeparttable}",
  "  \\caption{Descriptive Statistics: Bilateral Travel Times (Minutes)}",
  "  \\label{tab:travel_time_desc}",
  "  \\begin{tabular}{@{}lccccccc@{}}",
  "    \\toprule",
  "    Year & Mean & SD & Min & P25 & Median & P75 & Max \\\\",
  "    \\midrule"
)

for (i in seq_len(nrow(tt_desc))) {
  r <- tt_desc[i, ]
  tt_latex <- c(tt_latex,
    sprintf("    %d & %.1f & %.1f & %.1f & %.1f & %.1f & %.1f & %.1f \\\\",
            r$year, r$Mean, r$SD, r$Min, r$P25, r$Median, r$P75, r$Max))
}

tt_latex <- c(tt_latex,
  "    \\bottomrule",
  "  \\end{tabular}",
  "  \\begin{tablenotes}[flushleft]\\footnotesize",
  sprintf("    \\item \\textit{Notes:} Each cell summarizes the distribution of %s bilateral district-pair travel times (110 origins $\\times$ 109 destinations) in the indicated year. Travel times are computed using Dijkstra's shortest-path algorithm on the OSM road network with year-varying edge weights. P25, Median, and P75 denote the 25th, 50th, and 75th percentiles.",
          format(tt_desc$N[1], big.mark = ",")),
  "  \\end{tablenotes}",
  "  \\end{threeparttable}",
  "\\end{table}"
)

dir.create(here("output", "tables"), recursive = TRUE, showWarnings = FALSE)
writeLines(tt_latex, here("output", "tables", "travel_time_descriptives.tex"))
cat("Saved: output/tables/travel_time_descriptives.tex\n")


# =============================================================================
# 3. Market Access: map of delta log MA + descriptive table (raw MA)
# =============================================================================

# ---- 3a. Compute change in log MA (2001 vs 2021) for the map ----------------
ma_change <- panel %>%
  filter(year %in% c(2001, 2021)) %>%
  select(district_id, year, log_ma_bilateral_5) %>%
  pivot_wider(names_from = year, values_from = log_ma_bilateral_5,
              names_prefix = "log_ma_") %>%
  mutate(delta_log_ma = log_ma_2021 - log_ma_2001)

districts_ma <- districts_base %>%
  left_join(ma_change %>% select(DIST2000 = district_id, delta_log_ma),
            by = "DIST2000")

# Quantile-based discrete bins: each class has roughly equal number of districts,
# so the full colour range is used regardless of skew in the raw values
q_breaks <- quantile(districts_ma$delta_log_ma, probs = seq(0, 1, by = 1/6),
                     na.rm = TRUE)
q_breaks <- unique(round(q_breaks, 3))   # drop duplicates from flat tails

bin_labels <- paste0(
  formatC(head(q_breaks, -1), format = "f", digits = 3),
  " \u2013 ",                             # en-dash
  formatC(tail(q_breaks, -1), format = "f", digits = 3)
)

districts_ma <- districts_ma %>%
  mutate(delta_bin = cut(delta_log_ma, breaks = q_breaks,
                         labels = bin_labels,
                         include.lowest = TRUE, right = TRUE))

n_bins    <- length(bin_labels)
map_pal   <- RColorBrewer::brewer.pal(max(n_bins, 3), "YlOrRd")[seq_len(n_bins)]

p_ma_map <- ggplot() +
  # district fill — thin white border so polygons are legible
  geom_sf(data = districts_ma, aes(fill = delta_bin),
          colour = "white", linewidth = 0.15) +
  # baseline road network: dark enough to read, thin enough not to dominate
  geom_sf(data = roads_core, colour = "grey30", linewidth = 0.25, alpha = 0.7) +
  # upgrades: bright contrasting blue, clearly thicker
  geom_sf(data = road_upgrades, colour = "#1a6faf", linewidth = 1.1) +
  # country outline on top
  geom_sf(data = ghana_outline, fill = NA, colour = "black", linewidth = 0.55) +
  scale_fill_manual(
    values   = map_pal,
    name     = expression(Delta ~ log ~ MA[it]),
    na.value = "grey85",
    drop     = FALSE
  ) +
  theme_map +
  guides(fill = guide_legend(nrow        = 2,
                             title.position = "top",
                             title.hjust    = 0.5,
                             keywidth    = unit(1.1, "cm"),
                             keyheight   = unit(0.35, "cm")))

# ---- 3b. MA descriptive table (raw values: mean, P25, P50, P75) -------------
ma_desc <- panel %>%
  filter(year %in% c(2001, 2011, 2021)) %>%
  group_by(year) %>%
  summarise(
    Mean   = mean(ma_bilateral_theta_5, na.rm = TRUE),
    P25    = quantile(ma_bilateral_theta_5, 0.25, na.rm = TRUE),
    Median = median(ma_bilateral_theta_5, na.rm = TRUE),
    P75    = quantile(ma_bilateral_theta_5, 0.75, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(c(Mean, P25, Median, P75), ~ signif(.x, 3)))

# Helper: format small numbers as scientific notation for LaTeX
fmt_sci <- function(x) {
  ifelse(abs(x) < 0.001,
         formatC(x, format = "e", digits = 2),
         formatC(x, format = "g", digits = 3))
}

# Build LaTeX table (standalone version)
ma_latex <- c(
  "\\begin{table}[H]",
  "  \\centering",
  "  \\begin{threeparttable}",
  "  \\caption{Distribution of Market Access Across Districts}",
  "  \\label{tab:ma_desc}",
  "  \\begin{tabular}{@{}lcccc@{}}",
  "    \\toprule",
  "    Year & Mean & P25 & Median & P75 \\\\",
  "    \\midrule"
)

for (i in seq_len(nrow(ma_desc))) {
  r <- ma_desc[i, ]
  ma_latex <- c(ma_latex,
    sprintf("    %d & %s & %s & %s & %s \\\\",
            r$year, fmt_sci(r$Mean), fmt_sci(r$P25),
            fmt_sci(r$Median), fmt_sci(r$P75)))
}

ma_latex <- c(ma_latex,
  "    \\bottomrule",
  "  \\end{tabular}",
  "  \\end{threeparttable}",
  "\\end{table}"
)

writeLines(ma_latex, here("output", "tables", "ma_descriptives.tex"))

# Also output a "bare" version (no \begin{table} wrapper) for embedding
# inside a LaTeX minipage/figure environment
ma_latex_bare <- c(
  "  \\centering",
  "  {\\small",
  "  \\begin{tabular}{@{}lcccc@{}}",
  "    \\toprule",
  "    Year & Mean & P25 & Median & P75 \\\\",
  "    \\midrule"
)

for (i in seq_len(nrow(ma_desc))) {
  r <- ma_desc[i, ]
  ma_latex_bare <- c(ma_latex_bare,
    sprintf("    %d & %s & %s & %s & %s \\\\",
            r$year, fmt_sci(r$Mean), fmt_sci(r$P25),
            fmt_sci(r$Median), fmt_sci(r$P75)))
}

ma_latex_bare <- c(ma_latex_bare,
  "    \\bottomrule",
  "  \\end{tabular}",
  "  }"  # close \small
)

writeLines(ma_latex_bare, here("output", "tables", "ma_descriptives_bare.tex"))
cat("Saved: output/tables/ma_descriptives.tex and ma_descriptives_bare.tex\n")

# ---- 3c. Save MA map --------------------------------------------------------
dir.create(here("output", "figures"), recursive = TRUE, showWarnings = FALSE)

ggsave(here("output", "figures", "ma_change_map.pdf"),
       plot = p_ma_map, width = 6, height = 8, bg = "white",
       device = "pdf")
ggsave(here("output", "figures", "ma_change_map.png"),
       plot = p_ma_map, width = 6, height = 8, dpi = 300, bg = "white")

cat("Saved: output/figures/ma_change_map.{pdf,png}\n")


# =============================================================================
# 4. Deforestation: cumulative forest loss map with roads
# =============================================================================

# Compute cumulative loss by district over 2001-2021
cum_loss <- panel %>%
  group_by(district_id) %>%
  summarise(
    cum_loss_ha = sum(loss_ha, na.rm = TRUE),
    .groups = "drop"
  )

districts_loss <- districts_base %>%
  left_join(cum_loss %>% select(DIST2000 = district_id, cum_loss_ha),
            by = "DIST2000")

loss_breaks <- c(0, 1000, 5000, 10000, 25000, 50000, Inf)
loss_labels <- c("0-1,000", "1,000-5,000", "5,000-10,000",
                 "10,000-25,000", "25,000-50,000", "50,000+")

districts_loss <- districts_loss %>%
  mutate(loss_bin = cut(cum_loss_ha, breaks = loss_breaks,
                        labels = loss_labels,
                        include.lowest = TRUE, right = TRUE))

n_loss_bins  <- length(loss_labels)
loss_pal <- RColorBrewer::brewer.pal(max(n_loss_bins, 3), "OrRd")[seq_len(n_loss_bins)]

p_loss_map <- ggplot() +
  geom_sf(data = districts_loss, aes(fill = loss_bin),
          colour = "white", linewidth = 0.15) +
  geom_sf(data = roads_core, colour = "grey30", linewidth = 0.25, alpha = 0.7) +
  geom_sf(data = road_upgrades, colour = "#1a6faf", linewidth = 1.1) +
  geom_sf(data = ghana_outline, fill = NA, colour = "black", linewidth = 0.55) +
  scale_fill_manual(
    values   = loss_pal,
    name     = "Cumulative loss (ha)",
    na.value = "grey85",
    drop     = FALSE
  ) +
  theme_map +
  guides(fill = guide_legend(nrow           = 2,
                             title.position = "top",
                             title.hjust    = 0.5,
                             keywidth       = unit(1.1, "cm"),
                             keyheight      = unit(0.35, "cm")))

ggsave(here("output", "figures", "forest_loss_map.pdf"),
       plot = p_loss_map, width = 6, height = 8, bg = "white",
       device = "pdf")
ggsave(here("output", "figures", "forest_loss_map.png"),
       plot = p_loss_map, width = 6, height = 8, dpi = 300, bg = "white")

cat("Saved: output/figures/forest_loss_map.{pdf,png}\n")


# =============================================================================
# 5. Deforestation descriptives
#    5a. Cumulative forest loss distribution table (MAIN TEXT, paired with map)
#    5b. Summary statistics table: loss + baseline  (APPENDIX)
# =============================================================================

# Analytical sample: 107 districts with positive baseline forest cover in 2000.
# Three districts (Bongo, Jirapa-Lambussie, Lawra) have zero baseline forest
# cover and are dropped from all deforestation analysis, consistent with the
# estimation sample.
panel_est     <- panel %>% filter(baseline_forest_ha > 0)


# ---- 5a. Cumulative forest loss distribution table (main text) -------------
forest_loss_desc <- tibble::tibble(
  Statistic = c("Mean", "P25", "Median", "P75", "P90", "Max"),
  Value = c(
    mean(cum_loss$cum_loss_ha, na.rm = TRUE),
    quantile(cum_loss$cum_loss_ha, 0.25, na.rm = TRUE),
    median(cum_loss$cum_loss_ha, na.rm = TRUE),
    quantile(cum_loss$cum_loss_ha, 0.75, na.rm = TRUE),
    quantile(cum_loss$cum_loss_ha, 0.90, na.rm = TRUE),
    max(cum_loss$cum_loss_ha, na.rm = TRUE)
  )
)

forest_loss_latex_bare <- c(
  "  \\centering",
  "  \\resizebox{\\linewidth}{!}{%",
  "  \\begin{tabular}{@{}lr@{}}",
  "    \\toprule",
  "    Statistic & Cumulative loss (ha) \\\\",
  "    \\midrule"
)

for (i in seq_len(nrow(forest_loss_desc))) {
  r <- forest_loss_desc[i, ]
  forest_loss_latex_bare <- c(forest_loss_latex_bare,
    sprintf("    %s & %s \\\\",
            r$Statistic,
            formatC(r$Value, format = "f", digits = 0, big.mark = ",")))
}

forest_loss_latex_bare <- c(forest_loss_latex_bare,
  "    \\bottomrule",
  "  \\end{tabular}",
  "  }"
)

writeLines(forest_loss_latex_bare,
           here("output", "tables", "forest_loss_descriptives_bare.tex"))
cat("Saved: output/tables/forest_loss_descriptives_bare.tex\n")


# ---- 5b. Appendix summary statistics: bare tabular -------------------------
# R emits only the tabular (via kableExtra). Caption, label, notes, and any
# resizing live in the LaTeX source that \inputs this file.

summ <- function(x, include_zero = FALSE) {
  q <- unname(quantile(x, c(0.25, 0.5, 0.75, 0.90), na.rm = TRUE))
  c(
    N         = length(x),
    `\\% zero` = if (include_zero) 100 * mean(x == 0, na.rm = TRUE) else NA_real_,
    Mean      = mean(x, na.rm = TRUE),
    SD        = sd(x, na.rm = TRUE),
    P25       = q[1],
    Median    = q[2],
    P75       = q[3],
    P90       = q[4],
    Max       = max(x, na.rm = TRUE)
  )
}

baseline_df <- panel_est %>% distinct(district_id, baseline_forest_ha)

loss_tab <- rbind(
  `Annual loss (ha)`            = summ(panel_est$loss_ha, include_zero = TRUE),
  `Baseline forest (ha, 2000)`  = summ(baseline_df$baseline_forest_ha, include_zero = FALSE)
)

fmt_cell <- function(x, col) {
  if (is.na(x)) return("--")
  if (col == "\\% zero") formatC(x, format = "f", digits = 1)
  else                   formatC(x, format = "f", digits = 0, big.mark = ",")
}

loss_df <- as.data.frame(loss_tab, check.names = FALSE)
for (j in seq_along(loss_df)) {
  loss_df[[j]] <- vapply(loss_df[[j]], fmt_cell, character(1),
                         col = names(loss_df)[j])
}
loss_df <- cbind(Variable = rownames(loss_df), loss_df)
rownames(loss_df) <- NULL

bare <- kbl(loss_df, format = "latex", booktabs = TRUE,
            align = c("l", rep("r", ncol(loss_df) - 1)),
            linesep = "", escape = FALSE) %>%
  # kbl adds tabular bookends; keep them and let LaTeX wrap resizebox/threeparttable.
  as.character()

writeLines(bare, here("output", "tables", "loss_descriptives_bare.tex"))
cat("Saved: output/tables/loss_descriptives_bare.tex\n")
cat("Done.\n")
