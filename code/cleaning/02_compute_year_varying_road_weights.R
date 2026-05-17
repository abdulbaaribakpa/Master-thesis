# ============================================================
# Script: 03_compute_edge_weights.R
# Purpose: Assign pre-upgrade and post-upgrade speeds to each
#          edge, producing a network that can generate travel
#          time weights for any year in the panel.
#
# Logic:
#   - OSM reflects the CURRENT (post-upgrade) road state.
#   - For upgraded edges, we "degrade" speeds backward in time
#     to reflect pre-upgrade conditions.
#   - The degradation operates through surface_factor, holding
#     the hierarchy-based speed (speed_kmh_base) constant.
#
# Surface factor sources:
#   - Paved/unpaved ratio: Araujo et al. (2025) Table D.1
#     assigns unpaved = 2× paved cost → 50% speed.
#   - Earth/no road: Araujo et al. (2025) assigns 5× paved
#     cost → 20% speed.
#
# Inputs:
#   - data/intermediate/roads_split_tagged.gpkg
#
# Outputs:
#   - data/intermediate/roads_year_varying.gpkg
# ============================================================

library(sf)
library(dplyr)
library(here)

# ── 1. LOAD DATA ────────────────────────────────────────────
roads <- st_read(here("data", "intermediate", "roads_split_tagged.gpkg"),
                 quiet = TRUE)

                 


message("Loaded ", nrow(roads), " edges (",
        sum(roads$upgraded), " upgraded)")

# ── 2. PRE-UPGRADE SURFACE FACTOR MAPPING ───────────────────
# Each project_type maps to a pre-upgrade surface condition.
#
# Rationale (cite in thesis):
#
# upgrading (unpaved → paved):
#   Araujo et al. (2025) Table D.1: unpaved cost = 2× paved
#   → speed ratio = 0.50. Storeygard (2016) corroborates.
#
# graveling (earth → gravel):
#   Araujo et al. (2025): no-road cost = 5× paved → 0.20.
#   NOTE: post-upgrade is gravel (0.50), not paved (1.0).
#
# rehabilitation (deteriorated paved → restored):
#   Deteriorated tarmac is functionally equivalent to unpaved
#   (potholes reduce effective speed to gravel-road levels).
#   Same ratio as unpaved: 0.50.
#
# resealing (worn paved → resealed):
#   Light surface wear, road still functional. Interpolated
#   between good paved (1.0) and deteriorated (0.50).
#   Factor: 0.75. Flag for robustness check (±20%).
#
# dualisation (single → dual carriageway):
#   Road was already paved. Speed loss from congestion and
#   overtaking constraints, not surface. Factor: 0.80.
#   Flag for robustness check (±20%).

PRE_UPGRADE_FACTORS <- c(
  "upgrading"      = 0.50,
  "graveling"      = 0.20,
  "rehabilitation" = 0.50,
  "resealing"      = 0.75,
  "dualisation"    = 0.80
)

# ── 3. COMPUTE PRE- AND POST-UPGRADE SPEEDS ─────────────────
roads_out <- roads %>%
  mutate(
    # Pre-upgrade surface factor (degraded)
    surface_factor_pre = case_when(
      !upgraded ~ surface_factor,   # non-upgraded: no change
      TRUE      ~ PRE_UPGRADE_FACTORS[project_type]
    ),

    # Post-upgrade surface factor
    # For most types, OSM already reflects post-upgrade (= current)
    # Exception: graveling → post-upgrade is gravel, not paved
    surface_factor_post = case_when(
      !upgraded                       ~ surface_factor,
      project_type == "graveling"     ~ 0.50,  # gravel, not paved
      TRUE                            ~ surface_factor  # OSM = current
    ),
    # there are 7 edges where   the computed pre time >= post, so i restrict of both 
    surface_factor_pre = pmin(surface_factor_pre, surface_factor_post),

    # Pre-upgrade speed and travel time
    speed_kmh_pre  = speed_kmh_base * surface_factor_pre,
    time_min_pre   = (length_km / speed_kmh_pre) * 60,

    # Post-upgrade speed and travel time
    speed_kmh_post = speed_kmh_base * surface_factor_post,
    time_min_post  = (length_km / speed_kmh_post) * 60
  )

# ── 4. SANITY CHECKS ────────────────────────────────────────
# For non-upgraded edges: pre == post
check_non_upgraded <- roads_out %>%
  st_drop_geometry() %>%
  filter(!upgraded) %>%
  summarise(
    max_diff = max(abs(time_min_pre - time_min_post), na.rm = TRUE)
  )
message("Non-upgraded max |pre - post| difference: ",
        round(check_non_upgraded$max_diff, 6),
        " (should be 0)")

# For upgraded edges: pre should be slower (higher time)
check_upgraded <- roads_out %>%
  st_drop_geometry() %>%
  filter(upgraded) %>%
  summarise(
    all_slower = all(time_min_pre >= time_min_post),
    mean_speedup = round(mean(time_min_pre / time_min_post), 2),
    n = n()
  )
message("All upgraded edges slower pre-upgrade: ",
        check_upgraded$all_slower)
message("Mean travel time ratio (pre/post):     ",
        check_upgraded$mean_speedup,
        " (across ", check_upgraded$n, " edges)")

# Summary by project type
type_summary <- roads_out %>%
  st_drop_geometry() %>%
  filter(upgraded) %>%
  group_by(project_type) %>%
  summarise(
    n_edges   = n(),
    total_km  = round(sum(length_km), 1),
    sf_pre    = first(surface_factor_pre),
    sf_post   = first(surface_factor_post),
    avg_speedup = round(mean(time_min_pre / time_min_post), 2),
    .groups = "drop"
  )
message("\n──── SUMMARY BY PROJECT TYPE ────")
print(type_summary)





# ── 5. HELPER FUNCTION: GET EDGE WEIGHTS FOR YEAR t ─────────
# This function returns a vector of travel times for all edges
# given a specific year. Use this in Script 04 (Dijkstra).
#
# Usage:  weights_2010 <- get_edge_weights(roads_out, 2010)

get_edge_weights <- function(network, year) {
  dplyr::if_else(
    network$upgraded & !is.na(network$end_year) & year >= network$end_year,
    network$time_min_post,
    network$time_min_pre
  )
}

# Quick test: compare earliest vs latest year
years_range <- range(roads_out$end_year[roads_out$upgraded], na.rm = TRUE)
w_early <- get_edge_weights(roads_out, years_range[1] - 1)
w_late  <- get_edge_weights(roads_out, years_range[2])

message("\nTotal network travel time (all edges):")
message("  Before any upgrade (", years_range[1] - 1, "): ",
        round(sum(w_early), 0), " min")
message("  After all upgrades (", years_range[2], "):  ",
        round(sum(w_late), 0), " min")
message("  Reduction: ",
        round(100 * (1 - sum(w_late) / sum(w_early)), 1), "%")

# ── 6. SELECT FINAL COLUMNS & EXPORT ────────────────────────
roads_export <- roads_out %>%
  select(
    edge_id, highway, surface,
    length_km,
    speed_kmh_base, surface_factor_pre, surface_factor_post,
    speed_kmh_pre, speed_kmh_post,
    time_min_pre, time_min_post,
    upgraded, end_year, project_type, project_id,
    road_corridor, confidence
  )

output_path <- here("data", "intermediate", "roads_year_varying.gpkg")
st_write(roads_export, output_path, delete_dsn = TRUE, quiet = TRUE)
