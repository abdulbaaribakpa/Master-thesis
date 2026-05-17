#!/usr/bin/env Rscript

# ============================================================
# Script: 25f_simulate_recentered_iv_fixed_pop2000_panel.R
# Project: Market Access Analysis - Ghana
# Purpose:
#   Construct annual market access and a Borusyak-Hull style
#   recentered IV for 2001-2021 using destination population
#   fixed at the official 2000 GSS district totals.
#
# What this script does:
#   1. Rebuilds the split road network from the baseline roads
#      and raw project corridors.
#   2. Keeps the geometry-to-edge mapping fixed while preserving
#      all edge-to-project candidate overlaps.
#   3. Uses Pop_{j,2000} for every year t in market access.
#   4. Computes actual annual market access under realized road
#      completion years.
#   5. Computes expected annual market access under reshuffled
#      project completion years.
#   6. Writes:
#        - annual actual MA panel
#        - annual IV panel with actual, expected, and recentered IV
#
# Main outputs:
#   data/final/market_access_panel_fixed_pop2000_theta5.csv
#   data/intermediate/recentered_iv_panel_fixed_pop2000_theta5.csv
# ============================================================

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(igraph)
  library(sfnetworks)
  library(tidygraph)
  library(lwgeom)
})

get_script_path <- function() {
  file_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(file_arg) == 0) return(NA_character_)
  normalizePath(sub("^--file=", "", file_arg[1]))
}

SCRIPT_PATH <- get_script_path()
DEFAULT_ROOT <- if (!is.na(SCRIPT_PATH)) {
  normalizePath(file.path(dirname(SCRIPT_PATH), "..", ".."))
} else {
  normalizePath(".")
}

PROJECT_ROOT <- normalizePath(Sys.getenv("PROJECT_ROOT", unset = DEFAULT_ROOT))
FINAL_DIR <- Sys.getenv("FINAL_DIR", unset = file.path(PROJECT_ROOT, "data", "final"))
INTERMEDIATE_DIR <- Sys.getenv("INTERMEDIATE_DIR", unset = file.path(PROJECT_ROOT, "data", "intermediate"))

PANEL_YEARS <- 2001:2021
THETA <- as.numeric(Sys.getenv("THETA", unset = "5"))
N_SIM <- as.integer(Sys.getenv("N_SIM", unset = "1000"))
RNG_SEED <- as.integer(Sys.getenv("RNG_SEED", unset = "12345"))
PROGRESS_EVERY <- as.integer(Sys.getenv("PROGRESS_EVERY", unset = "25"))
POP_BASE_YEAR <- 2000L

ENDPOINT_SNAP_TOLERANCE <- 5
CUTPOINT_BUFFER <- 0.5
CORRIDOR_BUFFER <- 5
OVERLAP_THRESHOLD <- 0.75
ORIGIN_BLEND_TOLERANCE <- 1500
LAST_MILE_SPEED <- 15

if (N_SIM <= 0) stop("N_SIM must be positive.")
if (THETA <= 0) stop("THETA must be positive.")

set.seed(RNG_SEED)
dir.create(FINAL_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(INTERMEDIATE_DIR, recursive = TRUE, showWarnings = FALSE)

theta_label <- gsub("\\.", "_", as.character(THETA))

path_base_roads <- file.path(PROJECT_ROOT, "data", "raw", "roads", "roads_core.gpkg")
path_upgrade_roads <- file.path(PROJECT_ROOT, "data", "raw", "roads", "road_upgrades.gpkg")
path_districts <- file.path(PROJECT_ROOT, "data", "raw", "spatial", "gh_admin2", "geo2_gh2000.shp")
path_capitals <- file.path(PROJECT_ROOT, "data", "raw", "gha_district_capitals", "GHA_District_Capitals.shp")
path_population <- file.path(PROJECT_ROOT, "data", "raw", "population", "Ghana_2000_District_Population_GSS_final.csv")

out_ma_panel <- file.path(FINAL_DIR, sprintf("market_access_panel_fixed_pop2000_theta%s.csv", theta_label))
out_iv_panel <- file.path(INTERMEDIATE_DIR, sprintf("recentered_iv_panel_fixed_pop2000_theta%s.csv", theta_label))
out_diagnostics <- file.path(INTERMEDIATE_DIR, sprintf("recentered_iv_diagnostics_fixed_pop2000_theta%s.csv", theta_label))

clean_names <- function(x) {
  nm <- names(x)
  nm <- trimws(nm)
  nm <- gsub("[^A-Za-z0-9]+", "_", nm)
  nm <- gsub("^_+|_+$", "", nm)
  nm <- tolower(nm)
  names(x) <- make.unique(nm, sep = "_")
  x
}

build_name_fix <- function() {
  c(
    "Abura-Asebu-Kwamankese" = "Abura/Asebu/Kwamankese",
    "Accra" = "Accra Metro",
    "Ajumako-Enyan-Essiam" = "Ajumako/Enyan/Esunafo",
    "Ashanti Akim North" = "Asante-Akyem North",
    "Ashanti Akim South" = "Asante-Akyem South",
    "Asikuma-Odoben-Brakwa" = "Asikuma/Odoben/Brakwa",
    "Awutu-Efutu-Senya" = "Awutu/Ewutu/Senya",
    "Bibiani-Anhwiaso-Bekwai" = "Bibiani Anwiawso",
    "Birim South" = "Birim Sounth",
    "Bosomtwi-Atwima-Kwawoma" = "Bosumtwi Kwanwoma",
    "Builsa" = "Bulsa",
    "Chereponi-Saboba" = "Saboba/Chereponi",
    "Dangme East" = "Dangbe East",
    "Dangme West" = "Dangbe West",
    "Ejisu-Juaben" = "Ejisu/Juaben",
    "Ejura-Sekyedumase" = "Ejura/Sekyere",
    "Gushiegu-Karaga" = "Gushiegu/Karaga",
    "Jirapa-Lambussie" = "Jirapa/Lambusie",
    "Juabeso-Bia" = "Juabeso Bia",
    "Kassena-Nankani" = "Kassena/Nankana",
    "Komenda-Edina-Eguafo-Abirem" = "Komenda/Edna Eguafo/Abire",
    "Krachi" = "Kracchi",
    "Kumasi" = "Kumasi Metro",
    "Mpohor-Wassa East" = "Mpohor/Wassa East",
    "New Juaben-Koforidua" = "New Juaben",
    "North Tongu" = "Adidome",
    "Offinso" = "Ofinso",
    "Savelugu-Nanton" = "Savelugu/Nantom",
    "Sefwi Wiawso" = "Sefwi Wiaso",
    "Shama-Ahanta East" = "Shama/Ahanta East",
    "South Tongu" = "Sogakope",
    "Suhum-Kraboa-Coaltar" = "Suhum/Kraboa/Coaltar",
    "Tamale" = "West Dagomba",
    "Tolon-Kumbungu" = "Tolon/Kumbugu",
    "Twifu-Heman-Lower Denkyira" = "Twifo-Heman/Lower Denkyira",
    "Yendi" = "East Dagomba",
    "Zabzugu-Tatale" = "Zabzugu/Tatale"
  )
}

build_origins <- function(districts, capitals, roads_crs) {
  name_fix <- build_name_fix()

  capitals <- st_transform(capitals, roads_crs) %>%
    mutate(
      ADMIN_NAME = case_when(
        DISTRICT %in% name_fix ~ names(name_fix)[match(DISTRICT, name_fix)],
        TRUE ~ DISTRICT
      )
    )

  n_matched <- sum(districts$ADMIN_NAME %in% capitals$ADMIN_NAME)
  if (n_matched != nrow(districts)) {
    stop("District-capital name matching failed. Matched ", n_matched,
         " of ", nrow(districts), " districts.")
  }

  districts_df <- districts %>%
    st_drop_geometry() %>%
    select(DIST2000, ADMIN_NAME)

  district_origins <- capitals %>%
    left_join(districts_df, by = "ADMIN_NAME") %>%
    transmute(
      origin_id = as.character(DIST2000),
      origin_name = ADMIN_NAME,
      origin_type = "district"
    )

  metro_port <- data.frame(
    origin_id = c("ACCRA", "KUMASI", "TAMALE",
                  "SEKONDI_TAKORADI", "TEMA", "CAPE_COAST"),
    origin_name = c("Accra", "Kumasi", "Tamale",
                    "Sekondi-Takoradi", "Tema", "Cape Coast"),
    origin_type = c("metro", "metro", "metro",
                    "port", "port", "metro"),
    lat = c(5.5560, 6.6885, 9.4008, 4.9340, 5.6698, 5.1036),
    lon = c(-0.1969, -1.6244, -0.8393, -1.7554, -0.0166, -1.2466)
  ) %>%
    st_as_sf(coords = c("lon", "lat"), crs = 4326) %>%
    st_transform(roads_crs)

  list(
    all_origins = bind_rows(district_origins, metro_port),
    district_ids = district_origins$origin_id,
    district_names = district_origins$origin_name,
    metro_dest_ids = metro_port$origin_id
  )
}

prepare_network_and_candidates <- function(base_roads, upgrade_roads) {
  upgrade_roads <- clean_names(upgrade_roads) %>%
    st_cast("LINESTRING") %>%
    st_transform(st_crs(base_roads)) %>%
    mutate(upgrade_idx = row_number())

  upgrade_starts <- st_startpoint(upgrade_roads)
  upgrade_ends <- st_endpoint(upgrade_roads)

  cut_points <- st_as_sf(
    data.frame(
      upgrade_idx = rep(upgrade_roads$upgrade_idx, 2),
      point_type = rep(c("start", "end"), each = nrow(upgrade_roads)),
      geometry = c(upgrade_starts, upgrade_ends)
    ),
    sf_column_name = "geometry",
    crs = st_crs(base_roads)
  )

  cut_points_snapped <- st_snap(cut_points, base_roads, tolerance = ENDPOINT_SNAP_TOLERANCE)
  cut_points_buf <- st_buffer(cut_points_snapped, dist = CUTPOINT_BUFFER)

  split_hits <- st_intersects(base_roads, cut_points_buf)
  needs_split <- lengths(split_hits) > 0

  edges_to_split <- base_roads[needs_split, ]
  edges_intact <- base_roads[!needs_split, ]

  if (nrow(edges_to_split) > 0) {
    edges_split <- st_split(edges_to_split, cut_points_snapped)
    edges_split <- st_collection_extract(edges_split, type = "LINESTRING")
  } else {
    edges_split <- edges_to_split[0, ]
  }

  roads_all <- bind_rows(edges_intact, edges_split) %>%
    mutate(
      edge_id = row_number(),
      edge_row = row_number(),
      length_m = as.numeric(st_length(.)),
      length_km = length_m / 1000
    )

  upgrade_buf <- st_buffer(upgrade_roads, dist = CORRIDOR_BUFFER)
  tag_hits <- st_intersects(roads_all, upgrade_buf)

  candidate_map <- data.frame(
    edge_row = rep(seq_len(nrow(roads_all)), lengths(tag_hits)),
    edge_id = roads_all$edge_id[rep(seq_len(nrow(roads_all)), lengths(tag_hits))],
    upgrade_idx = unlist(tag_hits)
  )

  if (nrow(candidate_map) == 0) {
    stop("No road edges were matched to upgrade corridors.")
  }

  upgrade_attrs <- upgrade_roads %>%
    st_drop_geometry() %>%
    select(
      upgrade_idx,
      project_id,
      project_type,
      road_corridor,
      confidence,
      end_year
    ) %>%
    rename(end_year_actual = end_year)

  candidate_map <- candidate_map %>%
    left_join(upgrade_attrs, by = "upgrade_idx") %>%
    mutate(
      overlap_frac = mapply(function(edge_row_i, upgrade_idx_i) {
        edge_geom <- st_geometry(roads_all[edge_row_i, ])
        corridor_geom <- st_geometry(upgrade_buf[upgrade_idx_i, ])
        clipped <- st_intersection(edge_geom, corridor_geom)
        if (length(clipped) == 0 || st_is_empty(clipped)) return(0)
        as.numeric(st_length(clipped)) / roads_all$length_m[edge_row_i]
      }, edge_row, upgrade_idx)
    ) %>%
    filter(overlap_frac >= OVERLAP_THRESHOLD)

  if (nrow(candidate_map) == 0) {
    stop("All road-upgrade matches were removed by the overlap filter.")
  }

  list(
    roads_master = roads_all,
    candidate_map = candidate_map,
    raw_upgrade_roads = upgrade_roads
  )
}

build_network_template <- function(roads_master, all_origins) {
  net <- as_sfnetwork(roads_master, directed = FALSE)
  net <- st_network_blend(net, all_origins, tolerance = ORIGIN_BLEND_TOLERANCE)

  net_nodes <- net %>%
    activate("nodes") %>%
    st_as_sf()

  nearest_idx <- st_nearest_feature(all_origins, net_nodes)
  snap_dist <- st_distance(all_origins, net_nodes[nearest_idx, ], by_element = TRUE)

  origin_meta <- all_origins %>%
    mutate(
      node_idx = nearest_idx,
      snap_dist_m = as.numeric(snap_dist),
      last_mile_min = (snap_dist_m / 1000) / LAST_MILE_SPEED * 60
    )

  roads_net_template <- net %>%
    activate("edges") %>%
    as_tibble() %>%
    select(edge_id)

  if (any(is.na(roads_net_template$edge_id))) {
    stop("Blended network contains edges with missing edge_id.")
  }

  list(
    net = net,
    origin_meta = origin_meta,
    roads_net_template = roads_net_template
  )
}

build_population_inputs_fixed <- function(pop_df, district_ids, metro_dest_ids, years,
                                          pop_base_year = 2000L) {
  pop_df <- pop_df %>%
    mutate(
      DIST2000 = as.character(DIST2000),
      Year = as.integer(Year)
    )

  pop_base <- pop_df %>%
    filter(Year == pop_base_year)

  district_name_lookup <- pop_base %>%
    distinct(DIST2000, ADMIN_NAME) %>%
    filter(DIST2000 %in% district_ids)

  pop_vec_fixed <- pop_base$Population[match(district_ids, pop_base$DIST2000)]
  if (any(is.na(pop_vec_fixed))) {
    stop("Missing district population for baseline year ", pop_base_year, ".")
  }

  bilateral_pop_by_year <- setNames(
    lapply(years, function(yr) pop_vec_fixed),
    as.character(years)
  )

  metro_pop_map <- data.frame(
    destination_id = c("ACCRA", "KUMASI", "TAMALE",
                       "SEKONDI_TAKORADI", "TEMA", "CAPE_COAST"),
    metro_name = c("Accra", "Kumasi", "Tamale",
                   "Shama-Ahanta East", "Tema", "Cape Coast"),
    stringsAsFactors = FALSE
  )

  metro_dist_lookup <- district_name_lookup %>%
    inner_join(metro_pop_map, by = c("ADMIN_NAME" = "metro_name"))

  if (nrow(metro_dist_lookup) != length(metro_dest_ids)) {
    stop("Metro/port population mapping is incomplete for baseline year ", pop_base_year, ".")
  }

  metro_pop_fixed <- metro_dist_lookup %>%
    mutate(destination_id = as.character(destination_id)) %>%
    select(destination_id, DIST2000) %>%
    right_join(data.frame(destination_id = metro_dest_ids), by = "destination_id") %>%
    left_join(
      pop_base %>% select(DIST2000, Population),
      by = "DIST2000"
    ) %>%
    pull(Population)

  if (any(is.na(metro_pop_fixed))) {
    stop("Missing metro population for baseline year ", pop_base_year, ".")
  }

  metro_pop_by_year <- setNames(
    lapply(years, function(yr) metro_pop_fixed),
    as.character(years)
  )

  list(
    pop_base = pop_base,
    district_name_lookup = district_name_lookup,
    bilateral_pop_by_year = bilateral_pop_by_year,
    metro_pop_by_year = metro_pop_by_year
  )
}

assign_projects_to_edges <- function(candidate_map, project_year_map) {
  candidate_years <- candidate_map %>%
    left_join(project_year_map, by = "project_id")

  if (any(is.na(candidate_years$end_year_sim))) {
    missing_ids <- unique(candidate_years$project_id[is.na(candidate_years$end_year_sim)])
    stop("Missing simulated year for project(s): ", paste(head(missing_ids, 10), collapse = ", "))
  }

  candidate_years %>%
    arrange(edge_id, end_year_sim, upgrade_idx) %>%
    group_by(edge_id) %>%
    slice(1L) %>%
    ungroup() %>%
    select(edge_id, project_id, project_type, road_corridor,
           confidence, overlap_frac, end_year_sim)
}

compute_edge_state <- function(roads_master, assigned_edges) {
  pre_upgrade_factors <- c(
    "upgrading" = 0.50,
    "graveling" = 0.20,
    "rehabilitation" = 0.50,
    "resealing" = 0.75,
    "dualisation" = 0.80
  )

  roads_master %>%
    st_drop_geometry() %>%
    select(edge_id, highway, surface, length_km, speed_kmh_base, surface_factor) %>%
    left_join(assigned_edges, by = "edge_id") %>%
    mutate(
      upgraded = !is.na(end_year_sim),
      surface_factor_pre = case_when(
        !upgraded ~ surface_factor,
        TRUE ~ unname(pre_upgrade_factors[project_type])
      ),
      surface_factor_post = case_when(
        !upgraded ~ surface_factor,
        project_type == "graveling" ~ 0.50,
        TRUE ~ surface_factor
      ),
      surface_factor_pre = pmin(surface_factor_pre, surface_factor_post),
      speed_kmh_pre = speed_kmh_base * surface_factor_pre,
      speed_kmh_post = speed_kmh_base * surface_factor_post,
      time_min_pre = (length_km / speed_kmh_pre) * 60,
      time_min_post = (length_km / speed_kmh_post) * 60
    )
}

compute_market_access_once <- function(project_year_map,
                                       candidate_map,
                                       roads_master,
                                       roads_net_template,
                                       net_obj,
                                       origin_meta,
                                       district_ids,
                                       metro_dest_ids,
                                       pop_inputs,
                                       theta,
                                       years) {
  assigned_edges <- assign_projects_to_edges(candidate_map, project_year_map)
  edge_state <- compute_edge_state(roads_master, assigned_edges)

  roads_net_state <- roads_net_template %>%
    left_join(
      edge_state %>%
        select(edge_id, upgraded, end_year_sim, time_min_pre, time_min_post),
      by = "edge_id"
    )

  if (any(is.na(roads_net_state$time_min_pre))) {
    stop("At least one blended edge could not be matched back to a base edge.")
  }

  district_pos <- match(district_ids, origin_meta$origin_id)
  metro_pos <- match(metro_dest_ids, origin_meta$origin_id)
  district_nodes <- origin_meta$node_idx[district_pos]
  all_dest_nodes <- origin_meta$node_idx

  n_district <- length(district_ids)
  n_year <- length(years)

  log_ma_bilateral <- matrix(NA_real_, nrow = n_district, ncol = n_year)
  log_ma_metro <- matrix(NA_real_, nrow = n_district, ncol = n_year)

  origin_last_mile <- origin_meta$last_mile_min[district_pos]
  dest_last_mile_all <- origin_meta$last_mile_min

  for (i in seq_along(years)) {
    yr <- years[i]

    weights_yr <- ifelse(
      roads_net_state$upgraded & !is.na(roads_net_state$end_year_sim) & yr >= roads_net_state$end_year_sim,
      roads_net_state$time_min_post,
      roads_net_state$time_min_pre
    )

    E(net_obj)$weight <- weights_yr

    dist_all <- distances(
      net_obj,
      v = district_nodes,
      to = all_dest_nodes,
      weights = E(net_obj)$weight,
      algorithm = "dijkstra"
    )

    travel_all <- dist_all +
      matrix(origin_last_mile, nrow = n_district, ncol = length(all_dest_nodes)) +
      matrix(dest_last_mile_all, nrow = n_district, ncol = length(all_dest_nodes), byrow = TRUE)

    travel_bilateral <- travel_all[, district_pos, drop = FALSE]
    diag(travel_bilateral) <- Inf

    pop_bilateral <- pop_inputs$bilateral_pop_by_year[[as.character(yr)]]
    ma_bilateral <- rowSums(
      matrix(pop_bilateral, nrow = n_district, ncol = n_district, byrow = TRUE) /
        (travel_bilateral ^ theta),
      na.rm = TRUE
    )

    if (any(!is.finite(ma_bilateral) | ma_bilateral <= 0)) {
      stop("Non-positive bilateral market access encountered in year ", yr, ".")
    }

    log_ma_bilateral[, i] <- log(ma_bilateral)

    travel_metro <- travel_all[, metro_pos, drop = FALSE]
    pop_metro <- pop_inputs$metro_pop_by_year[[as.character(yr)]]

    ma_metro <- rowSums(
      matrix(pop_metro, nrow = n_district, ncol = length(metro_pos), byrow = TRUE) /
        (travel_metro ^ theta),
      na.rm = TRUE
    )

    if (any(!is.finite(ma_metro) | ma_metro <= 0)) {
      stop("Non-positive metro market access encountered in year ", yr, ".")
    }

    log_ma_metro[, i] <- log(ma_metro)
  }

  list(
    log_ma_bilateral = log_ma_bilateral,
    log_ma_metro = log_ma_metro
  )
}

matrix_to_panel <- function(mat, district_ids, years) {
  as.vector(t(mat))
}

message("Loading input files...")

base_roads <- st_read(path_base_roads, quiet = TRUE)
upgrade_roads <- st_read(path_upgrade_roads, quiet = TRUE)
districts <- st_read(path_districts, quiet = TRUE)
capitals <- st_read(path_capitals, quiet = TRUE)
population <- read.csv(path_population, stringsAsFactors = FALSE)

setup_time <- system.time({
  network_parts <- prepare_network_and_candidates(base_roads, upgrade_roads)
  roads_master <- network_parts$roads_master
  candidate_map <- network_parts$candidate_map
  raw_upgrade_roads <- network_parts$raw_upgrade_roads

  origins_parts <- build_origins(districts, capitals, st_crs(roads_master))
  all_origins <- origins_parts$all_origins
  district_ids <- origins_parts$district_ids
  district_names <- origins_parts$district_names
  metro_dest_ids <- origins_parts$metro_dest_ids

  network_template <- build_network_template(roads_master, all_origins)
  net_obj <- network_template$net
  origin_meta <- network_template$origin_meta
  roads_net_template <- network_template$roads_net_template

  pop_inputs <- build_population_inputs_fixed(
    population, district_ids, metro_dest_ids, PANEL_YEARS,
    pop_base_year = POP_BASE_YEAR
  )
})

message(sprintf("Setup complete in %.2f seconds.", setup_time[["elapsed"]]))

project_year_actual <- candidate_map %>%
  distinct(project_id, end_year_actual) %>%
  arrange(project_id)

raw_projects <- raw_upgrade_roads %>%
  st_drop_geometry() %>%
  distinct(project_id)

mapped_project_ids <- unique(project_year_actual$project_id)
unmatched_project_ids <- setdiff(raw_projects$project_id, mapped_project_ids)

message("Raw projects: ", nrow(raw_projects))
message("Mapped projects used in simulation: ", length(mapped_project_ids))
message("Unmatched raw projects: ", length(unmatched_project_ids))
message("Population fixed at year ", POP_BASE_YEAR)
message("Panel years: ", min(PANEL_YEARS), "-", max(PANEL_YEARS))

message("Computing actual market access panel from realized completion years...")

actual_time <- system.time({
  actual_ma <- compute_market_access_once(
    project_year_map = project_year_actual %>%
      transmute(project_id, end_year_sim = end_year_actual),
    candidate_map = candidate_map,
    roads_master = roads_master,
    roads_net_template = roads_net_template,
    net_obj = net_obj,
    origin_meta = origin_meta,
    district_ids = district_ids,
    metro_dest_ids = metro_dest_ids,
    pop_inputs = pop_inputs,
    theta = THETA,
    years = PANEL_YEARS
  )
})

message(sprintf("Actual panel computed in %.2f seconds.", actual_time[["elapsed"]]))

message("Running ", N_SIM, " reshuffled timelines...")

n_district <- length(district_ids)
n_year <- length(PANEL_YEARS)

sum_log_bilateral <- matrix(0, nrow = n_district, ncol = n_year)
sum_log_metro <- matrix(0, nrow = n_district, ncol = n_year)

sim_start <- proc.time()[["elapsed"]]

for (b in seq_len(N_SIM)) {
  permuted_years <- sample(project_year_actual$end_year_actual)

  sim_ma <- compute_market_access_once(
    project_year_map = project_year_actual %>%
      transmute(project_id, end_year_sim = permuted_years),
    candidate_map = candidate_map,
    roads_master = roads_master,
    roads_net_template = roads_net_template,
    net_obj = net_obj,
    origin_meta = origin_meta,
    district_ids = district_ids,
    metro_dest_ids = metro_dest_ids,
    pop_inputs = pop_inputs,
    theta = THETA,
    years = PANEL_YEARS
  )

  sum_log_bilateral <- sum_log_bilateral + sim_ma$log_ma_bilateral
  sum_log_metro <- sum_log_metro + sim_ma$log_ma_metro

  if (b == 1 || b %% PROGRESS_EVERY == 0 || b == N_SIM) {
    elapsed <- proc.time()[["elapsed"]] - sim_start
    avg_per_sim <- elapsed / b
    eta_min <- avg_per_sim * (N_SIM - b) / 60
    message(sprintf(
      "  Simulation %d / %d complete | elapsed %.2f min | avg %.2f sec/sim | ETA %.2f min",
      b, N_SIM, elapsed / 60, avg_per_sim, eta_min
    ))
  }
}

expected_log_bilateral <- sum_log_bilateral / N_SIM
expected_log_metro <- sum_log_metro / N_SIM

district_name_lookup <- pop_inputs$district_name_lookup %>%
  distinct(DIST2000, ADMIN_NAME)

origin_pop_fixed <- pop_inputs$pop_base$Population[match(district_ids, pop_inputs$pop_base$DIST2000)]

ma_panel <- expand.grid(
  origin_id = district_ids,
  year = PANEL_YEARS,
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
) %>%
  arrange(match(origin_id, district_ids), year) %>%
  left_join(
    district_name_lookup %>%
      transmute(origin_id = DIST2000, ADMIN_NAME),
    by = "origin_id"
  ) %>%
  mutate(
    ma_bilateral_theta_5 = exp(matrix_to_panel(actual_ma$log_ma_bilateral, district_ids, PANEL_YEARS)),
    ma_metro_theta_5 = exp(matrix_to_panel(actual_ma$log_ma_metro, district_ids, PANEL_YEARS)),
    log_ma_bilateral_5 = matrix_to_panel(actual_ma$log_ma_bilateral, district_ids, PANEL_YEARS),
    log_ma_metro_5 = matrix_to_panel(actual_ma$log_ma_metro, district_ids, PANEL_YEARS),
    population_2000 = rep(origin_pop_fixed, each = length(PANEL_YEARS)),
    pop_base_year = POP_BASE_YEAR
  )

iv_panel <- expand.grid(
  district_id = district_ids,
  year = PANEL_YEARS,
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
) %>%
  arrange(match(district_id, district_ids), year) %>%
  left_join(
    district_name_lookup %>%
      transmute(district_id = DIST2000, district_name = ADMIN_NAME),
    by = "district_id"
  ) %>%
  mutate(
    log_ma_bilateral_actual_theta = matrix_to_panel(actual_ma$log_ma_bilateral, district_ids, PANEL_YEARS),
    log_ma_bilateral_expected_theta = matrix_to_panel(expected_log_bilateral, district_ids, PANEL_YEARS),
    iv_recentered_log_ma_bilateral_theta = log_ma_bilateral_actual_theta - log_ma_bilateral_expected_theta,
    log_ma_metro_actual_theta = matrix_to_panel(actual_ma$log_ma_metro, district_ids, PANEL_YEARS),
    log_ma_metro_expected_theta = matrix_to_panel(expected_log_metro, district_ids, PANEL_YEARS),
    iv_recentered_log_ma_metro_theta = log_ma_metro_actual_theta - log_ma_metro_expected_theta,
    theta = THETA,
    n_sim = N_SIM,
    rng_seed = RNG_SEED,
    pop_base_year = POP_BASE_YEAR
  )

write.csv(ma_panel, out_ma_panel, row.names = FALSE)
message("Saved annual market access panel to: ", out_ma_panel)

write.csv(iv_panel, out_iv_panel, row.names = FALSE)
message("Saved IV panel to: ", out_iv_panel)

sim_elapsed <- proc.time()[["elapsed"]] - sim_start

overlap_stats <- candidate_map %>%
  count(edge_id, name = "n_candidates")

diagnostics <- data.frame(
  project_root = PROJECT_ROOT,
  theta = THETA,
  pop_base_year = POP_BASE_YEAR,
  panel_year_start = min(PANEL_YEARS),
  panel_year_end = max(PANEL_YEARS),
  n_sim = N_SIM,
  rng_seed = RNG_SEED,
  n_base_edges = nrow(base_roads),
  n_split_edges = nrow(roads_master),
  n_blended_edges = nrow(roads_net_template),
  n_raw_projects = nrow(raw_projects),
  n_mapped_projects = length(mapped_project_ids),
  n_unmatched_projects = length(unmatched_project_ids),
  n_edges_with_any_candidate = n_distinct(candidate_map$edge_id),
  n_edges_with_multiple_candidates = sum(overlap_stats$n_candidates > 1),
  mean_snap_m = mean(origin_meta$snap_dist_m),
  max_snap_m = max(origin_meta$snap_dist_m),
  setup_elapsed_sec = setup_time[["elapsed"]],
  actual_panel_elapsed_sec = actual_time[["elapsed"]],
  simulation_elapsed_sec = sim_elapsed,
  avg_sim_elapsed_sec = sim_elapsed / N_SIM
)

write.csv(diagnostics, out_diagnostics, row.names = FALSE)
message("Saved diagnostics to: ", out_diagnostics)
message("Fixed-population annual IV simulation complete.")
