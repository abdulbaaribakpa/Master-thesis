# ============================================================
# Script: 04_dijkstra_travel_times.R
# Project: Market Access Analysis — Ghana
# Purpose: Build a routing graph from the year-varying road
#          network, run Dijkstra from every origin (district
#          capitals + metro cities + ports) for each year,
#          and produce a travel time panel.
#
# Inputs:
#   - data/intermediate/roads_year_varying.gpkg       (from Script 03)
#   - data/raw/spatial/gh_admin2/geo2_gh2000.shp      (IPUMS districts)
#   - data/raw/gha_district_capitals/GHA_District_Capitals.shp ()
#
# Outputs:
#   - data/final/travel_times_bilateral.csv
#   - data/intermediate/travel_times_metro.csv
#   - data/intermediate/travel_times_port.csv
# ============================================================

library(sf)
library(dplyr)
library(igraph)
library(sfnetworks)
library(tidygraph)
library(here)

# ── 0. PARAMETERS ───────────────────────────────────────────
PANEL_YEARS    <- 2001:2023
SNAP_TOLERANCE <- 2000  # metres — capitals should be close to roads

# ── 1. LOAD ROAD NETWORK ───────────────────────────────────
roads <- st_read(here("data", "intermediate", "roads_year_varying.gpkg"),
                 quiet = TRUE)

message("Road edges loaded: ", nrow(roads))

# Helper function from Script 03
# Helper function from Script 03
get_edge_weights <- function(network, year) {
  dplyr::if_else(
    network$upgraded & !is.na(network$end_year) & year >= network$end_year,
    network$time_min_post,
    network$time_min_pre
  )
}

# ── 2. BUILD ORIGINS ────────────────────────────────────────

# 2A. Load IPUMS district boundaries (for district IDs)
districts <- st_read(here("data", "raw", "spatial", "gh_admin2",
                          "geo2_gh2000.shp"),
                     quiet = TRUE)

# 2B. Load World Bank district capitals (point locations)
capitals <- st_read(here("data", "raw", "gha_district_capitals",
                         "GHA_District_Capitals.shp"),
                    quiet = TRUE)
capitals <- st_transform(capitals, st_crs(roads))

# 2C. Name crosswalk: link capitals to IPUMS district names
# The two files use different spellings for 37 districts.
name_fix <- c(
  "Abura-Asebu-Kwamankese"      = "Abura/Asebu/Kwamankese",
  "Accra"                        = "Accra Metro",
  "Ajumako-Enyan-Essiam"         = "Ajumako/Enyan/Esunafo",
  "Ashanti Akim North"           = "Asante-Akyem North",
  "Ashanti Akim South"           = "Asante-Akyem South",
  "Asikuma-Odoben-Brakwa"        = "Asikuma/Odoben/Brakwa",
  "Awutu-Efutu-Senya"            = "Awutu/Ewutu/Senya",
  "Bibiani-Anhwiaso-Bekwai"      = "Bibiani Anwiawso",
  "Birim South"                  = "Birim Sounth",
  "Bosomtwi-Atwima-Kwawoma"      = "Bosumtwi Kwanwoma",
  "Builsa"                       = "Bulsa",
  "Chereponi-Saboba"             = "Saboba/Chereponi",
  "Dangme East"                  = "Dangbe East",
  "Dangme West"                  = "Dangbe West",
  "Ejisu-Juaben"                 = "Ejisu/Juaben",
  "Ejura-Sekyedumase"            = "Ejura/Sekyere",
  "Gushiegu-Karaga"              = "Gushiegu/Karaga",
  "Jirapa-Lambussie"             = "Jirapa/Lambusie",
  "Juabeso-Bia"                  = "Juabeso Bia",
  "Kassena-Nankani"              = "Kassena/Nankana",
  "Komenda-Edina-Eguafo-Abirem"  = "Komenda/Edna Eguafo/Abire",
  "Krachi"                       = "Kracchi",
  "Kumasi"                       = "Kumasi Metro",
  "Mpohor-Wassa East"            = "Mpohor/Wassa East",
  "New Juaben-Koforidua"         = "New Juaben",
  "North Tongu"                  = "Adidome",
  "Offinso"                      = "Ofinso",
  "Savelugu-Nanton"              = "Savelugu/Nantom",
  "Sefwi Wiawso"                 = "Sefwi Wiaso",
  "Shama-Ahanta East"            = "Shama/Ahanta East",
  "South Tongu"                  = "Sogakope",
  "Suhum-Kraboa-Coaltar"         = "Suhum/Kraboa/Coaltar",
  "Tamale"                       = "West Dagomba",
  "Tolon-Kumbungu"               = "Tolon/Kumbugu",
  "Twifu-Heman-Lower Denkyira"   = "Twifo-Heman/Lower Denkyira",
  "Yendi"                        = "East Dagomba",
  "Zabzugu-Tatale"               = "Zabzugu/Tatale"
)

# Add IPUMS ADMIN_NAME to capitals
capitals <- capitals %>%
  mutate(
    ADMIN_NAME = case_when(
      DISTRICT %in% name_fix ~ names(name_fix)[match(DISTRICT, name_fix)],
      TRUE                   ~ DISTRICT
    )
  )

# Verify all 110 match
n_matched <- sum(districts$ADMIN_NAME %in% capitals$ADMIN_NAME)
message("District name matches: ", n_matched, " / ", nrow(districts))
stopifnot(n_matched == nrow(districts))

# 2D. Join IPUMS district ID (DIST2000) onto capitals
districts_df <- districts %>%
  st_drop_geometry() %>%
  select(DIST2000, ADMIN_NAME)

district_origins <- capitals %>%
  left_join(districts_df, by = "ADMIN_NAME") %>%
  transmute(
    origin_id   = as.character(DIST2000),
    origin_name = ADMIN_NAME,
    origin_type = "district"
  )

message("District origins: ", nrow(district_origins))

# 2E. Metropolitan and port cities
metro_port <- data.frame(
  origin_id   = c("ACCRA", "KUMASI", "TAMALE",
                   "SEKONDI_TAKORADI", "TEMA", "CAPE_COAST"),
  origin_name = c("Accra", "Kumasi", "Tamale",
                   "Sekondi-Takoradi", "Tema", "Cape Coast"),
  origin_type = c("metro", "metro", "metro",
                   "port", "port", "metro"),
  lat = c(5.5560, 6.6885, 9.4008, 4.9340, 5.6698, 5.1036),
  lon = c(-0.1969, -1.6244, -0.8393, -1.7554, -0.0166, -1.2466)
) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326) %>%
  st_transform(st_crs(roads))

# 2F. Combine all origins
all_origins <- bind_rows(district_origins, metro_port)
message("Total origins: ", nrow(all_origins))


# ── 3. BUILD THE SFNETWORKS GRAPH ──────────────────────────
net <- as_sfnetwork(roads, directed = FALSE)

message("Network nodes: ", vcount(net),
        " | Network edges: ", ecount(net))

# Blend origins into the network — inserts new nodes
# at the nearest point on the nearest edge
net <- st_network_blend(net, all_origins, tolerance = 1500)

message("Network after blending — nodes: ", vcount(net),
        " | edges: ", ecount(net))

# ── 4. SNAP ORIGINS TO NEAREST NETWORK NODE ────────────────
# Re-snap on current network (after first blend)
net_nodes <- net %>% activate("nodes") %>% st_as_sf()
nearest_idx <- st_nearest_feature(all_origins, net_nodes)
snap_dist <- st_distance(all_origins, net_nodes[nearest_idx, ], by_element = TRUE)

all_origins <- all_origins %>%
  mutate(
    node_idx    = nearest_idx,
    snap_dist_m = as.numeric(snap_dist)
  )

message("Final snap distances:")
message("  Mean: ", round(mean(all_origins$snap_dist_m), 0))
message("  Max:  ", round(max(all_origins$snap_dist_m), 0))
message("  Origins > 2000m: ", sum(all_origins$snap_dist_m > 2000))

# Last-mile penalty
LAST_MILE_SPEED <- 15
all_origins <- all_origins %>%
  mutate(last_mile_min = (snap_dist_m / 1000) / LAST_MILE_SPEED * 60)

message("Last mile penalty range: ",
        round(min(all_origins$last_mile_min), 1), " - ",
        round(max(all_origins$last_mile_min), 1), " minutes")

# Extract edge data from the blended network
roads_net <- net %>%
  activate("edges") %>%
  as_tibble()

message("Edges in graph: ", nrow(roads_net))

# ── 5. RUN DIJKSTRA FOR EACH YEAR ──────────────────────────
origin_nodes <- all_origins$node_idx
results <- vector("list", length(PANEL_YEARS))

message("\n──── RUNNING DIJKSTRA ────")

for (i in seq_along(PANEL_YEARS)) {
  yr <- PANEL_YEARS[i]

  # Set edge weights for this year
  weights_yr <- get_edge_weights(roads_net, yr)
  E(net)$weight <- weights_yr

  # Dijkstra: all origins to all origins
  dist_matrix <- distances(
    net,
    v         = origin_nodes,
    to        = origin_nodes,
    weights   = E(net)$weight,
    algorithm = "dijkstra"
  )

  # Convert to long format
  n_origins <- length(origin_nodes)

  dist_long <- expand.grid(
    from_idx = seq_len(n_origins),
    to_idx   = seq_len(n_origins)
  ) %>%
    mutate(
      year            = yr,
      origin_id       = all_origins$origin_id[from_idx],
      destination_id  = all_origins$origin_id[to_idx],
      origin_type     = all_origins$origin_type[from_idx],
      dest_type       = all_origins$origin_type[to_idx],
      travel_time_min = as.vector(dist_matrix),
      travel_time_min = travel_time_min +
      all_origins$last_mile_min[from_idx] +
      all_origins$last_mile_min[to_idx]
    ) %>%
    filter(from_idx != to_idx) %>%
    select(year, origin_id, destination_id,
           origin_type, dest_type, travel_time_min)

  results[[i]] <- dist_long

  if (yr %% 5 == 0 || yr == PANEL_YEARS[1] ||
      yr == PANEL_YEARS[length(PANEL_YEARS)]) {
    message("  Year ", yr, " done (",
            round(sum(weights_yr), 0), " total network min)")
  }
}

tt_panel <- bind_rows(results)
message("\nTotal rows in panel: ", nrow(tt_panel))

# ── 6. SPLIT INTO THREE OUTPUT FILES ───────────────────────

# Bilateral: district-to-district
tt_bilateral <- tt_panel %>%
  filter(origin_type == "district", dest_type == "district")

# Metro: district-to-all cities (metro + port)
tt_metro <- tt_panel %>%
  filter(origin_type == "district",
         dest_type %in% c("metro", "port"))

# Port: district-to-port only
tt_port <- tt_panel %>%
  filter(origin_type == "district",
         destination_id %in% c("TEMA", "SEKONDI_TAKORADI"))

message("\nBilateral rows: ", nrow(tt_bilateral),
        " (", n_distinct(tt_bilateral$origin_id), " x ",
        n_distinct(tt_bilateral$destination_id), " x ",
        length(PANEL_YEARS), " years)")
message("Metro rows:     ", nrow(tt_metro))
message("Port rows:      ", nrow(tt_port))

# ── 7. EXPORT ──────────────────────────────────────────────
write.csv(tt_bilateral,
          here("data", "final", "travel_times_bilateral.csv"),
          row.names = FALSE)

write.csv(tt_metro,
          here("data", "intermediate", "travel_times_metro.csv"),
          row.names = FALSE)

write.csv(tt_port,
          here("data", "intermediate", "travel_times_port.csv"),
          row.names = FALSE)

message("\nFiles saved:")
message("  data/final/travel_times_bilateral.csv")
message("  data/intermediate/travel_times_metro.csv")
message("  data/intermediate/travel_times_port.csv")
message("\nScript 04 complete.")

# ── 8. VALIDATION ──────────────────────────────────────────
# (a) No Inf values:
#     sum(is.infinite(tt_panel$travel_time_min))
#
# (b) Travel times decrease over years:
#     tt_bilateral %>%
#       filter(origin_id == "SOME_ID",
#              destination_id == "SOME_OTHER") %>%
#       arrange(year) %>%
#       select(year, travel_time_min)
#
# (c) Accra-Kumasi sanity (~4hrs):
#     tt_panel %>%
#       filter(origin_id == "ACCRA",
#              destination_id == "KUMASI",
#              year == 2023)
