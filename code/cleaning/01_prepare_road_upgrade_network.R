# **********************************************************
# this script put the upgrade and the base road layers together
# **********************************************************
# load libraries
suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(here)
  library(lwgeom)
})


# read in the data
base_roads <- st_read(here("data", "raw", "roads", "roads_core.gpkg"),
                      quiet = TRUE)
upgrade_roads <- st_read(here("data", "raw", "roads", "road_upgrades.gpkg")) |>
  st_cast("LINESTRING")

# make sure the two layers have the same CRS
upgrade_roads <- st_transform(upgrade_roads, st_crs(base_roads))



# ── Extract upgrade endpoints ────────────────────────────────


upgrade_starts <- st_startpoint(upgrade_roads)
upgrade_ends   <- st_endpoint(upgrade_roads)

# Combine into a single set of cutting points
# Each point carries the upgrade's row index so we can trace it back
cut_points <- st_as_sf(
  data.frame(
    upgrade_idx = rep(seq_len(nrow(upgrade_roads)), 2),
    point_type  = rep(c("start", "end"), each = nrow(upgrade_roads)),
    geometry    = c(upgrade_starts, upgrade_ends)
  ),
  sf_column_name = "geometry",
  crs = st_crs(base_roads)
)

# ── Snap cutting points onto the nearest baseline edge ───────
SNAP_TOLERANCE <- 5  # metres — generous enough for tracing precision

cut_points_snapped <- st_snap(cut_points, base_roads, tolerance =
                                SNAP_TOLERANCE)



# ── Identify which baseline edges contain a cutting point ────
# Use a tiny buffer (0.5m) around snapped points to ensure
# st_intersects catches them despite floating-point precision
cut_points_buf <- st_buffer(cut_points_snapped, dist = 0.5)

# Find which baseline edges intersect a cutting point
hits <- st_intersects(base_roads, cut_points_buf)

# Edges that need splitting: those that contain at least one cutting point
needs_split <- lengths(hits) > 0

edges_to_split <- base_roads[needs_split, ]
edges_intact   <- base_roads[!needs_split, ]

message("Edges to split: ", nrow(edges_to_split),
        " | Edges untouched: ", nrow(edges_intact))

# ── Split affected edges at the cutting points ───────────────
edges_split <- st_split(edges_to_split, cut_points_snapped)

# st_split returns GEOMETRYCOLLECTION — unpack to LINESTRING
edges_split <- st_collection_extract(edges_split, type = "LINESTRING")

message("Pieces after splitting: ", nrow(edges_split))

# ── Reassemble the full network ──────────────────────────────
# Combine split pieces with untouched edges
roads_all <- bind_rows(edges_intact, edges_split)

# Assign new unique edge IDs and recompute length
roads_all <- roads_all %>%
  mutate(
    edge_id   = row_number(),
    length_m  = as.numeric(st_length(.)),
    length_km = length_m / 1000
  )

message("Total edges after splitting: ", nrow(roads_all))

# ── Tag split pieces as upgraded or not ──────────────────────
# Buffer upgrade lines by 5m — thin corridor for tagging
upgrade_buf <- st_buffer(upgrade_roads, dist = 5)

# For each edge piece, find which upgrade corridor(s) it overlaps
tag_hits <- st_intersects(roads_all, upgrade_buf)

# Compute how much of each edge is inside each corridor
# This filters out edges that barely graze the buffer
roads_tagged <- roads_all %>%
  mutate(tag_row = row_number())

# Build a lookup: for each edge, which upgrade(s) does it overlap?
tag_df <- data.frame(
  tag_row     = rep(seq_along(tag_hits), lengths(tag_hits)),
  upgrade_idx = unlist(tag_hits)
)

# Join upgrade attributes
tag_df <- tag_df %>%
  left_join(
    upgrade_roads %>%
      st_drop_geometry() %>%
      mutate(upgrade_idx = row_number()) %>%
      select(upgrade_idx, end_year = end_year., project_type = project_type., 
             project_id, road_corridor = road_corridor., 
             confidence = confidence.),
    by = "upgrade_idx"
  )

# For edges matching multiple upgrades: keep earliest end_year
tag_dedup <- tag_df %>%
  group_by(tag_row) %>%
  slice_min(end_year, n = 1, with_ties = FALSE) %>%
  ungroup()

# ── Overlap check: filter out marginal touches ───────────────
# For each candidate match, compute fraction of edge inside corridor
tag_dedup <- tag_dedup %>%
  mutate(
    overlap_frac = mapply(function(r, u) {
      edge_geom    <- st_geometry(roads_tagged[r, ])
      corridor     <- st_geometry(upgrade_buf[u, ])
      clipped      <- st_intersection(edge_geom, corridor)
      if (length(clipped) == 0 || st_is_empty(clipped)) return(0)
      as.numeric(st_length(clipped)) / roads_tagged$length_m[r]
    }, tag_row, upgrade_idx)
  )

# Keep only edges where at least 75% of length is inside the corridor
tag_final <- tag_dedup %>%
  filter(overlap_frac >= 0.75) %>%
  select(tag_row, end_year, project_type, project_id, 
         road_corridor, confidence, overlap_frac)

message("Edges tagged as upgraded: ", nrow(tag_final))

# ── Join tags back to the network ────────────────────────────
roads_final <- roads_tagged %>%
  left_join(tag_final, by = "tag_row") %>%
  mutate(upgraded = !is.na(end_year)) %>%
  select(-tag_row)

# recompute the atribute time_min_base carry from the base road layer___________-  
roads_final <- roads_final %>%
  mutate(time_min_base = (length_km / speed_kmh_final) * 60)


st_write(roads_final, 
         here("data", "intermediate", "roads_split_tagged.gpkg"),
         delete_dsn = TRUE, quiet = TRUE)

         
#sanity check: compare total length of upgraded edges to original upgrade traces

#upgraded_km <- sum(roads_final$length_km[roads_final$upgraded])
#traces_km   <- sum(as.numeric(st_length(upgrade_roads))) / 1000

#message("Upgraded edges total: ", round(upgraded_km, 1), " km")
#message("Original traces total: ", round(traces_km, 1), " km")
#message("Ratio: ", round(upgraded_km / traces_km, 2))
