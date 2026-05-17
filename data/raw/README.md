# Raw Data Inputs

Raw inputs are not included in this public repository. To rebuild the full local
pipeline, obtain the source files from their original providers and place them in
the paths expected by the scripts.

Expected raw inputs include:

- `data/raw/roads/roads_core.gpkg`
- `data/raw/roads/road_upgrades.gpkg`
- `data/raw/spatial/gh_admin2/geo2_gh2000.*`
- `data/raw/gha_district_capitals/GHA_District_Capitals.*`
- `data/raw/population/Ghana_2000_District_Population_GSS_final.csv`
- `data/raw/deforestation/Ghana_Baseline_Forest_2000.csv`
- `data/raw/deforestation/Ghana_Forest_Loss_Panel_2001_2023.csv`
- `data/raw/ecological_zones/ghanaAEZ.geojson`
- `data/raw/gsps/`
- `data/raw/WDPA_WDOECM_Apr2026_Public_GHA_shp/`
- `data/raw/world_bank/`

The deforestation CSVs are exports from
`code/gee/forest_loss_extraction.js` run in the Google Earth Engine Code Editor.
