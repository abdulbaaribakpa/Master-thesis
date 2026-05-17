# Market Access and Forest Loss in Ghana

Replication README

This repository contains the final thesis PDF, code, public analysis datasets,
generated thesis outputs, and LaTeX source for the Ghana market-access and
forest-loss analysis.

## Overview

The replication package is organized around one master script:

```sh
Rscript run_reproduction.R
```

This script rebuilds the local data pipeline, writes the final analysis datasets,
and regenerates the thesis tables and figures. It assumes the external raw inputs
already exist in `data/raw/`. Those raw inputs are not redistributed in this
public repository because some files are large, externally licensed, or source
data that should be obtained from the original providers. Google Earth Engine
exports are not run locally; their exported CSV files are treated as raw inputs.

To inspect the full execution order without running the pipeline:

```sh
Rscript run_reproduction.R --dry-run
```

The heaviest local steps are the market-access and IV construction scripts. They
use the default simulation settings in the code, including `N_SIM = 1000` unless
overridden through environment variables.

## Folder Structure

```text
.
├── BAKPA_thesis.pdf        # final submitted thesis PDF
├── run_reproduction.R      # master local replication script
├── code/
│   ├── cleaning/           # data construction and harmonization scripts
│   ├── analysis/           # thesis tables, figures, and regressions
│   └── gee/                # Google Earth Engine source-export script
├── data/
│   ├── raw/                # placeholder and raw-data instructions
│   └── final/              # analysis-ready datasets included here
├── output/
│   ├── tables/             # generated LaTeX/CSV tables
│   └── figures/            # generated figures
└── writeup/                # active LaTeX thesis source
```

## Data Availability and Provenance

The public repository includes the analysis-ready datasets in `data/final/`, the
generated tables and figures used by the thesis, and the final PDF. Raw source
inputs are intentionally excluded. To rebuild the full pipeline from scratch,
obtain the raw files listed below from their original sources and place them in
the same `data/raw/` paths used by the scripts. The local pipeline does not
overwrite raw inputs.

Active source inputs include:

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

The deforestation files in `data/raw/deforestation/` are CSV exports from
`code/gee/forest_loss_extraction.js`. Run this script in the Google Earth Engine
Code Editor and place the exported CSVs in `data/raw/deforestation/` before
running the local replication script.

The World Bank folder stores cached HTML pages for Ghana exports of goods and
services and GDP per capita. `code/cleaning/05_build_world_market_inputs_wdi.js`
parses those cached pages and writes the world-market input used in the
market-access robustness exercise.

Retired data are kept under `data/archive/`, including unused cocoa suitability
inputs, local GEE masks, alternative food/non-cocoa/mining deforestation exports,
unused population sources, old generated outputs, and system metadata files.

## Software Requirements

The local pipeline uses R, Node.js, and geospatial R packages. The LaTeX write-up
uses `latexmk`.

Required command-line tools:

- R / `Rscript`
- Node.js / `node`
- `latexmk` for rebuilding the PDF from `writeup/main_article.tex`
- Google Earth Engine Code Editor for regenerating the raw forest-loss exports

Required R packages include:

```r
c(
  "dplyr", "tidyverse", "readr", "tidyr", "stringr", "purrr",
  "sf", "lwgeom", "igraph", "sfnetworks", "tidygraph",
  "haven", "jsonlite", "fixest", "modelsummary", "kableExtra",
  "ggplot2", "patchwork", "RColorBrewer", "scales"
)
```

The `sf` and `lwgeom` packages require working GEOS/GDAL/PROJ system libraries.

## Instructions to Replicators

1. Open a terminal in the project root.
2. Confirm that the raw source inputs listed above are present.
3. Run the master script:

```sh
Rscript run_reproduction.R
```

4. The generated analysis datasets will be written to `data/final/`.
5. Tables and figures will be written to `output/tables/` and `output/figures/`.
6. To rebuild the LaTeX PDF, run:

```sh
cd writeup
latexmk -pdf main_article.tex
```

LaTeX build products are written to `output/writeup/build/`.

## Code Description

The active code is grouped into three folders:

- `code/cleaning/`: builds network, market-access, forest-loss, ecological-zone,
  forest-reserve, and GSPS mechanism datasets.
- `code/analysis/`: produces thesis tables, figures, robustness checks, placebo
  checks, and mechanism tables.
- `code/gee/`: contains the Earth Engine script for the raw forest-loss exports.

The file `code/final_pipeline_manifest.csv` records the active scripts, their
main outputs, and why they remain part of the final thesis pipeline.

## Final Analysis Datasets

The active analysis-ready datasets in `data/final/` are:

| Dataset | Main use |
| --- | --- |
| `panel_iv_nforestloss_fixed_pop2000_theta5.csv` | Main annual forest-loss regression panel |
| `distant_market_access_iv_fixed_pop2000_theta5.csv` | Distant-market-access IV |
| `market_access_panel_fixed_pop2000_theta5.csv` | Annual fixed-population market access |
| `market_access_panel_fixed_pop2000_theta5_with_world.csv` | World-market-access robustness |
| `travel_times_bilateral.csv` | Bilateral travel-time descriptives |
| `gsps_analysis_panel.csv` | GSPS mechanism analysis |
| `ecological_zones.csv` | Ecological-zone heterogeneity |
| `forest_reserve_shares_pre2001.csv` | Forest-reserve heterogeneity |

## Rebuild Order

`run_reproduction.R` executes the local pipeline in this order:

1. Verify external Earth Engine exports.
2. Build 2000 district population input.
3. Build World Bank world-market inputs.
4. Build road-network and travel-time data.
5. Build market-access panels and instruments.
6. Assemble the final annual forest-loss panel.
7. Build ecological-zone and forest-reserve covariates.
8. Build the GSPS mechanism panel.
9. Generate final thesis tables and figures.

## Tables and Figures

| Thesis output | Script |
| --- | --- |
| Road-upgrade summary table | `code/analysis/road_upgrade_summary_table.R` |
| Data-section market-access and forest-loss figures | `code/analysis/fig_data_section.R` |
| Travel-time, market-access, and forest-loss descriptive tables | `code/analysis/fig_data_section.R` |
| Main PPML and first-stage tables | `code/analysis/estimation.R` |
| Market-access and IV robustness tables | `code/analysis/robustness_section.R` |
| Future-market-access placebo table | `code/analysis/placebo.R` |
| GSPS mechanism table | `code/analysis/mechanism.R` |
| GSPS non-farm ecological-zone mechanism table | `code/analysis/hetero_nonfarm_zone_mechanism.R` |
| Ecological-zone and forest-reserve first-stage appendix tables | `code/analysis/heterogeneity_first_stage_tables.R` |

## LaTeX Source

The active LaTeX source is in `writeup/`.

- Main file: `writeup/main_article.tex`
- Chapter files: `writeup/chapters/`
- Bibliography: `writeup/references.bib`

The LaTeX source reads generated tables from `output/tables/` and figures from
`output/figures/`.

## Archive

Archived material is kept for provenance but is excluded from the active
pipeline:

- `data/archive/`: retired or superseded data files.
- `output/archive/code_cleanup_2026-05-15/`: retired code and rendered reports.
- `output/archive/documentation_cleanup_2026-05-15/`: old folder-level README
  files replaced by this project-level README.
- `output/archive/writeup_cleanup_2026-05-15/`: retired write-up files and old
  LaTeX build artifacts.
