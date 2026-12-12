# Disaggregated household energy supply measurement to support equitable municipal energy planning in rural Nepal

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25122595.svg)](https://doi.org/10.5281/zenodo.25122595)

Archived on Zenodo: https://doi.org/10.5281/zenodo.25122595 (all versions).

Replication archive for:

> Pelz, S. (2020). Disaggregated household energy supply measurement to support
> equitable municipal energy planning in rural Nepal. *Energy for Sustainable
> Development* 59, 8-21. https://doi.org/10.1016/j.esd.2020.08.010

There is no public data deposit for this paper. Replication notes: `REPLICATION.md`.

## Run

Requires R 4.2.3 and the restricted survey files (see Data). Packages are pinned
in `renv.lock`, including sjlabelled 1.1.6 (later versions break the label
mapping in `Code/01_build_household_data.R`) and h3jsr 1.2.3 (`get_kring()` was
removed in 1.3). The 2020 code called `zonal.stats()` from spatialEco 1.3-2,
which needs rgeos, no longer on CRAN; `Code/helper_zonal_stats.R` reproduces
that function with exactextractr and gives identical cluster and municipal
population sums. margins and prediction are installed from CRAN source archives.

```bash
git clone <this repository>
cd repl_2020_nepalsupply
Rscript -e 'renv::restore()'
Rscript Code/00_download_inputs.R
# place the restricted files (see Data); optionally the VIIRS file
Rscript run_all.R
```

`Code/00_download_inputs.R` fetches the public spatial inputs (about 165 MB)
into `Data/raw/`. `run_all.R` then runs Steps 1 to 9 and the spatial-input check
in order, each in its own R process, with R's pre-3.6 sampler
(`RNGkind(sample.kind = "Rounding")`), which the published train/test split
needs. Runtime about 7 minutes, half of it in the spatial-input check.

## Layout

```
run_all.R             runs Code/01 to Code/09 and Code/checks/check_spatial_inputs.R in order
Code/                 numbered steps; helper_functions.R and helper_zonal_stats.R are sourced by them
Code/checks/          spatial-input check (run by run_all.R); de-identification of the survey (not run)
Data/raw/             shipped inputs; restricted and downloaded inputs go here (not in git)
Data/processed/       files written by the steps (not in git; unused/ holds outputs not in the paper)
Manuscript/Figures/   figures, named by their number in the paper
Manuscript/Tables/    tables, named by their number in the paper
renv/, renv.lock      pinned R environment
REPLICATION.md        replication notes
package_excludes.txt  files that never enter the repository
```

## Scripts and outputs

| Script | Output | Paper |
| --- | --- | --- |
| `Code/00_download_inputs.R` | `Data/raw/HRSL/`, `Data/raw/gis/Accessibility/`, `Admin/gadm36_NPL_*`, `Elevation/`, `WorldBank/` | inputs |
| `Code/01_build_household_data.R` | `Data/processed/analysisdataset.rds` (restricted) | analysis data |
| `Code/02_make_access_figures.R` | `Manuscript/Figures/fig5a_annual_expenditure.png`, `fig5b_annual_expenditure_by_group.png` | Fig. 5(a), (b) |
| `Code/02_make_access_figures.R` | `Manuscript/Figures/fig6a_electricity_technology.png`, `fig6b_supply_access.png` | Fig. 6(a), (b) |
| `Code/02_make_access_figures.R` | `Manuscript/Figures/fig7a_energy_service_levels.png`, `fig7b_electricity_cost.png` | Fig. 7(a), (b) |
| `Code/02_make_access_figures.R` | `Manuscript/Figures/fig8a_current_stove.png`, `fig8b_stove_stacking.png` | Fig. 8(a), (b) |
| `Code/02_make_access_figures.R` | `Manuscript/Figures/fig9a_woodfuel_bought_collected.png`, `fig9b_woodfuel_bought_collected_per_person.png` | Fig. 9(a), (b) |
| `Code/03_cluster_settlements.R` | `Data/processed/clusters.gpkg`, `clustersummary.rds` | input to Tables 5 and 7 |
| `Code/04_make_table5_versions.R` | `Manuscript/Tables/table5_clustered_population_as_published.tex`, `table5_clustered_population_updated.tex`, `table5_clustered_population_clipped_method_note.tex` | Table 5 as printed, as the code gives it, and with clusters cut at the municipal boundary (`REPLICATION.md`) |
| `Code/05_predict_grid_access.R` | `Manuscript/Tables/table4_train_test_summary.tex` | Table 4 |
| `Code/05_predict_grid_access.R` | `Manuscript/Tables/table6_brt_validation.tex` | Table 6 |
| `Code/05_predict_grid_access.R` | `Manuscript/Figures/fig10_relative_influence.png` | Fig. 10 |
| `Code/05_predict_grid_access.R` | `Manuscript/Figures/fig11_predicted_access_map.png`; `Data/processed/clusters_elecpred.gpkg` | Fig. 11 |
| `Code/05_predict_grid_access.R` | `Manuscript/Tables/table7_municipal_access_prediction.tex` | Table 7 |
| `Code/05_predict_grid_access.R` | `Manuscript/Figures/figA2a_roc_grid.png`, `figA2b_ks_grid.png`, `figA2c_roc_minigrid.png`, `figA2d_ks_minigrid.png` | SI Fig. A2(a) to (d) |
| `Code/05_predict_grid_access.R` | `Data/processed/traintestexample.gpkg` (restricted) | Fig. 4 input |
| `Code/06_make_study_area_maps.R` | `Manuscript/Figures/fig2_study_area_updated.png` | Fig. 2, redrawn without web map tiles (layout differs) |
| `Code/06_make_study_area_maps.R` | `Manuscript/Figures/fig4_train_test_example_updated.png` | Fig. 4, redrawn the same way |
| `Code/07_build_hexagon_covariates.R` | `Data/processed/h3_covariates.gpkg` (holds the hydropower factor) | input to Step 8 |
| `Code/08_make_municipal_maps.R` | `Manuscript/Figures/fig3_households_surveyed.png` | Fig. 3 |
| `Code/08_make_municipal_maps.R` | `Manuscript/Figures/figA1_covariates_1.png` to `figA1_covariates_5.png` | SI Fig. A1 |
| `Code/09_make_table1.R` | `Manuscript/Tables/table1_grid_sample.tex` | Table 1 (values typed in the script) |
| `Code/checks/check_spatial_inputs.R` | `Data/processed/spatial_inputs_check.csv` | rebuilds `Data/raw/gis/h3.*`, `h3id_municiplabel.*` and the municipal means from the downloads and compares; stops if a hexagon value differs |

Steps 2, 3, 8 and 9 also write figures and tables that the paper does not use;
they go to `Data/processed/unused/`.

`Manuscript/Figures/fig2_study_area_as_published.png` and
`fig4_train_test_example_as_published.png` are the published Figs. 2 and 4,
made in QGIS over web map tiles; no script regenerates them. Step 6 redraws
their data layers as the `_updated` versions. Also not generated by code: Fig. 1
(GridSample) and Tables 2 and 3 (typed in the manuscript).

Where a full run differs from the paper (details in `REPLICATION.md`):
- Table 5: the Bithadchir row is 22,912 (104%), not the printed 20,923 (95%).
- Table 7: Dogadaker's modelled grid rate is 27% (26.5%), printed as 26%.
- Figs. 2 and 4: redrawn in R without web map tiles, so the layout differs; the
  data layers are the same.

Changed in the code so that a full run matches the paper:
- Fig. 7(a): `Data/raw/choices.xlsx` labels solar home systems "SHS" since July
  2020; line 127 of `Code/02_make_access_figures.R` tests both labels (the 2020
  code tested only "Solar Home System" and showed up to 5 percentage points more
  households at level 0).
- Table 7: in a full run, one zero-population Chure cluster gets a missing
  likelihood; the sums in `Code/05_predict_grid_access.R` skip it
  (`na.rm = TRUE`), which gives the printed Chure row.

The percentage labels in the bar charts of Step 2 are placed with
`geom_label_repel(seed = 1)`; the 2020 code had no seed, so label positions in
the published figures differ slightly from a rerun (the values do not).

`Code/07_build_hexagon_covariates.R` computes substation distance and the
hydropower factor in UTM 45N, as the 2020 file read by Step 8 did;
`Code/05_predict_grid_access.R` computes them in UTM 44N for the models
(differences up to 234 m and 0.13).

| Script in `Code/checks/` not run by `run_all.R` | What it does |
| --- | --- |
| `make_deidentified_survey.R` | Writes `Data/raw/full_dataset.xlsx` from the identified survey file (given as an argument), blanking respondent and village names, phone numbers, enumerator ids and free-text remarks |

## Data

**The household survey is not public.** It was collected in June and July 2018
for the Renewable Energy for Rural Areas programme (RERA), implemented jointly
by GIZ and AEPC, and is released only with written consent from GIZ Nepal.
Requests go to the author (Setu Pelz, IIASA). The code runs unchanged once the
restricted files below are placed in `Data/raw/`; without them nothing in the
pipeline runs, because every step starts from the survey.

Restricted files (on request, GIZ Nepal consent):

| File | Contents | Read by |
| --- | --- | --- |
| `Data/raw/full_dataset.xlsx` | Survey, 5,969 households in 15 municipalities, de-identified (respondent and village names, phone numbers, enumerator ids and free-text remarks blanked; household GPS kept for the hexagon assignment). Made by `Code/checks/make_deidentified_survey.R` | `Code/01_build_household_data.R` |
| `Data/raw/gis/h3_uuid.xlsx` | Household to H3 hexagon | `Code/08_make_municipal_maps.R` |
| `Data/raw/gis/mhp_locations.*` | RERA micro-hydropower plant locations (RERA 2019) | `Code/05_predict_grid_access.R`, `Code/07_build_hexagon_covariates.R` |

Third-party files, downloaded by `Rscript Code/00_download_inputs.R` (about 165
MB; none is redistributed here). Each download is checked against the file used
in 2019 or 2020:

| File | Source | Check | Licence |
| --- | --- | --- | --- |
| `Data/raw/HRSL/population_npl_2018-10-01.tif`, `hrsl_cropmask.tif` | High Resolution Settlement Layer, Nepal, 2018-10-01 (Facebook Connectivity Lab and CIESIN), Humanitarian Data Exchange, dataset `f8d1b3cf-fd3e-4be1-aadb-025466650b4a`; the crop is the commented block in `Code/03_cluster_settlements.R`, applied to the 15 surveyed municipalities | md5 identical; crop has the same cells and sum | CC BY 4.0 |
| `Data/raw/gis/Accessibility/acc_2015_nepal.tif` | Travel time to cities 2015 (Weiss et al. 2018, *Nature* 553, 333-336), Malaria Atlas Project WCS, masked to GADM level 0 | identical cell values | Malaria Atlas Project open data; terms not checked |
| `Data/raw/gis/Admin/gadm36_NPL_*` | GADM 3.6, Nepal (gadm.org) | md5 identical | non-commercial use, no redistribution |
| `Data/raw/gis/Elevation/elevation_mosaic.tif` | SRTM 90 m v4.1 (Jarvis et al. 2008, CGIAR-CSI), tiles 53_06, 53_07, 54_06, 54_07 | hexagon and municipal means identical | non-commercial use; no redistribution without CIAT's permission |
| `Data/raw/gis/WorldBank/nep40402_*` | World Bank, Nepal electricity transmission network 2013 (energydata.info, `nepal-electricity-transmission-network-2013`) | `Data/raw/gis/Grid/substations.*` holds the same 65 points, reprojected | CC BY 4.0 |
| `Data/raw/gis/Nightlights/*.tif` (manual) | VIIRS DNB annual composite 2016, `vcm-orm-ntl` v1.0, tile 75N060E, `avg_rade9` (Earth Observation Group, Payne Institute, eogdata.mines.edu; needs a free account) | hexagon means identical with the clipped copy used in 2019 (a fresh download was not tested); optional, `Code/checks/check_spatial_inputs.R` skips it when absent | EOG terms; not checked |

Shipped in this repository (no household data):

| File | Contents | Source | Licence |
| --- | --- | --- | --- |
| `Data/raw/codebook.xlsx`, `Data/raw/choices.xlsx` | Survey codebook and answer labels | author | MIT (with the code) |
| `Data/raw/loadmodelapp.xlsx` | Appliance to service-level and wattage mapping | author | MIT (with the code) |
| `Data/raw/gis/h3.*` | H3 resolution-7 hexagons over the six study municipalities, with hexagon means of travel time, elevation, GDP, population, night lights and land cover | author; computed in QGIS in 2019. `Code/checks/check_spatial_inputs.R` rebuilds the hexagons and the travel time, elevation, population and night-lights values from the downloads above; GDP (Kummu et al. 2018) and land cover (GlobeLand30) are not rebuilt and feed no paper output | MIT (with the code) |
| `Data/raw/gis/h3id_municiplabel.*` | Hexagon to municipality | author | MIT (with the code) |
| `Data/raw/Admin/municipboundaries.*`, `Data/raw/gis/Admin/municipboundaries.*` | Municipal boundaries (15 and 6 municipalities) with zonal means | Government of Nepal, Survey Department, local-unit boundaries (2017), extract of the study-area municipalities; zonal means added by the author | shipped as an extract with attribution to the Government of Nepal, Survey Department |
| `Data/raw/gis/Grid/substations.*` | Substations (65 points) | World Bank, Nepal electricity transmission network 2013 (Arderne 2013 as cited in the paper), reprojected to UTM 45N | CC BY 4.0 |
