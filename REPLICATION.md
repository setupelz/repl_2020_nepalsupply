# Replication notes

Pelz, S. (2020). Disaggregated household energy supply measurement to support equitable municipal energy planning in rural Nepal. *Energy for Sustainable Development* 59, 8 to 21. https://doi.org/10.1016/j.esd.2020.08.010

The repository has been audited and updated since publication. The following minor changes were identified.

The code in `Code/` was rerun on the archived survey and spatial data, and every table, figure and number in the text and supplementary material that code produces was compared with the published article. The items below are the places where the article, the supplementary material or this archive read differently.

## Changes to results

### Table 5: one row differs from the code's output

Table 5 reports 20,923 clustered people (95%) for Bithadchir. This number matches no file in this archive. The published code gives 22,912 people (104%), and the cluster files saved in August 2020 give the same. The value for Bithadchir therefore reads 22,912 (104%), the code's own output; the other five rows are unchanged. The statement that at least 90% of each municipality's population falls within a cluster still holds.

A share above 100% is possible because the code does not cut the settlement clusters at the municipal boundary, so people living just outside the municipality are counted.

Method note, not the author's method: as an audit check, the clusters were also cut at the municipal boundary. That gives Bithadchir 21,086 people (96%), Chure 94%, Kedarseu 94% and Baddikedar 90%, with the other two rows unchanged.

The three versions are in `Manuscript/Tables/`: `table5_clustered_population_as_published.tex` (the printed table), `table5_clustered_population_updated.tex` (the code's output) and `table5_clustered_population_clipped_method_note.tex` (the boundary-cut check), all made by `Code/04_make_table5_versions.R`.

### Stove stacking above 10% in two municipalities

Section 4.1 says that less than 10% of households in every municipality use more than one stove. The data, and Figure 8(b) of the article itself, show 19% in Dogadaker and 13% in Kedarseu. In the other four municipalities the share is between 2% and 6%. Neither the abstract nor the Conclusion repeats the statement.

## Text and labels

- **Minigrid cut-off.** The text gives the cut-off for the minigrid model as 0.28 (twice). Table 6 and the code use 0.289, which is 0.29 when rounded.
- **Expenditure, not income.** Section 4.1 says median incomes are likely to be three times higher in the highest expenditure group than in the lowest. Figure 5 shows expenditure, not income. The ratio of median annual household expenditure between the two groups is 2.1 to 2.3 in four municipalities and 2.9 to 3.2 in Dogadaker and Badimalika.
- **Table 7, Dogadaker.** The modelled grid connection rate is printed as 26%; the code gives 26.5%, which rounds to 27%.
- **Supplementary Figure A2(d).** The caption reads "ROC Plot - Minigrid"; the panel shows the minigrid KS plot.
- **Lantern costs.** The text says standalone systems are annualised over 10 years. The code uses 5 years for solar lanterns and 10 years for solar home systems.
- **Hydropower factor.** The text describes plant capacity divided by distance. The code divides by distance in km plus 1.
- **Neighbourhood means.** The text describes the mean of the hexagons sharing an edge. The code's mean also includes the hexagon itself.
- **Settlement size.** The text says a cluster needs about 20 people. The code's settings correspond to about 22.5 people.
- **Lighting rule (method note).** A household owning a phone or radio but no light source is placed in service level 0, whereas Table 3 lists these appliances in level 1. Figure 7(a) uses the lighting rule as coded, and the archive keeps it. Counting phone or radio alone as level 1 would lower the level 0 shares substantially (Badimalika's lowest expenditure group from 28% to 12%).

## Notes on this archive

- **Figure 7(a).** In July 2020 the label "Solar Home System" in `Data/raw/choices.xlsx` was shortened to "SHS" for Figure 6, and line 127 of `Code/02_make_access_figures.R` still tested for the long label, so its lighting adjustment for solar home systems did not run. The line now tests for both labels. Without the change, the figure showed up to 5 percentage points more households at service level 0 than the article; with it, the figure matches the article.
- **Random numbers.** The training and test split (Tables 4 and 6) is reproduced only with R's sampler from before version 3.6: `RNGkind(sample.kind = "Rounding")` before running `Code/05_predict_grid_access.R`.
- **Package versions.** The code needs sjlabelled 1.1.6 (newer versions leave category codes unlabelled and stop `Code/01_build_household_data.R`) and h3jsr 1.2.3. The 2020 code used `zonal.stats()` from spatialEco 1.3-2, which depends on a package no longer on CRAN; `Code/helper_zonal_stats.R` reproduces it and gives identical results. `renv.lock` records the full set used.
- **Table 7 from a fresh run.** When the clusters are rebuilt from scratch, one empty, near-zero-area cluster in Chure gets a missing value in the area-weighted step. The sums in `Code/05_predict_grid_access.R` now skip missing values, and a full run gives Chure's printed row (17% grid, 0% minigrid).
- **Inputs made outside R.** The hexagon grid and its travel time, night lights, population and elevation values in `Data/raw/gis/h3.dbf` were computed in QGIS in 2019. `Code/checks/check_spatial_inputs.R` now rebuilds them from public downloads (`Code/00_download_inputs.R`) and matches all 350 hexagons. `Code/07_build_hexagon_covariates.R` writes the hexagon covariates that `Code/08_make_municipal_maps.R` reads, in place of a file no script produced. `Code/06_make_study_area_maps.R` redraws the data layers of Figures 2 and 4; the published versions were drawn in QGIS over web map tiles, so the layout differs. Figure 1 (GridSample) and Tables 2 and 3 were made by hand.

## Data

The household survey was collected for the RERA programme run by GIZ and AEPC. It is not public and is shared only with written consent from GIZ Nepal; requests go to the author. A requester receives `Data/raw/full_dataset.xlsx`, made by `Code/checks/make_deidentified_survey.R`: respondent and village names, phone numbers, enumerator ids and free-text remarks are blanked, and household GPS is kept because the hexagon assignment needs it. The analysis dataset built from it is identical to the original in every column the analysis uses. The original identified files never enter a repository.

The settlement layer (HRSL), travel time, elevation (SRTM), administrative boundaries (GADM) and transmission network are downloaded by `Code/00_download_inputs.R`. The night lights (VIIRS) need a free Earth Observation Group account and are downloaded by hand.
