# Regenerate the code-based tables and figures of Pelz (2020), Energy for
# Sustainable Development 59, 8-21.
# Usage, from the repository root:  Rscript run_all.R
# Reads: the restricted survey files in Data/raw/ and the public spatial inputs from
#        Code/00_download_inputs.R (see README.md, "Data").
# Writes: Data/processed/, Manuscript/Figures/*.png, Manuscript/Tables/*.tex (see README.md).
# Each step runs in its own R process, in order. Runtime about 7 minutes.

if (!nzchar(Sys.getenv("RENV_PROJECT"))) {
  stop("renv is not active: run from the repository root so .Rprofile loads renv, ",
       "after renv::restore() (see README.md).")
}
need <- c("Data/raw/full_dataset.xlsx", "Data/raw/gis/h3_uuid.xlsx", "Data/raw/gis/mhp_locations.shp",
          "Data/raw/HRSL/hrsl_cropmask.tif", "Data/raw/gis/Admin/gadm36_NPL_3.shp",
          "Data/raw/gis/Elevation/elevation_mosaic.tif", "Data/raw/gis/WorldBank/nep40402_grid.shp")
miss <- need[!file.exists(need)]
if (length(miss)) {
  stop("Missing input files (see README.md, Data): ", paste(miss, collapse = ", "))
}
cat("R:", R.version.string, "\n")
dir.create("Data/processed/unused", recursive = TRUE, showWarnings = FALSE)

# The published train/test split (Tables 4 and 6) was drawn with R's pre-3.6
# sampler; set.seed() in Step 5 inherits this setting.
rng <- 'suppressWarnings(RNGkind(sample.kind = "Rounding"));'

# Step 8 calls functions from packages it does not load (in 2020 they were
# attached by earlier scripts in the same session). sjlabelled goes last so its
# as_label() masks ggplot2's. Attached for that step only.
preload <- paste0(
  "suppressPackageStartupMessages({library(dplyr); library(here); library(readxl);",
  " library(stringr); library(forcats); library(stargazer); library(ggplot2);",
  " library(sf); library(tidyr); library(sjlabelled)});")

# Step 9 calls stargazer() and here() without loading them.
preload_extra <- "suppressPackageStartupMessages({library(here); library(stargazer)});"

steps <- c(
  "Code/01_build_household_data.R",     # Data/processed/analysisdataset.rds
  "Code/02_make_access_figures.R",      # Figs. 5 to 9
  "Code/03_cluster_settlements.R",      # Data/processed/clusters.gpkg
  "Code/04_make_table5_versions.R",     # Table 5, as published, updated, clipped
  "Code/05_predict_grid_access.R",      # Tables 4, 6, 7; Figs. 10, 11; SI Fig. A2
  "Code/06_make_study_area_maps.R",     # Figs. 2, 4 (redrawn without web tiles)
  "Code/07_build_hexagon_covariates.R", # Data/processed/h3_covariates.gpkg
  "Code/08_make_municipal_maps.R",      # Fig. 3; SI Fig. A1
  "Code/09_make_table1.R",              # Table 1
  "Code/checks/check_spatial_inputs.R"  # shipped hexagon values vs public sources
)
rscript <- file.path(R.home("bin"), "Rscript")
for (s in steps) {
  cat("\n== ", s, "\n", sep = "")
  t0 <- Sys.time()
  expr <- paste0(rng, if (grepl("/08_", s)) preload else "",
                 if (grepl("/09_", s)) preload_extra else "",
                 sprintf('source("%s", echo = FALSE)', s))
  status <- system2(rscript, c("-e", shQuote(expr)))
  if (status != 0) stop(s, " failed (exit ", status, ")")
  cat("elapsed:", format(Sys.time() - t0), "\n")
}
