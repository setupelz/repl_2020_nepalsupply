# Step 7: hexagon covariates for Code/08_make_municipal_maps.R (Fig. 3, SI Fig. A1).
#
# The 2020 analysis read a file grid_predict.gpkg,
# which no archived script wrote. This script rebuilds its covariate columns from
# Data/raw/gis/h3.shp, the substations and the micro-hydropower plants, and writes
# Data/processed/h3_covariates.gpkg. Checked against the 2020 file: all 15 covariate
# columns agree for all 350 hexagons (largest difference 1e-11).
#
# Substation distance and the hydropower factor are computed as in Code/05_predict_grid_access.R,
# but in the hexagons' own projection (UTM 45N, EPSG:32645), as the 2020 file was.
# Code/05_predict_grid_access.R computes the same two quantities in UTM 44N (EPSG:32644) for the
# models; the two differ by up to 234 m and 0.13. The 2020 file's model columns
# (Grid, Minigrid) are not rebuilt: Code/08_make_municipal_maps.R does not read them.
#
# Input: Data/raw/gis/mhp_locations.shp (restricted, see README). The output holds the
# hydropower factor and so stays out of the repository (package_excludes.txt).

library(pacman)
p_load(dplyr, here, sf, h3jsr)

h3_df <- sf::st_read(here("Data", "raw", "gis", "h3.shp"), quiet = TRUE)   # EPSG:32645

mhp <- sf::st_read(here("Data", "raw", "gis", "mhp_locations.shp"), quiet = TRUE) %>%
  st_transform(st_crs(h3_df)) %>%
  mutate(dist = as.numeric(power) * 100) %>%
  filter(!is.na(dist))

# Hydropower factor: sum over plants within power * 100 m of the hexagon of
# power / (distance in km + 1), as mhp_factor() in Code/05_predict_grid_access.R
h3_df$mhp_factor <- vapply(seq_len(nrow(h3_df)), function(i) {
  d <- as.numeric(st_distance(mhp, h3_df[i, ]))
  k <- d <= mhp$dist
  sum(mhp$power[k] / (d[k] / 1000 + 1))
}, numeric(1))

subst <- sf::st_read(here("Data", "raw", "gis", "Grid", "substations.shp"), quiet = TRUE) %>%
  st_transform(st_crs(h3_df))
h3_df$subs_dist <- as.numeric(st_distance(h3_df, subst[st_nearest_feature(h3_df, subst), ],
                                          by_element = TRUE))

# Means over each hexagon and its six neighbours, as in Code/05_predict_grid_access.R
vars <- c("acc_mean", "subs_dist", "mhp_factor", "nl_mean", "pop_sum")
tab <- st_drop_geometry(h3_df)
nb <- bind_rows(lapply(h3_df$h3id, function(i) {
  tab %>% filter(h3id %in% get_kring(i)[[1]]) %>%
    summarise_at(vars, list(neighboursmean = ~mean(.))) %>%
    mutate(h3id = i)
}))
h3_df <- left_join(h3_df, nb, by = "h3id")

sf::write_sf(h3_df, here("Data", "processed", "h3_covariates.gpkg"), delete_dsn = TRUE)
