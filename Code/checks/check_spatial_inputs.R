# Check (run last by run_all.R): rebuild the shipped spatial inputs from public sources and compare.
# Usage, from the repository root, after Code/00_download_inputs.R:  Rscript Code/checks/check_spatial_inputs.R
#
# In 2019 the hexagon covariates in Data/raw/gis/h3.dbf and the municipal zonal means in
# Data/raw/Admin/municipboundaries.dbf were computed in QGIS. This script redoes those
# steps in R and compares the result with the shipped files:
#   1. the H3 resolution-7 grid (as the 2019 hexagon script did): 752 hexagons over the 15 surveyed
#      municipalities, the 786 hexagon-municipality pairs in Data/raw/gis/h3id_municiplabel,
#      and the 350 hexagons of Data/raw/gis/h3.shp that touch the six study municipalities;
#   2. zonal statistics as QGIS computes them: cells whose centre lies in the polygon,
#      or, where at most one valid cell centre does, the area-weighted value;
#   3. the substations against the World Bank download;
#   4. Data/raw/HRSL/hrsl_cropmask.tif against the 2020 file's size and cell sum.
# It writes nothing over the shipped files. The comparison goes to
# Data/processed/spatial_inputs_check.csv; the script stops if a check fails.
#
# Not rebuilt: gdp_mean (Kummu et al. 2018 GDP per capita, not downloaded), for_prop
# and cul_prop (GlobeLand30, registration required). No script that makes a paper
# output reads them.

library(pacman)
p_load(dplyr, here, sf, h3jsr, raster, exactextractr)
sf_use_s2(FALSE)

m15 <- st_read(here("Data", "raw", "Admin", "municipboundaries.shp"), quiet = TRUE)
m6 <- st_read(here("Data", "raw", "gis", "Admin", "municipboundaries.shp"), quiet = TRUE)
h3_old <- st_read(here("Data", "raw", "gis", "h3.shp"), quiet = TRUE)
lab_old <- st_read(here("Data", "raw", "gis", "h3id_municiplabel.shp"), quiet = TRUE)
res <- list()
add <- function(item, n_equal, n, max_abs_diff = NA_real_) {
  res[[length(res) + 1]] <<- data.frame(item, n_equal, n, max_abs_diff)
  cat(sprintf("%-40s %4d / %4d  max abs diff %s\n", item, n_equal, n, signif(max_abs_diff, 3)))
}

# 1. Hexagon grid, as the 2019 hexagon script ---------------------------------------------
sf_municip <- m15 %>% arrange(lot, municip) %>% st_transform(4326)
pts <- suppressWarnings(st_make_grid(sf_municip, cellsize = 0.01) %>%
                          st_intersection(sf_municip) %>% st_centroid())
hex <- point_to_h3(pts, res = 7, simple = FALSE)
hex <- h3_to_polygon(hex$h3_resolution_7, simple = FALSE) %>% as_tibble() %>%
  distinct(h3_address, .keep_all = TRUE) %>%
  transmute(h3id = h3_address, featureid = row.names(.), geometry = geometry) %>% st_sf()

lab_new <- st_join(hex, st_transform(m15["municip"], 4326), join = st_intersects, left = FALSE)
key <- function(x) paste(x$h3id, x$municip, as.character(x$featureid))
add("hexagon-municipality pairs (h3id_municiplabel)", length(intersect(key(lab_new), key(lab_old))),
    max(nrow(lab_old), nrow(lab_new)))

in6 <- lengths(st_intersects(hex, st_transform(m6, 4326))) > 0
h3_new <- hex[in6, ]
m <- match(h3_old$h3id, h3_new$h3id)
add("study hexagons (h3.shp), id and featureid",
    sum(!is.na(m) & as.character(h3_new$featureid[m]) == as.character(h3_old$featureid)),
    max(nrow(h3_old), nrow(h3_new)))
h3_new <- h3_new[m, ]

# 2. Zonal statistics ------------------------------------------------------------
zonal <- function(r, polys, fun) {
  r <- crop(r, extent(st_bbox(st_transform(polys, crs(r)))) + 0.05)
  p <- st_transform(polys, crs(r))
  v <- raster::extract(r, as(p, "Spatial"))
  out <- vapply(v, function(x) if (fun == "mean") mean(x, na.rm = TRUE) else sum(x, na.rm = TRUE), numeric(1))
  few <- vapply(v, function(x) sum(!is.na(x)) <= 1, logical(1))
  if (any(few)) out[few] <- exact_extract(r, p[few, ], fun, progress = FALSE)
  out
}
rasters <- list(
  acc_mean = list(here("Data", "raw", "gis", "Accessibility", "acc_2015_nepal.tif"), "mean"),
  dem_mean = list(here("Data", "raw", "gis", "Elevation", "elevation_mosaic.tif"), "mean"),
  pop_sum  = list(here("Data", "raw", "HRSL", "population_npl_2018-10-01.tif"), "sum"),
  nl_mean  = list(list.files(here("Data", "raw", "gis", "Nightlights"), "\\.tif$", full.names = TRUE)[1], "mean"))
for (v in names(rasters)) {
  f <- rasters[[v]][[1]]
  if (is.na(f) || !file.exists(f)) { cat(v, ": raster not present, skipped\n"); next }
  r <- raster(f)
  a <- zonal(r, h3_new, rasters[[v]][[2]]); b <- h3_old[[v]]
  add(paste0("h3.dbf ", v), sum(abs(a - b) < 1e-6 * pmax(1, abs(b))), length(b), max(abs(a - b)))
  a <- zonal(r, m15, rasters[[v]][[2]]); b <- m15[[v]]
  add(paste0("municipboundaries.dbf ", v), sum(abs(a - b) < 1e-6 * pmax(1, abs(b))), length(b), max(abs(a - b)))
}

# 3. Substations -------------------------------------------------------------------
wb <- st_read(here("Data", "raw", "gis", "WorldBank", "nep40402_substations.shp"), quiet = TRUE)
sub <- st_read(here("Data", "raw", "gis", "Grid", "substations.shp"), quiet = TRUE)
d <- as.numeric(st_distance(st_transform(wb, st_crs(sub)), sub, by_element = TRUE))
add("substations (World Bank nep40402)", sum(d < 0.01), nrow(sub), max(d))

# 4. HRSL crop -----------------------------------------------------------------------
# 2020 file: 11855 x 27057 cells, 51768 non-missing, sum 377290.783184
cm <- raster(here("Data", "raw", "HRSL", "hrsl_cropmask.tif")); cv <- values(cm)
add("hrsl_cropmask.tif cells, non-missing, sum",
    as.integer(all(dim(cm)[1:2] == c(11855, 27057)) && sum(!is.na(cv)) == 51768 &&
                 abs(sum(cv, na.rm = TRUE) - 377290.783184) < 1e-3), 1)

out <- bind_rows(res)
write.csv(out, here("Data", "processed", "spatial_inputs_check.csv"), row.names = FALSE)
# The municipal means feed only Data/processed/unused/municip_sumstats.tex, which is not
# in the paper. For three municipalities the 2019 night-lights means differ from a
# centre-of-cell mean by up to 0.007 (with the 2019 raster too); the method behind
# them is not known. They are reported, not enforced.
enforced <- !grepl("^municipboundaries", out$item)
if (any(out$n_equal[enforced] < out$n[enforced])) stop("spatial inputs differ from the shipped files; see Data/processed/spatial_inputs_check.csv")
