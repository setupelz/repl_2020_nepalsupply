# Step 3: cluster the HRSL settlement layer in the six study municipalities.
# Reads: Data/raw/Admin/municipboundaries.shp, Data/raw/HRSL/hrsl_cropmask.tif.
# Writes: Data/processed/clusters.gpkg, clustersummary.rds; the code's own Table 5
#         goes to Data/processed/unused/clustsummary.tex (Step 4 writes the paper versions).
# Paper: input to Table 5 (Step 4) and Table 7 (Step 5).

# Load Necessary Packages ------------------------------------------------------

library(pacman)

# Tidyverse
p_load(dplyr, tidyr)

# Spatial
p_load(sf, mapview, dbscan, exactextractr)
source(here::here("Code", "helper_zonal_stats.R"))  # zonal.stats() as in spatialEco 1.3-2

# Miscellaneous 
p_load(here)

# Load Data --------------------------------------------------------------------

municip <- st_read(here("Data", "raw", "Admin", "municipboundaries.shp")) %>% 
  dplyr::select(label = municip_la, geometry) %>% 
  filter(label %in% c("Dogadaker", "Kedarseu", "Bithadchir", 
                             "Badimalika", "Baddikedar", "Chure"))

# Crop and mask large HRSL dataset to administrative boundaries, save tif
# hrsl <- raster::raster(here("Data", "raw", "HRSL", "population_npl_2018-10-01.tif"))
# hrsl  <- raster::crop(hrsl,municip)
# hrsl  <- raster::mask(hrsl,municip)
# raster::writeRaster(hrsl, here("Data", "raw", "HRSL", "hrsl_cropmask.tif"))

hrsl <- raster::raster(here("Data", "raw", "HRSL", "hrsl_cropmask.tif")) %>% 
  raster::crop(municip) %>% 
  raster::mask(municip)

hrsl <- raster::projectRaster(hrsl, crs = "+proj=utm +zone=44 +datum=WGS84 +units=m +no_defs")
municip <- st_transform(municip, crs = "EPSG:32644")

# Cluster households -----------------------------------------------------------

# Transform raster centerpoints to points
pts_hrsl  <- raster::rasterToPoints(hrsl, spatial=TRUE) %>% 
  tbl_df()

pts_hrsl_save <- pts_hrsl # Saving because this is a time-consuming operation

# DBSCAN to cluster on the distance and a minimum number of points per cluster
pts_hrsl <- pts_hrsl_save

pts_hrsl$hrsl_cropmask <- pts_hrsl$hrsl_cropmask / 4.5

pts_hrsl$cluster <- dbscan(pts_hrsl[,c("x", "y")], eps = 200, 
                           minPts = 5, weights = pts_hrsl$hrsl_cropmask)$cluster

for(clusterid in 1:nrow(pts_hrsl)) {
  if (pts_hrsl[clusterid,]$cluster == 0) {
    pts_hrsl[clusterid,]$cluster <- max(pts_hrsl$cluster) + 1
  }
}

length(unique(pts_hrsl$cluster))

# Split the original data into two according dbscan clustering
pts_hrsl_clustered  <- pts_hrsl %>% filter(cluster != 0)

# Save clustered data as polygons
pts_hrsl_clustered <- pts_hrsl_clustered %>%
  st_as_sf(coords = c("x","y"), crs = 32644) %>%
  group_by(cluster) %>% 
  summarise() %>% 
  st_convex_hull() %>% 
  st_union(by_feature = FALSE) %>% 
  st_collection_extract(type = c("POLYGON"), warn = FALSE) %>% 
  st_sf()

pts_hrsl_clustered <- st_join(pts_hrsl_clustered, 
                              municip %>% st_cast("POLYGON") %>% st_buffer(-0.002), join = st_intersects)

pts_hrsl_clustered <- pts_hrsl_clustered %>% 
  filter(!is.na(label)) %>% 
  tbl_df() %>% 
  group_by(label) %>% 
  mutate(clusterid = dplyr::row_number(),
         clusterid = paste0(label, "_", clusterid)) %>% 
  ungroup() %>% 
  st_sf()

pts_hrsl_clustered$hrslpop <- round(zonal.stats(pts_hrsl_clustered, hrsl, stats = "sum")[,1],0)

mapview(pts_hrsl_clustered, zcol = "clusterid") + mapview(municip)

st_write(pts_hrsl_clustered, here("Data", "processed", "clusters.gpkg"), delete_layer = T)

# Summarise total clustered population versus free population ------------------

municip$hrslpop <- round(zonal.stats(municip, hrsl, stats = "sum")[,1],0)

clustered_pop <- pts_hrsl_clustered %>% 
  tbl_df() %>% 
  group_by(label) %>% 
  summarise(hrslpop_clustered = sum(hrslpop))

comparison <- left_join(clustered_pop, municip) %>% 
  mutate(perc_clustered = round(hrslpop_clustered / hrslpop,2)) %>% 
  tbl_df() %>% 
  dplyr::select(-geometry)

comparison %>% 
  transmute("Municipality" = as.character(label),
            "HRSL Population" = as.numeric(hrslpop), 
            "Clustered Population" = as.numeric(hrslpop_clustered),
            "Percentage Clustered" = scales::percent(perc_clustered, accuracy = 1)) %>% 
  stargazer::stargazer(summary = F, rownames = F, float = F,
                       out = here::here("Data", "processed", "unused", "clustsummary.tex"))

saveRDS(comparison, here::here("Data", "processed", "clustersummary.rds"))


