# Step 6: Fig. 2 (study area in Province 7) and Fig. 4 (training and testing hexagons in Chure).
#
# The published maps were drawn in QGIS over OpenStreetMap and OpenTopoMap tiles
# (Manuscript/Figures/fig2_study_area_as_published.png, fig4_train_test_example_as_published.png).
# This script draws the same layers in R without web tiles, so the layout, the
# background and the label placement differ from the article; the data layers are
# the same.
#
# Inputs: GADM 3.6 districts and SRTM elevation (Code/00_download_inputs.R), the World Bank
# transmission lines (Code/00_download_inputs.R), Data/raw/gis/Admin/municipboundaries.shp,
# Data/raw/gis/Grid/substations.shp, Data/processed/traintestexample.gpkg (written by
# Code/05_predict_grid_access.R; restricted, see README), and Data/raw/gis/mhp_locations.shp
# (restricted; drawn when present).
# Outputs: Manuscript/Figures/fig2_study_area_updated.png, fig4_train_test_example_updated.png

library(pacman)
p_load(dplyr, here, sf, raster, ggplot2, ggrepel)
sf_use_s2(FALSE)

# Province 7 (Sudurpashchim) is the union of its nine districts.
p7_districts <- c("Achham", "Baitadi", "Bajhang", "Bajura", "Dadeldhura",
                  "Darchula", "Doti", "Kailali", "Kanchanpur")
gadm3 <- st_read(here("Data", "raw", "gis", "Admin", "gadm36_NPL_3.shp"), quiet = TRUE)
province <- gadm3 %>% filter(NAME_3 %in% p7_districts) %>% st_union() %>% st_sf()
country <- st_read(here("Data", "raw", "gis", "Admin", "gadm36_NPL_0.shp"), quiet = TRUE)
municip <- st_read(here("Data", "raw", "gis", "Admin", "municipboundaries.shp"), quiet = TRUE) %>%
  st_transform(4326)
subst <- st_read(here("Data", "raw", "gis", "Grid", "substations.shp"), quiet = TRUE) %>% st_transform(4326)
lines <- st_read(here("Data", "raw", "gis", "WorldBank", "nep40402_grid.shp"), quiet = TRUE) %>% st_transform(4326)
mhp_file <- here("Data", "raw", "gis", "mhp_locations.shp")
mhp <- if (file.exists(mhp_file)) st_read(mhp_file, quiet = TRUE) %>% st_transform(4326) else NULL

bb <- st_bbox(st_buffer(province, 0.05))

dem <- raster(here("Data", "raw", "gis", "Elevation", "elevation_mosaic.tif")) %>%
  crop(extent(bb["xmin"], bb["xmax"], bb["ymin"], bb["ymax"])) %>%
  aggregate(fact = 6) %>%
  mask(as(province, "Spatial"))
dem_df <- as.data.frame(dem, xy = TRUE, na.rm = TRUE)
names(dem_df)[3] <- "elev"

layer_keys <- c("Surveyed Municipalities" = "magenta3", "Grid Substation" = "darkorange3",
                "Hydropower Plant" = "deepskyblue3", "Transmission Grid" = "black")

p2 <- ggplot() +
  geom_raster(data = dem_df, aes(x, y, fill = elev)) +
  scale_fill_viridis_c("Elevation (metres)", option = "viridis", direction = -1,
                       limits = c(0, 5000), oob = scales::squish) +
  geom_sf(data = country, fill = NA, colour = "black", linewidth = 0.9) +
  geom_sf(data = province, fill = NA, colour = "black", linewidth = 0.5) +
  geom_sf(data = lines, aes(colour = "Transmission Grid"), linewidth = 0.3) +
  geom_sf(data = municip, aes(colour = "Surveyed Municipalities"), fill = NA, linewidth = 0.7) +
  { if (!is.null(mhp)) geom_sf(data = mhp, aes(colour = "Hydropower Plant"), size = 0.9) } +
  geom_sf(data = subst, aes(colour = "Grid Substation"), size = 1.4) +
  ggrepel::geom_label_repel(data = municip, aes(label = municip_la, geometry = geometry),
                            stat = "sf_coordinates", size = 3, label.size = 0, fill = "white",
                            seed = 1, min.segment.length = 1) +
  scale_colour_manual(NULL, values = layer_keys) +
  coord_sf(xlim = bb[c("xmin", "xmax")], ylim = bb[c("ymin", "ymax")], expand = FALSE) +
  labs(x = NULL, y = NULL) +
  theme_bw() +
  theme(legend.position = "right")

ggsave(here("Manuscript", "Figures", "fig2_study_area_updated.png"), p2, width = 9, height = 6.4, dpi = 200)

# Fig. 4 ---------------------------------------------------------------------------
tt <- st_read(here("Data", "processed", "traintestexample.gpkg"), quiet = TRUE) %>% st_transform(4326)
bb4 <- st_bbox(st_buffer(st_union(tt), 0.01))

p4 <- ggplot() +
  geom_sf(data = municip, aes(colour = "Surveyed Municipalities"), fill = NA, linewidth = 0.7) +
  geom_sf(data = lines, aes(colour = "Transmission Grid"), linewidth = 0.3) +
  geom_sf(data = tt, aes(fill = type), colour = "grey20", linewidth = 0.3) +
  geom_sf_text(data = tt, aes(label = n), size = 2.8) +
  { if (!is.null(mhp)) geom_sf(data = mhp, aes(colour = "Hydropower Plant"), size = 1.2) } +
  geom_sf(data = subst, aes(colour = "Grid Substation"), size = 1.8) +
  geom_sf_text(data = municip %>% filter(municip_la == "Chure"), aes(label = municip_la), size = 3.2) +
  scale_fill_manual("H3 Hexagonal Indices", values = c(Testing = "#c7e94b", Training = "#33a9c6")) +
  scale_colour_manual(NULL, values = layer_keys) +
  coord_sf(xlim = bb4[c("xmin", "xmax")], ylim = bb4[c("ymin", "ymax")], expand = FALSE) +
  labs(x = NULL, y = NULL) +
  theme_bw()

ggsave(here("Manuscript", "Figures", "fig4_train_test_example_updated.png"), p4, width = 9, height = 6.4, dpi = 200)
