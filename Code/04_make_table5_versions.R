# Step 4: Table 5 in three versions. Table 5 reports Bithadchir as 20,923 clustered
# people (95%); Code/03_cluster_settlements.R gives 22,912 (104%). Clustered population is
# summed over convex hulls that are not clipped to the municipal boundary. This also
# recomputes the clustered population after clipping each hull to its municipality,
# with the same raster and zonal statistic as Step 3. Municipality totals only.
# Reads: Data/raw/Admin/municipboundaries.shp, Data/raw/HRSL/hrsl_cropmask.tif,
#        Data/processed/clusters.gpkg (Step 3).
# Writes to Manuscript/Tables/:
#   table5_clustered_population_as_published.tex   the printed values (typed from the
#                                     article; 20,923 for Bithadchir matches no archived file)
#   table5_clustered_population_updated.tex        the archived code's output (hulls not
#                                     clipped): the correction the author adopted
#   table5_clustered_population_clipped_method_note.tex  hulls clipped to the municipality:
#                                     a check for the method note, not the author's method
suppressPackageStartupMessages({library(sf); library(dplyr); library(here)})
source(here("Code", "helper_zonal_stats.R"))
municip <- st_read(here("Data", "raw", "Admin", "municipboundaries.shp"), quiet = TRUE) %>%
  dplyr::select(label = municip_la, geometry) %>%
  filter(label %in% c("Dogadaker", "Kedarseu", "Bithadchir", "Badimalika", "Baddikedar", "Chure"))
hrsl <- raster::raster(here("Data", "raw", "HRSL", "hrsl_cropmask.tif")) %>% raster::crop(municip) %>% raster::mask(municip)
hrsl <- raster::projectRaster(hrsl, crs = "+proj=utm +zone=44 +datum=WGS84 +units=m +no_defs")
municip <- st_transform(municip, 32644)
cl <- st_read(here("Data", "processed", "clusters.gpkg"), quiet = TRUE)
total <- setNames(round(zonal.stats(municip, hrsl, stats = "sum")[, 1]), municip$label)
unclipped <- tapply(cl$hrslpop, cl$label, sum)
clip <- suppressWarnings(st_intersection(cl %>% dplyr::select(label), municip %>% rename(m = label))) %>% filter(label == m)
clip <- clip[as.numeric(st_area(clip)) > 0, ]
clip <- st_collection_extract(clip, "POLYGON", warn = FALSE)
clip$pop <- zonal.stats(clip, hrsl, stats = "sum")[, 1]
clipped <- round(tapply(clip$pop, clip$label, sum))
u <- st_union(cl %>% group_by(label) %>% summarise())
dissolved <- cl %>% group_by(label) %>% summarise() %>% st_intersection(municip %>% rename(m = label)) %>% filter(label == m)
dissolved$pop <- round(zonal.stats(dissolved, hrsl, stats = "sum")[, 1])
out <- data.frame(total = total[names(unclipped)], unclipped = as.numeric(unclipped),
                  clipped = as.numeric(clipped[names(unclipped)]),
                  dissolved_clipped = dissolved$pop[match(names(unclipped), dissolved$label)])
out$pct_unclipped <- round(out$unclipped / out$total, 2); out$pct_dissolved <- round(out$dissolved_clipped / out$total, 2)
print(out)

# Write Table 5 three ways (see header).
fmt <- function(clustered) data.frame(
  "Municipality" = rownames(out), "HRSL Population" = out$total,
  "Clustered Population" = clustered,
  "Percentage Clustered" = scales::percent(round(clustered / out$total, 2), accuracy = 1),
  check.names = FALSE)
printed <- c(Baddikedar = 18991, Badimalika = 23417, Bithadchir = 20923, Chure = 29778,
             Dogadaker = 30412, Kedarseu = 27082)  # Table 5 of the article
tabs <- list(as_published = printed[rownames(out)], updated = out$unclipped,
             clipped_method_note = out$clipped)
for (n in names(tabs)) stargazer::stargazer(fmt(as.numeric(tabs[[n]])), summary = FALSE,
  rownames = FALSE, float = FALSE, out = here("Manuscript", "Tables", paste0("table5_clustered_population_", n, ".tex")))
