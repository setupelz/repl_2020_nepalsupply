# Step 0: download the public spatial inputs into Data/raw/ (not in git).
# Usage, from the repository root:  Rscript Code/00_download_inputs.R
#
# Saves each file under Data/raw/, where Code/03_cluster_settlements.R, Code/06_make_study_area_maps.R
# and Code/checks/check_spatial_inputs.R read it. None of these files is redistributed in this
# repository (see README.md, "Data", for sources and licences). Files that are already
# present are skipped. Download size about 165 MB.
#
# VIIRS night lights cannot be downloaded by script: the Earth Observation Group
# requires a free account. See README.md; Code/checks/check_spatial_inputs.R skips the
# night-lights check when the file is absent.

library(here)
options(timeout = 1200)

fetch <- function(url, dest) {
  if (file.exists(dest)) { message("present: ", dest); return(invisible(dest)) }
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  message("downloading ", url)
  utils::download.file(url, dest, mode = "wb", quiet = TRUE)
  invisible(dest)
}
check_md5 <- function(path, md5) {
  got <- unname(tools::md5sum(path))
  if (got != md5) stop(path, ": md5 ", got, ", expected ", md5, " (the source may have changed)")
}
unzip_to <- function(zip, dir, files = NULL) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  utils::unzip(zip, files = files, exdir = dir, junkpaths = TRUE)
}
tmp <- file.path(tempdir(), "nepalsupply_dl"); dir.create(tmp, showWarnings = FALSE)

# 1. HRSL Nepal, 2018-10-01 (Facebook Connectivity Lab and CIESIN), Humanitarian Data
#    Exchange, CC BY 4.0. Identical (md5) to the file used in 2019.
hrsl <- here("Data", "raw", "HRSL", "population_npl_2018-10-01.tif")
if (!file.exists(hrsl)) {
  z <- fetch(paste0("https://data.humdata.org/dataset/f8d1b3cf-fd3e-4be1-aadb-025466650b4a/",
                    "resource/96f5afac-b88a-41ab-a388-f0e5bd924f89/download/",
                    "population_npl_2018-10-01_geotiff.zip"),
             file.path(tmp, "hrsl.zip"))
  unzip_to(z, dirname(hrsl), "population_npl_2018-10-01.tif")
}
check_md5(hrsl, "a37ca1001cf31e705d2c87d67299047a")

# HRSL cropped and masked to the 15 surveyed municipalities: the commented block at
# the top of Code/03_cluster_settlements.R, run before its filter to the six study
# municipalities (the 2020 file covers all 15; same values, checked in
# Code/checks/check_spatial_inputs.R).
cropmask <- here("Data", "raw", "HRSL", "hrsl_cropmask.tif")
if (!file.exists(cropmask)) {
  municip <- sf::st_read(here("Data", "raw", "Admin", "municipboundaries.shp"), quiet = TRUE)
  r <- raster::raster(hrsl)
  r <- raster::crop(r, municip)
  r <- raster::mask(r, municip)
  raster::writeRaster(r, cropmask)
}

# 2. GADM 3.6, Nepal (gadm.org). Free for non-commercial use, no redistribution.
#    Used to mask the travel-time raster and for the Fig. 2 map.
gadm <- here("Data", "raw", "gis", "Admin", "gadm36_NPL_shp.zip")
fetch("https://geodata.ucdavis.edu/gadm/gadm3.6/shp/gadm36_NPL_shp.zip", gadm)
check_md5(gadm, "faa29c6258a7fbf2b4c9b984353a1699")
if (!file.exists(here("Data", "raw", "gis", "Admin", "gadm36_NPL_3.shp"))) unzip_to(gadm, here("Data", "raw", "gis", "Admin"))

# 3. Travel time to cities 2015 (Weiss et al. 2018, Nature 553, 333-336), Malaria
#    Atlas Project, through its WCS, cropped to Nepal's extent and masked to GADM
#    level 0. Matches the 2019 file cell for cell (checked in Code/checks/check_spatial_inputs.R).
acc <- here("Data", "raw", "gis", "Accessibility", "acc_2015_nepal.tif")
if (!file.exists(acc)) {
  raw <- fetch(paste0("https://data.malariaatlas.org/geoserver/Accessibility/ows?service=WCS",
                      "&version=2.0.1&request=GetCoverage",
                      "&coverageId=Accessibility__201501_Global_Travel_Time_to_Cities",
                      "&subset=Lat(26.34997,30.44996)&subset=Long(80.05823,88.19989)",
                      "&format=image/geotiff"),
               file.path(tmp, "acc_raw.tif"))
  a <- raster::raster(raw)
  raster::extent(a) <- raster::extent(80.05822931, 88.19989272, 26.34996546, 30.44996382)  # 2019 file's grid
  n0 <- sf::st_read(here("Data", "raw", "gis", "Admin", "gadm36_NPL_0.shp"), quiet = TRUE)
  a <- raster::mask(a, methods::as(n0, "Spatial"))
  dir.create(dirname(acc), showWarnings = FALSE)
  raster::writeRaster(a, acc)
}

# 4. SRTM 90 m v4.1 (Jarvis et al. 2008, CGIAR-CSI), tiles 53_06, 53_07, 54_06,
#    54_07, mosaicked. Free for non-commercial use; no redistribution.
dem <- here("Data", "raw", "gis", "Elevation", "elevation_mosaic.tif")
if (!file.exists(dem)) {
  tiles <- c("53_06", "53_07", "54_06", "54_07")
  md5 <- c("9e327ff0b854c13443653494bcaab667", "d3c8c7022d59e30cd81206a89d1008ef",
           "0804643a461d51e69c2733a80855950b", "ddffbea5b7bdc3f79810eccb678e526c")
  tifs <- character()
  for (k in seq_along(tiles)) {
    z <- fetch(sprintf("https://srtm.csi.cgiar.org/wp-content/uploads/files/srtm_5x5/TIFF/srtm_%s.zip", tiles[k]),
               file.path(tmp, sprintf("srtm_%s.zip", tiles[k])))
    check_md5(z, md5[k])
    unzip_to(z, tmp, sprintf("srtm_%s.tif", tiles[k]))
    tifs[k] <- file.path(tmp, sprintf("srtm_%s.tif", tiles[k]))
  }
  dir.create(dirname(dem), showWarnings = FALSE)
  raster::writeRaster(do.call(raster::merge, lapply(tifs, raster::raster)), dem)
}

# 5. World Bank, Nepal electricity transmission network 2013 (nep40402), energydata.info,
#    CC BY 4.0. Data/raw/gis/Grid/substations.shp holds the same 65 points, reprojected
#    to UTM 45N; the lines are drawn in Figs. 2 and 4.
wb <- here("Data", "raw", "gis", "WorldBank")
z <- fetch("https://datacatalogfiles.worldbank.org/ddh-published/0039038/1/DR0048429/nep40402substations.zip",
           file.path(wb, "nep40402substations.zip"))
check_md5(z, "42128677c5451360c872353d5eb4305a")
z2 <- fetch("https://datacatalogfiles.worldbank.org/ddh-published/0039038/1/DR0048425/nep40402grid.zip",
            file.path(wb, "nep40402grid.zip"))
check_md5(z2, "87463e4bc47282ab5cedce6068ef41e1")
unzip_to(z, wb); unzip_to(z2, wb)

nl <- list.files(here("Data", "raw", "gis", "Nightlights"), "\\.tif$", full.names = TRUE)
if (!length(nl)) message("Night lights not present (manual download, see README.md).")
message("done")
