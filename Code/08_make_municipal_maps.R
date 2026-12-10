# Step 8: maps of surveyed households and hexagon covariates.
# Reads: Data/processed/analysisdataset.rds, h3_covariates.gpkg (Step 7);
#        Data/raw/gis/h3_uuid.xlsx (restricted), h3.shp, h3id_municiplabel.shp,
#        Admin/municipboundaries.shp, codebook.xlsx, choices.xlsx.
# Writes: Manuscript/Figures/fig3_households_surveyed.png, figA1_covariates_1.png to _5.png;
#         two tables not in the paper go to Data/processed/unused/.
# Paper: Fig. 3, SI Fig. A1.

# Load necessary packages and custom functions ---------------------------------

# install.packages("pacman")
library(pacman)

p_load(dplyr, ggplot2, tmap)

source(here("Code", "helper_functions.R"))

# Load data --------------------------------------------------------------------

model_df <- readRDS(here("Data", "processed", "analysisdataset.rds")) %>% 
  filter(municiplabel %in% c("Dogadaker", "Kedarseu", "Bithadchir", 
                             "Badimalika", "Baddikedar", "Chure"))

h3_index <- readxl::read_xlsx(here("Data", "raw", "gis", "h3_uuid.xlsx"))

h3_df <- sf::read_sf(here("Data", "raw", "gis", "h3.shp")) %>% 
  tbl_df() %>% select(-geometry)

municip_df <- sf::st_read(here("Data","raw", "gis","Admin","municipboundaries.shp")) %>% 
  tbl_df() %>% 
  select(-geometry, -lot) %>% 
  filter(municip_la %in% c("Dogadaker", "Kedarseu", "Bithadchir", 
                             "Badimalika", "Baddikedar", "Chure")) %>% 
  arrange(municip_la)

# Load codebook ----------------------------------------------------------------

codebook <- read_xlsx(here("Data", "raw", "codebook.xlsx"))
codebook$list <- codebook$type_kobo
codebook$list[startsWith(codebook$list, "select_one")] <- 
  str_replace(codebook$list[startsWith(codebook$list, "select_one")], 
              "select_one ", "")
codebook$list[startsWith(codebook$list, "select_multiple")] <- 
  str_replace(codebook$list[startsWith(codebook$list, "select_multiple")], 
              "select_multiple ", "")
choices <- read_xlsx(here("Data", "raw", "choices.xlsx"))

# Merge municipal dataset with household survey --------------------------------

municip_df$municiplabel <- fct_reorder(
  as_character(labeler(municip_df, "municip", "municiplist")),
  as.numeric(as.character(municip_df$municip)) + 30)

model_df <- left_join(model_df, municip_df, by = c("municiplabel"))

model_df <- left_join(model_df, h3_index, by = "gen_10_uuid")

model_df <- left_join(model_df, h3_df, by = "h3id")

# Descriptive Analysis ---------------------------------------------------------

# General
municip_sumstats <- municip_df %>% 
  transmute("Municipality" = as.character(municiplabel),
            "Time to city" = round(acc_mean,0),
            "Elevation" = round(dem_mean,0),
            "Nightlights" = round(nl_mean,4),
            "Population (Total)" = round(pop_sum,0))

stargazer(municip_sumstats,
          summary = F,
          rownames = F,
          float = F,
          out = here("Data", "processed", "unused", "municip_sumstats.tex"))

# Visualise spatial covariates at municipal level ------------------------------

sf_h3 <- sf::read_sf(here("Data", "processed", "h3_covariates.gpkg"))  # written by Code/07_build_hexagon_covariates.R

sf_h3 <- sf_h3 %>% 
  tbl_df() %>% 
  left_join(sf::st_read(here("Data", "raw", "gis", "h3id_municiplabel.shp")) %>% 
              tbl_df() %>% 
              transmute(h3id = as.character(h3id), municip = municip))

sf_h3$municiplabel <- fct_reorder(
  as_character(labeler(sf_h3, "municip", "municiplist")),
  as.numeric(as.character(sf_h3$municip)) + 30)

sf_h3 <- sf_h3 %>% 
  filter(municiplabel %in% unique(model_df$municiplabel))

sf_h3_out <- sf_h3 %>% 
  mutate(subs_dist = subs_dist / 1000) %>% 
  group_by(municiplabel) %>% 
  summarise_if(is.numeric, ~paste0(signif(mean(.),2), " (", signif(sd(.),2), ")")) %>% 
  transmute(
    Municipality = as.character(municiplabel),
    "Time to city (min)" = acc_mean,
    "Total Population" = pop_sum,
    "Nightlights" = nl_mean,
    "Substation distance (km)" = subs_dist,
    "Hydropower factor" = mhp_factor,
  )

stargazer(sf_h3_out,
          summary = F,
          rownames = F,
          float = F,
          out = here("Data", "processed", "unused", "sf_h3_out.tex"))

sf_h3_gather <- sf_h3 %>%
  transmute("Log Population" = round(log(pop_sum + 1),0),
            "Time to city (mins)" = acc_mean,
            "Substation distance (km)" = subs_dist / 1000,
            "Log Hydropower factor" = log(mhp_factor),
            "Nighlights" = nl_mean,
            geometry = geom,
            municiplabel = municiplabel) %>% 
  gather(var, value, -c(municiplabel, geometry)) %>% 
  sf::st_sf()

mapnum <- 1

for (i in unique(sf_h3_gather$var)) {
  
  tmap <- sf_h3_gather %>% 
    filter(var == i) %>% 
    tm_shape() +
    tm_fill("value", title = i, palette = "seq", legend.is.portrait = F) +
    tm_facets("municiplabel", ncol = 3) +
    tm_scale_bar(position = c("RIGHT", "BOTTOM")) +
    tm_layout(
      legend.outside.position = "bottom")
  
  tmap_save(tmap, here("Manuscript", "Figures", paste0("figA1_covariates_", mapnum, ".png")), 
            height = 8, width = 4, units = "in")
  
  mapnum <- mapnum + 1
  
}

# Display location of spatial data colleciton ----------------------------------

surveycounts <- model_df %>%
  group_by(municiplabel, h3id) %>% 
  summarise(n = n()) %>% 
  mutate(n = case_when(
    n > 80 ~ "> 80",
    n > 70 ~ "> 70",
    n > 60 ~ "> 60",
    n > 50 ~ "> 50",
    n > 40 ~ "> 40",
    n > 30 ~ "> 30",
    n > 20 ~ "> 20",
    n > 10 ~ "> 10",
    TRUE ~ " < 10"
  )) %>% 
  right_join(sf_h3, by = c("municiplabel", "h3id")) %>% 
  st_sf()

tmap <- surveycounts %>% 
  tm_shape() +
  tm_fill("n", title = "Total Households Survyed",
          palette = "seq", legend.is.portrait = F) +
  tm_facets("municiplabel", ncol = 3) +
  tm_scale_bar(position = c("RIGHT", "BOTTOM")) +
  tm_layout(
    legend.outside.position = "bottom")

tmap_save(tmap, here("Manuscript", "Figures", "fig3_households_surveyed.png"), 
          height = 8, width = 4, units = "in")
