# Step 5: boosted regression tree models of grid and minigrid use, their validation,
# and predicted access per settlement cluster. Run with R's pre-3.6 sampler
# (RNGkind(sample.kind = "Rounding"), set by run_all.R) to reproduce the split.
# Reads: Data/processed/analysisdataset.rds, clusters.gpkg; Data/raw/gis/h3.shp,
#        mhp_locations.shp (restricted), Grid/substations.shp, Admin/municipboundaries.shp.
# Writes: Manuscript/Tables/table4_*, table6_*, table7_*.tex; Manuscript/Figures/fig10_*,
#         fig11_*, figA2a_* to figA2d_*.png; Data/processed/traintestexample.gpkg,
#         clusters_elecpred.gpkg (restricted, not in git).
# Paper: Tables 4, 6 and 7, Figs. 10 and 11, SI Fig. A2.

# Load necessary packages and custom functions ---------------------------------

# install.packages("pacman")
library(pacman)

# remotes::install_github("obrl-soil/h3jsr")

p_load(dplyr, here, h3jsr, mapview, caret, ROCit, stargazer, forcats, ggplot2, 
       sjlabelled, stringr, readxl, tidyr, sf, ggnewscale, patchwork)

source(here("Code", "helper_functions.R"))

# Load data --------------------------------------------------------------------

model_df <- readRDS(here("Data", "processed", "analysisdataset.rds")) %>% 
  filter(municiplabel %in% c("Dogadaker", "Kedarseu", "Bithadchir", 
                             "Badimalika", "Baddikedar", "Chure")) %>% 
  mutate(usegrid = factor(ifelse(usegrid == 1, "Grid", "NoGrid")),
         usemg = factor(ifelse(usemg == 1, "MG", "NoMG"))
  )

points <- model_df %>%
  select(gen_10_uuid, gen_2_longitude, gen_3_latitude) %>%
  na.omit() %>%
  sf::st_as_sf(coords = c("gen_2_longitude", "gen_3_latitude"), crs = 4326)

points <- points %>%
  mutate(h3 = point_to_h3(points, res = 7)) %>%
  tbl_df() %>%
  transmute(gen_10_uuid = as.character(gen_10_uuid),
            h3id = as.character(h3))

model_df <- right_join(model_df, points, by = "gen_10_uuid")

municip_df <- sf::st_read(here("Data","raw", "gis","Admin","municipboundaries.shp")) %>% 
  filter(municip_la %in% c("Dogadaker", "Kedarseu", "Bithadchir", 
                           "Badimalika", "Baddikedar", "Chure")) %>% 
  st_transform(32644)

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

# Read in H3 Gridded Data ------------------------------------------------------

h3_df <- sf::st_read(here("Data", "raw", "gis", "h3.shp")) %>% 
  st_transform(crs = "EPSG:32644")

# Read in hydropower plant data ------------------------------------------------

mhp <- sf::st_read(here("Data", "raw", "gis", "mhp_locations.shp")) %>% 
  st_transform(crs = 32644) %>%
  mutate(dist = as.numeric(power) * 100) %>% 
  filter(!is.na(dist)) %>% 
  mutate(id = row_number())

mhp_buff <- mhp %>% 
  st_buffer(dist = .$dist) %>% 
  st_join(h3_df)

# Calculate weighted hydropower value for each h3 hexagon ----------------------

# function for calculating the mhp factor for each h3id point
mhp_factor <- function (h3id_input) {
  
  mhp_buff_filter <- mhp_buff %>% filter(h3id == h3id_input)
  
  mhp_buff_filter$mhp_dist = as.numeric(st_distance(mhp %>% filter(id %in% mhp_buff_filter$id), h3_df %>% filter(h3id == h3id_input)))
  
  mhp_buff_filter$mhpfactor = mhp_buff_filter$power / (mhp_buff_filter$mhp_dist / 1000 + 1)
  
  return(sum(mhp_buff_filter$mhpfactor))
}

# This takes 30 seconds to run
h3_df <- h3_df %>% 
  rowwise() %>% 
  mutate(mhp_factor = mhp_factor(h3id))

h3_df <- st_sf(h3_df)

# Load in substation data ------------------------------------------------------

subst <- st_read(here::here("Data", "raw", "gis", "Grid", "substations.shp")) %>% 
  st_transform(crs = 32644)

nearest_subst = st_nearest_feature(h3_df,subst)

h3_df$subs_dist = as.numeric(st_distance(h3_df, subst[nearest_subst,], by_element = T))

# Calculate means of all H3 hexagons' neighbours sharing an edge ---------------

h3_df_neighbours <- data.frame(matrix(ncol = 9, nrow = 0))
names(h3_df_neighbours) <- c("acc_mean_neighboursmean",
                             "subs_dist_neighboursmean",
                             "mhp_factor_neighboursmean", "nl_mean_neighboursmean",
                             "pop_sum_neighboursmean","h3id")

for (i in h3_df$h3id) {
  
h3_df_filter <- h3_df %>% tbl_df() %>% filter(h3id %in% get_kring(i)[[1]]) %>% 
  summarise_at(c("acc_mean","subs_dist", "mhp_factor", "nl_mean","pop_sum"),
               list(neighboursmean = ~mean(.)))

h3_df_filter$h3id <- i

h3_df_neighbours <- rbind(h3_df_neighbours, h3_df_filter)

}

h3_df <- left_join(h3_df, h3_df_neighbours, by = "h3id")

model_df <- left_join(model_df, h3_df)

# Define covariates and response variables -------------------------------------

srv <- c("usegrid", "usemg")

municip_covars <- c("acc_mean","pop_sum","subs_dist", "mhp_factor", "nl_mean", 
                    "acc_mean_neighboursmean", 
                    "subs_dist_neighboursmean",
                    "mhp_factor_neighboursmean", "nl_mean_neighboursmean",
                    "pop_sum_neighboursmean")

# Modelling using BRT ----------------------------------------------------------

# Set Seed
set.seed(100)

# Create training and testing dataframes

inTraining <- model_df %>% distinct(municiplabel, h3id) %>%
  group_by(municiplabel) %>%
  sample_frac(0.6, replace = F) %>% pull(h3id)

hhtraining <- model_df %>% filter(h3id %in% inTraining) %>% 
  select(gen_10_uuid, municiplabel, h3id, srv,
         municip_covars, pop_sum) %>% 
  na.omit()

trainsum <- hhtraining %>%
  group_by(municiplabel, h3id) %>% 
  count() %>% 
  group_by(municiplabel) %>% 
  summarise("Training Hex" = n(), "Training Obs" = sum(n))

hhtesting  <- model_df %>% filter(!(h3id %in% inTraining)) %>%  
  select(gen_10_uuid, municiplabel, h3id, srv,
         municip_covars, pop_sum) %>% 
  na.omit()

testsum <- hhtesting %>%
  group_by(municiplabel, h3id) %>% 
  count() %>% 
  group_by(municiplabel) %>% 
  summarise("Testing Hex" = n(), "Testing Obs" = sum(n))

traintestsum <- merge(trainsum, testsum, by = c("municiplabel")) %>% 
  mutate(municiplabel = as.character(municiplabel)) %>% 
  rename(Municipality = municiplabel)

stargazer(traintestsum, summary = F, rownames = F, float = F,
          out = here("Manuscript", "Tables", "table4_train_test_summary.tex"))

# Example training and test hexagons for paper ---------------------------------

hhtraining_ex <- hhtraining %>% filter(municiplabel %in% "Chure") %>% 
  group_by(h3id) %>% 
  count() %>% 
  mutate(type = "Training")
hhtraining_ex_sf <- h3_df %>% 
  filter(h3id %in% hhtraining_ex$h3id) %>% 
  select(h3id, geometry) %>% 
  left_join(hhtraining_ex)

hhtesting_ex <- hhtesting %>% filter(municiplabel == "Chure") %>% 
  group_by(h3id) %>% 
  count() %>% 
  mutate(type = "Testing")
hhtesting_ex_sf <- h3_df %>% 
  filter(h3id %in% hhtesting_ex$h3id) %>% 
  select(h3id, geometry) %>% 
  left_join(hhtesting_ex)

hhtraintestex_sf <- rbind(hhtraining_ex_sf, hhtesting_ex_sf)

sf::write_sf(hhtraintestex_sf %>% sf::st_sf(), here("Data", "processed", "traintestexample.gpkg"))

# Modelling energy service ownership -------------------------------------------

gbmlist <- list()
gbmauctable <- data.frame(matrix(nrow = 0, ncol = 5))
colnames(gbmauctable) <- c("srv", "aucvalue", "ciauclower", "ciaucupper", "kscutoff")

fitControl <- trainControl(method = "repeatedcv",
                           number = 10,
                           repeats = 10,
                           ## Estimate class probabilities
                           classProbs = TRUE,
                           ## Evaluate performance using 
                           ## the following function
                           summaryFunction = twoClassSummary)

for (i in srv) {
  set.seed(50)
  gbm <- caret::train(as.formula(paste0(i," ~ ",
                                 paste(municip_covars, collapse = " + "))), 
               method = "gbm", data = hhtraining, verbose = FALSE,
              trControl = fitControl, metric = "ROC")
  
  gbmlist[[paste0("gbm",i)]] <- gbm
  
  hhtesting[paste0("pred_",i)] <- predict(gbm, hhtesting, type = "prob")[,1]
  
  auc <- rocit(hhtesting[[paste0("pred_",i)]],  hhtesting[[i]], method = "binormal")
  ciAUC <- ciAUC(auc)
  ciROC <- ciROC(auc)
  
  png(height=600, width=600, pointsize = 15, 
      file= here("Manuscript", "Figures",
                 c(usegrid = "figA2a_roc_grid.png", usemg = "figA2c_roc_minigrid.png")[[i]]))
  plot(ciROC)
  dev.off()
  
  png(height=600, width=600, pointsize = 15, 
      file= here("Manuscript", "Figures",
                 c(usegrid = "figA2b_ks_grid.png", usemg = "figA2d_ks_minigrid.png")[[i]]))
  ksplot <- ksplot(auc)
  dev.off()
  
  auc <- data.frame(srv = i,
                    aucvalue = as.numeric(auc$AUC),
                    ciauclower = as.numeric(ciAUC$lower),
                    ciaucupper = as.numeric(ciAUC$upper),
                    ksstat = as.numeric(ksplot$`KS stat`),
                    kscutoff = as.numeric(ksplot$`KS Cutoff`))
  
  gbmauctable <- rbind(gbmauctable, auc)
  
  rm(gbm, auc)
  
}

gbmauctable_out <- gbmauctable %>% 
  mutate(srv = case_when(
    srv == "usegrid" ~ "Grid",
    srv == "usemg" ~ "Minigrid")
  ) %>% 
  transmute("Model" = srv, 
         "AUC Value" = round(aucvalue,3),
         "Lower AUC" = round(ciauclower,3),
         "Upper AUC" = round(ciaucupper,3),
         "KS Stat" = round(ksstat,3),
         "KS Cutoff" = round(kscutoff,3))

stargazer(gbmauctable_out, 
          summary = F,
          rownames = F,
          float = F,
          out = here("Manuscript", "Tables", "table6_brt_validation.tex"),
          title = "BRT Performance Indicators")

# Full model application -------------------------------------------------------

# Modelling energy service ownership -------------------------------------------

predict_sf <- h3_df

gbmlist <- list()

model_df <- model_df %>% select(municiplabel, pop_sum, usegrid, usemg, municip_covars) %>% 
  na.omit()

for (i in srv) {
  gbm <- caret::train(as.formula(paste0(i," ~ ",
                                        paste(municip_covars, collapse = " + "))), 
                      method = "gbm", data = model_df, verbose = FALSE,
                      trControl = fitControl, metric = "ROC")
  
  gbmlist[[paste0("gbm",i)]] <- gbm
  
  predict_sf[paste0("pred_",i)] <- predict(gbm, predict_sf, type = "prob")[,1]
}

# Plot relative influence plots ------------------------------------------------

relinfdf <- data.frame(matrix(nrow = 0, ncol = 3))
colnames(relinfdf) <- c("model", "var", "rel.inf")

for (i in gbmlist) {
  a <- summary(i, plotit = F, n.trees = 500)
  data <- data.frame(model = as.character(i[["terms"]][[2]]),
                     var = a$var,
                     rel.inf = a$rel.inf)
  relinfdf <- rbind(relinfdf, data)
}

relinfdf %>% 
  mutate(
    model = case_when(
      model == "usegrid" ~ "Grid",
      model == "usemg" ~ "Minigrid"),
    var = case_when(
      var == "acc_mean" ~ "Time to City",
      var == "acc_mean_neighboursmean" ~ "Time to City (Neighbours)",
      var == "subs_dist" ~ "Substation Distance",
      var == "subs_dist_neighboursmean" ~ "Substation Distance (Neighbours)",
      var == "mhp_factor" ~ "Hydropower Factor",
      var == "mhp_factor_neighboursmean" ~ "Hydropower Factor (Neighbours)",
      var == "pop_sum" ~ "Population",
      var == "pop_sum_neighboursmean" ~ "Population (Neighbours)",
      var == "nl_mean" ~ "Nightlights",
      var == "nl_mean_neighboursmean" ~ "Nightlights (Neighbours)"
    ),
    var = fct_reorder(factor(var), rel.inf, .desc = F)
  ) %>% 
  ggplot(aes(var, rel.inf)) +
  geom_col() +
  facet_wrap(~model, ncol = 4) +
  coord_flip() +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1),
        axis.ticks.x = element_blank()) +
  labs(y = "Relative Influence", 
       x = NULL)

ggsave(here("Manuscript", "Figures", "fig10_relative_influence.png"),
       device = "png", width = 6, height = 6*0.618, units = "in")

# Classify hexagons as grid or minigrid based on KS cutoff stat
predict_sf <- predict_sf %>% 
  rename("Grid" = "pred_usegrid",
         "Minigrid" = "pred_usemg") %>% 
  mutate(Grid = ifelse(Grid >= gbmauctable[gbmauctable$srv == "usegrid",]$kscutoff,Grid,0),
         Minigrid = ifelse(Minigrid >= gbmauctable[gbmauctable$srv == "usemg",]$kscutoff,Minigrid,0)
  )

predict_sf <- predict_sf %>% st_sf()

# Load in population clusters --------------------------------------------------

clusters <- st_read(here("Data", "processed", "clusters.gpkg")) %>% 
  st_transform(crs = 32644)

# Extract household grid / mg connection likelihoods from H3  dataset ----------

grid_prop <- sf::st_interpolate_aw(predict_sf["Grid"], clusters, extensive = FALSE)

mg_prop <- sf::st_interpolate_aw(predict_sf["Minigrid"], clusters, extensive = FALSE)

# Filter clusters to remove two small clusters that fell outside h3 hexagon prediction shapefile
clusters <- clusters %>% filter(geom %in% grid_prop$geometry)

# Add grid and minigrd probabilities to clusters
clusters$Grid <- grid_prop$Grid
clusters$Minigrid <- mg_prop$Minigrid

clusters <- clusters %>% 
  mutate(Grid = ifelse(Grid >= gbmauctable[gbmauctable$srv == "usegrid",]$kscutoff,Grid,0),
         Minigrid = ifelse(Minigrid >= gbmauctable[gbmauctable$srv == "usemg",]$kscutoff,Minigrid,0)
  )

clusters <- clusters %>% 
  mutate(grid_pop = Grid * hrslpop,
         mg_pop = Minigrid * hrslpop)

# Cross check against survey prediction ----------------------------------------

municip_access_prediction <- clusters %>% 
  group_by(label) %>% 
  summarise(
    prop_usegrid = sum(grid_pop, na.rm = TRUE) / sum(hrslpop),  # na.rm: an empty cluster can get NA
    prop_usemg = sum(mg_pop, na.rm = TRUE) / sum(hrslpop),
    hrslpop = sum(hrslpop)
  ) %>% 
  mutate_if(is.numeric, ~round(.,2)) %>% 
  left_join(model_df %>% 
              rename(label = municiplabel) %>% 
              group_by(label) %>% 
              summarise("srv_grid" = mean(usegrid == "Grid"),
                        "srv_mg" = mean(usemg == "MG")) %>% 
              mutate_if(is.numeric, ~round(.,2))) %>% 
  transmute(Municipality = as.character(label),
            "Modelled Grid" = prop_usegrid,
            "Modelled MG" = prop_usemg,
            "Surveyed Grid" = srv_grid,
            "Surveyed MG" = srv_mg) %>% 
  mutate_if(is.numeric, ~scales::percent(., accuracy = 1)) %>% 
  tbl_df() %>% 
  select(-geom)

stargazer(municip_access_prediction, summary = F, rownames = F, float = F,
          out = here("Manuscript", "Tables", "table7_municipal_access_prediction.tex"))

# Map current electrification likelihoods --------------------------------------

for (i in municip_df$municip_la) {
  assign(paste0("unelec_map_",i),
         ggplot() +
           geom_sf(data = municip_df %>% filter(municip_la == i), fill = "white") +
           geom_sf(data = clusters %>% filter(label == i, Minigrid == 0 & Grid > 0), aes(fill = Grid), colour = "red") +
           scale_fill_viridis_c("Grid", option = "magma",
                                limits = c(0,1), breaks = seq(0,1,0.25)) +
           new_scale_fill() +
           geom_sf(data = clusters %>% filter(label == i, Grid == 0 & Minigrid > 0), aes(fill = Minigrid), colour = "blue") +
           scale_fill_viridis_c("MG", 
                                limits = c(0,1), breaks = seq(0,1,0.25)) +
           new_scale_fill() +
           geom_sf(data = clusters %>% filter(label == i, Grid == 0, Minigrid == 0), fill = "black", colour = NA) +
           geom_sf(data = subst, colour = "red") +
           geom_sf(data = mhp, colour = "blue") +
           coord_sf(xlim = c(st_bbox(st_buffer(municip_df,0.01) %>% filter(municip_la == i))$xmin, 
                             st_bbox(st_buffer(municip_df,0.01) %>% filter(municip_la == i))$xmax), 
                    ylim = c(st_bbox(st_buffer(municip_df,0.01) %>% filter(municip_la == i))$ymin, 
                             st_bbox(st_buffer(municip_df,0.01) %>% filter(municip_la == i))$ymax),
                    expand = FALSE) +
           labs(subtitle = i) +
           theme_bw() +
           theme(strip.background = element_rect(fill = NA, color = "black"),
                 plot.caption = element_text(hjust = 1),
                 axis.ticks.x = element_blank(),
                 axis.text.x = element_text(angle = 45, hjust = 1)))
  
}

unelec_map_Chure + unelec_map_Dogadaker + unelec_map_Baddikedar + 
  unelec_map_Bithadchir + unelec_map_Kedarseu + unelec_map_Badimalika + 
  plot_layout(guides = "collect") & theme(legend.position = "right")

ggsave(here("Manuscript","Figures","fig11_predicted_access_map.png"),
       device = "png", width = 12, height = 8, units = "in")

sf::st_write(clusters, here::here("Data", "processed", "clusters_elecpred.gpkg"), delete_layer = T)
