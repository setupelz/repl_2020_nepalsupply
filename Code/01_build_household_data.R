# Step 1: build the household analysis data from the survey.
# Reads: Data/raw/full_dataset.xlsx (restricted, see README), Data/raw/codebook.xlsx,
#        choices.xlsx, loadmodelapp.xlsx.
# Writes: Data/processed/analysisdataset.rds (restricted, not in git).
# Paper: the analysis data behind every survey-based table and figure.

# Load necessary packages and custom functions ---------------------------------

# install.packages("pacman")
library(pacman)

p_load(dplyr, tidyr, stringr, forcats, ggplot2, ggrepel,
       readxl, hablar, here, splitstackshape, sjlabelled, cowplot, lmtest, 
       caret, naniar, margins, rstanarm, broom, stargazer, gbm, loo, projpred,
       tidybayes, modelr, clubSandwich, naniar)

source(here("Code", "helper_functions.R"))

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

# Load data --------------------------------------------------------------------

prov17 <- read_xlsx(here("Data", "raw", "full_dataset.xlsx"), col_types = "text")

# Appliance wattages -----------------------------------------------------------

applwatts <- readxl::read_xlsx(here("Data", "raw", "loadmodelapp.xlsx"),
                               sheet = "inputs") %>% 
  select(app, power, srv)

# Set 95 / 99 to NA ------------------------------------------------------------

prov17[prov17 == 99] <- NA
prov17[prov17 == 95] <- NA

# Assign correct types to each variable ----------------------------------------

# Pull out variables names and types as per codebook
logvars <- codebook %>%
  filter(type == "logical") %>%
  select(name) %>%
  pull()
mulvars <- codebook %>%
  filter(type == "select_multiple") %>%
  select(name) %>%
  pull()
sinvars <- codebook %>%
  filter(type == "select_one") %>%
  select(name) %>%
  pull()
intvars <- codebook %>%
  filter(type == "integer") %>%
  select(name) %>%
  pull()
decvars <- codebook %>%
  filter(type == "decimal") %>%
  select(name) %>%
  pull()
charvars <- codebook %>%
  filter(type == "character") %>%
  select(name) %>%
  pull()

prov17 <- convert(prov17,int(logvars),chr(mulvars),fct(sinvars),int(intvars),
                  dbl(decvars), chr(charvars))

# Create missing variables -----------------------------------------------------

# Gender of respondant is female

prov17 <- prov17 %>% 
  mutate(resp_female = as.numeric(se1_4_gender == 1),
         ghead_female = as.numeric(se1_1_ghead == 1))

# Unique cluster ID

prov17 <- prov17 %>% 
  mutate(cluster = paste0(gen_6_municip,"_",gen_7_clustid))

# Years since electrification

prov17 <- prov17 %>% 
  group_by(gen_10_uuid) %>% 
  mutate(yearselec = pmax(el1_2.2_nrgridyr, 
                          el1_3.2_nryrmg, 
                          el1_4.1_nryrshs,
                          el1_5.0_nryrpico,
                          na.rm = T)) %>% 
  ungroup() %>% 
  mutate(yearselec = rm.outlier(.,"yearselec"))

# Piped water

prov17 <- prov17 %>%
  mutate(pipedwater = as.numeric(se3_8_watersrc == 1))

# Flush toiliet

prov17 <- prov17 %>%
  mutate(flushtoilet = as.numeric(se3_12_factoilet %in% c(2,3)))

# Use grid, mg, shs

prov17 <- prov17 %>% 
  mutate(usegrid = as.numeric(el1_1.1_elsrcpri %in% c(6)),
         usemg = as.numeric(el1_1.1_elsrcpri %in% c(5)),
         useshs = as.numeric(el1_1.1_elsrcpri %in% c(3)),
         usenone = ifelse(usegrid == 0 & usemg == 0 & useshs == 0,1,0))

# Numeric education variable

prov17 <- prov17 %>% 
  mutate(educ_num = case_when(
    se1_6_educ == 1 ~ 0,
    se1_6_educ == 2 ~ 1,
    se1_6_educ == 3 ~ 2,
    se1_6_educ == 4 ~ 3
  ))

# Time spent collecting wood per month

prov17 <- prov17 %>% 
  mutate(
    woodfreqmonth = case_when(
      co1_3.6_woodfuelcolfreq == 0 ~ 0,
      co1_3.6_woodfuelcolfreq == 1 ~ 30,
      co1_3.6_woodfuelcolfreq == 2 ~ 4,
      co1_3.6_woodfuelcolfreq == 3 ~ 2,
      co1_3.6_woodfuelcolfreq == 4 ~ 1,
      co1_3.6_woodfuelcolfreq == 5 ~ 0.5,
      co1_3.6_woodfuelcolfreq == 6 ~ 0.3,
      co1_3.6_woodfuelcolfreq == 7 ~ 0.15,
      co1_3.6_woodfuelcolfreq == 8 ~ 0.08),
    woodtimemth = round(woodfreqmonth * co1_3.10_woodfuelcolnum * co1_3.12_woodfuelcoltime / 60,0))

# Fix altitude variable for Jahada (set to mean when NA (GPS errors in the plains))

prov17 <- prov17 %>% 
  mutate(gen_4_altitude = case_when(
    gen_6_municip == 7 & (as.numeric(gen_4_altitude) < 0 | is.na(as.numeric(gen_4_altitude))) ~ as.numeric(15),
    as.numeric(gen_4_altitude) <= 0 ~ as.numeric(15),
    TRUE ~ as.numeric(gen_4_altitude)))

# Fix biogas and lpg primary stove users incorrectly stating primary fuel ------

prov17 <- prov17 %>% 
  mutate_cond(co2_1.0_cookstove == "5", co2_1.8_cookfuelsrc = "10") %>% 
  mutate_cond(co2_1.0_cookstove == "6", co2_1.8_cookfuelsrc = "11")

# Current Energy Services and Total Peak Wattage -------------------------------

prov17curapp <- concat.split.expanded(data = prov17, split.col = "se1_19_app", 
                                      sep = " ", type = "character") %>% 
  select(gen_10_uuid, se1_19_app_0:se1_19_app_95) %>% 
  mutate(se1_19_app_6 = case_when(
    se1_19_app_1 > 0 | se1_19_app_5 > 0 | 
      se1_19_app_6 > 0 | se1_19_app_7 > 0 ~ as.integer(1), 
    TRUE ~ NA_integer_))

prov17curapp <- prov17curapp %>% 
  gather(app, own, -gen_10_uuid)

prov17curapp$app <-  sub(".*_", "", prov17curapp$app)

prov17curapp$app <- labeler(prov17curapp, "app", "eapplist")

prov17curapp$app <- sjlabelled::as_label(prov17curapp$app)

prov17curapp <- left_join(prov17curapp, applwatts, by = "app")

prov17curapp <- prov17curapp %>% 
  filter(own == 1, !is.na(srv)) %>% 
  select(-c(app, own)) %>% 
  group_by(gen_10_uuid,srv) %>% 
  summarise(watt = sum(power)) %>% 
  pivot_wider(names_from = srv, values_from = watt) %>% 
  mutate_at(vars(matches("srv")), ~ifelse(is.na(.), 0, .)) %>% 
  mutate(cur_wattpeak = srv_ict + srv_light + srv_ent + srv_spch + srv_frdg +
           srv_mech + srv_thrm + srv_cook)

prov17curapp_tot <- prov17curapp %>% 
  group_by(gen_10_uuid) %>% 
  mutate_at(vars(starts_with("srv_")), ~as.numeric(. > 0)) %>% 
  transmute(srv_tot = sum(srv_ict, srv_light, srv_ent, srv_spch, 
                       srv_mech, srv_cook, srv_frdg, srv_thrm,
                       na.rm = T))

prov17 <- left_join(prov17, prov17curapp)
prov17 <- left_join(prov17, prov17curapp_tot)

# Basic Energy Services -------------------------------------------------------

prov17basapp <- prov17 %>% 
  mutate(el1_13_appbasic = str_extract(el1_13_appbasic, "(?:[^ ]+[ ]){0,5}[^ ]+"))

prov17basapp <- concat.split.expanded(data = prov17basapp, split.col = "el1_13_appbasic", 
                                      sep = " ", type = "character") %>% 
  select(gen_10_uuid, el1_13_appbasic_0:el1_13_appbasic_99) %>% 
  mutate(el1_13_appbasic_6 = case_when(
    el1_13_appbasic_1 > 0 | el1_13_appbasic_5 > 0 | 
      el1_13_appbasic_6 > 0 | el1_13_appbasic_7 > 0 ~ as.integer(1), 
    TRUE ~ NA_integer_))

prov17basapp <- prov17basapp %>% 
  gather(app, own, -gen_10_uuid)

prov17basapp$app <-  sub(".*_", "", prov17basapp$app)

prov17basapp$app <- labeler(prov17basapp, "app", "eapplist")

prov17basapp$app <- sjlabelled::as_label(prov17basapp$app)

prov17basapp <- left_join(prov17basapp, applwatts, by = "app")

prov17basapp <- prov17basapp %>% 
  filter(own == 1, !is.na(srv)) %>% 
  select(-c(app, own)) %>% 
  group_by(gen_10_uuid,srv) %>% 
  summarise(watt = sum(power)) %>% 
  pivot_wider(names_from = srv, values_from = watt) %>% 
  rename_at(vars(matches("srv")), ~paste0("bas_",.)) %>% 
  mutate_at(vars(matches("srv")), ~ifelse(is.na(.), 0, .)) %>% 
  mutate(bas_wattpeak = bas_srv_ict + bas_srv_light + bas_srv_ent + bas_srv_spch + 
           bas_srv_frdg + bas_srv_mech + bas_srv_thrm + bas_srv_cook)

prov17 <- left_join(prov17, prov17basapp)

# Next Demanded Energy Services ------------------------------------------------

prov17demapp <- concat.split.expanded(data = prov17, split.col = "el1_14_appdemand", 
                                        sep = " ", type = "character") %>% 
  select(gen_10_uuid, el1_14_appdemand_0:el1_14_appdemand_95) %>% 
  mutate_all(~ifelse(is.na(.), 0, .))

joining <- concat.split.expanded(data = prov17, split.col = "se1_19_app", 
                                 sep = " ", type = "character") %>% 
  select(gen_10_uuid, se1_19_app_0:se1_19_app_95) %>% 
  mutate_all(~ifelse(is.na(.), 0, .))

names(joining) <- names(prov17demapp)

prov17demapp <- rbind(prov17demapp, joining)

rm(joining)

prov17demapp <- prov17demapp %>%
  group_by(gen_10_uuid) %>% 
  summarise_all(~as.numeric(sum(.) > 0)) %>% 
  mutate(el1_14_appdemand_6 = case_when(
    el1_14_appdemand_1 > 0 | el1_14_appdemand_5 > 0 | 
      el1_14_appdemand_6 > 0 | el1_14_appdemand_7 > 0 ~ as.integer(1), 
    TRUE ~ NA_integer_))

prov17demapp <- prov17demapp %>% 
  gather(app, own, -gen_10_uuid)

prov17demapp$app <-  sub(".*_", "", prov17demapp$app)

prov17demapp$app <- labeler(prov17demapp, "app", "eapplist")

prov17demapp$app <- sjlabelled::as_label(prov17demapp$app)

prov17demapp <- left_join(prov17demapp, applwatts, by = "app")

prov17demapp <- prov17demapp %>% 
  filter(own == 1, !is.na(srv)) %>% 
  select(-c(app, own)) %>% 
  group_by(gen_10_uuid,srv) %>% 
  summarise(watt = sum(power)) %>% 
  pivot_wider(names_from = srv, values_from = watt) %>% 
  rename_at(vars(matches("srv")), ~paste0("dem_",.)) %>% 
  mutate_at(vars(matches("srv")), ~ifelse(is.na(.), 0, .)) %>% 
  mutate(dem_wattpeak = dem_srv_light + dem_srv_ict + dem_srv_ent + dem_srv_spch + 
           dem_srv_frdg + dem_srv_mech + dem_srv_thrm + dem_srv_cook)

prov17 <- left_join(prov17, prov17demapp)

# Set specific NA variables to 0 when NA means none or no, or if they are part - 
# of an if-then question (such as animal ownership)

prov17$usegrid[is.na(prov17$usegrid)] <- 0
prov17$co1_1.10_lpgfuelyn[is.na(prov17$co1_1.10_lpgfuelyn)] <- 0
prov17$se4_2_nrcowbuff[is.na(prov17$se4_2_nrcowbuff)] <- 0
prov17$se4_3_nrpig[is.na(prov17$se4_3_nrpig)] <- 0
prov17$se4_4_nrgoatsheep[is.na(prov17$se4_4_nrgoatsheep)] <- 0
prov17$se4_5_nrpoultry[is.na(prov17$se4_5_nrpoultry)] <- 0

# MTF Capacity and Duration Tiers ----------------------------------------------

# First we create a new dataframe that assigns the MTF variable columns filled with NA values.
data_mtf <- prov17 %>% 
  mutate(mtfcap = NA, mtfcap_value = NA_real_, mtfdur = NA, mtfdur_value = NA_real_)

#Now we will assign the MTF Attribute Variables a Tier(0-5) for each Household.

#Here we assign the MTF Capacity Attribute Variable "mtfcap" a Tier(0-5) for each Household.
data_mtf <- data_mtf %>%
  mutate_cond(el1_1.1_elsrcpri	 == 6, mtfcap = case_when(
    as.numeric(el1_2.7_gridmeterfusecap	) >= 2 ~ "5",
    as.numeric(el1_2.7_gridmeterfusecap	) >= 1 ~ "4",
    TRUE ~ "3"
  )) %>%
  mutate_cond(el1_1.1_elsrcpri	 == 5, mtfcap = case_when(
    as.numeric(el1_3.7_mgmeterfusecap) >= 5 ~ "5",
    as.numeric(el1_3.7_mgmeterfusecap) >= 4 ~ "5",
    as.numeric(el1_3.7_mgmeterfusecap) >= 3 ~ "4",
    TRUE ~ "3"
  )) %>%
  mutate_cond(el1_1.1_elsrcpri	 == 3, mtfcap = case_when(
    el1_4.3_shspow >= 2000 ~ "5",
    el1_4.3_shspow >= 800 ~ "4",
    el1_4.3_shspow >= 200 ~ "3",
    el1_4.3_shspow >= 50 ~ "2",
    TRUE ~ "1"
  )) %>%
  mutate_cond(el1_1.1_elsrcpri	 == 1, mtfcap = case_when(
    (el1_5.1_nrpico - el1_5.2_nrpicobroke) >= 1 ~ "1",
    TRUE ~ "0"
  )) %>%
  mutate_cond(el1_1.1_elsrcpri	 == 0, mtfcap = "0"
  )

data_mtf <- data_mtf %>%
  mutate_cond(el1_1.1_elsrcpri	 == 6, mtfcap_value = case_when(
    as.numeric(el1_2.7_gridmeterfusecap	) >= 2 ~ 15 / 1.25 * 230,
    as.numeric(el1_2.7_gridmeterfusecap	) >= 1 ~ 5 / 1.25 * 230,
    TRUE ~ 5 / 1.25 * 230
  )) %>%
  mutate_cond(el1_1.1_elsrcpri	 == 5, mtfcap_value = case_when(
    as.numeric(el1_3.7_mgmeterfusecap) >= 5 ~ 16 / 1.25 * 230,
    as.numeric(el1_3.7_mgmeterfusecap) >= 4 ~ 12 / 1.25 * 230,
    as.numeric(el1_3.7_mgmeterfusecap) >= 3 ~ 5 / 1.25 * 230,
    TRUE ~ 5 / 1.25 * 230
  )) %>%
  mutate_cond(el1_1.1_elsrcpri	 == 3, mtfcap_value = case_when(
    el1_4.3_shspow >= 2000 ~ el1_4.3_shspow,
    el1_4.3_shspow >= 800 ~ el1_4.3_shspow,
    el1_4.3_shspow >= 200 ~ el1_4.3_shspow,
    el1_4.3_shspow >= 50 ~ el1_4.3_shspow,
    TRUE ~ 20
  )) %>%
  mutate_cond(el1_1.1_elsrcpri	 == 1, mtfcap_value = case_when(
    (el1_5.1_nrpico - el1_5.2_nrpicobroke) >= 1 ~ 3,
    TRUE ~ 0
  )) %>%
  mutate_cond(el1_1.1_elsrcpri	 == 0, mtfcap_value = 0
  )

#Here we assign the MTF Duration Attribute Variable "mtfdur" a Tier(0-5) for each Household.

data_mtf <- data_mtf %>%
  mutate_cond(el1_1.1_elsrcpri	 == 6, mtfdur = case_when(
    el1_2.15.2_nrhrgrid >= 23 ~ "5",
    el1_2.15.2_nrhrgrid >= 16 ~ "4",
    el1_2.15.2_nrhrgrid >= 8 ~ "3",
    el1_2.15.2_nrhrgrid >= 4 ~ "2",
    TRUE ~ "3"
  )) %>%
  mutate_cond(el1_1.1_elsrcpri	 == 5, mtfdur = case_when(
    el1_3.16.2_mghr	 >= 23 ~ "5",
    el1_3.16.2_mghr	 >= 16 ~ "4",
    el1_3.16.2_mghr	 >= 8 ~ "3",
    el1_3.16.2_mghr	 >= 4 ~ "2",
    TRUE ~ "3"
  )) %>%
  mutate_cond(el1_1.1_elsrcpri	 == 3, mtfdur = case_when(
    el1_4.16.2_nrhrshssum >= 23 ~ "5",
    el1_4.16.2_nrhrshssum >= 16 ~ "4",
    el1_4.16.2_nrhrshssum >= 8 ~ "3",
    el1_4.16.2_nrhrshssum >= 4 ~ "2",
    TRUE ~ "1"
  ))%>%
  mutate_cond(el1_1.1_elsrcpri	 == 1, mtfdur = case_when(
    pmin(as.numeric(el1_5.7_nrhrpicosumday), as.numeric(el1_5.8_nrhrpicowinday), na.rm = TRUE) >= 23 ~ "5",
    pmin(as.numeric(el1_5.7_nrhrpicosumday), as.numeric(el1_5.8_nrhrpicowinday), na.rm = TRUE) >= 16 ~ "4",
    pmin(as.numeric(el1_5.7_nrhrpicosumday), as.numeric(el1_5.8_nrhrpicowinday), na.rm = TRUE) >= 8 ~ "3",
    pmin(as.numeric(el1_5.7_nrhrpicosumday), as.numeric(el1_5.8_nrhrpicowinday), na.rm = TRUE) >= 4 ~ "2",
    TRUE ~ "0"
  )) %>%
  mutate_cond(el1_1.1_elsrcpri	 == 0, mtfdur = "0"
  )

data_mtf <- data_mtf %>%
  mutate_cond(el1_1.1_elsrcpri	 == 6, mtfdur_value = case_when(
    el1_2.15.2_nrhrgrid >= 23 ~ el1_2.15.2_nrhrgrid,
    el1_2.15.2_nrhrgrid >= 16 ~ el1_2.15.2_nrhrgrid,
    el1_2.15.2_nrhrgrid >= 8 ~ el1_2.15.2_nrhrgrid,
    el1_2.15.2_nrhrgrid >= 4 ~ el1_2.15.2_nrhrgrid,
    TRUE ~ as.integer(8)
  )) %>%
  mutate_cond(el1_1.1_elsrcpri	 == 5, mtfdur_value = case_when(
    el1_3.16.2_mghr	 >= 23 ~ el1_3.16.2_mghr,
    el1_3.16.2_mghr	 >= 16 ~ el1_3.16.2_mghr,
    el1_3.16.2_mghr	 >= 8 ~ el1_3.16.2_mghr,
    el1_3.16.2_mghr	 >= 4 ~ el1_3.16.2_mghr,
    TRUE ~ as.integer(8)
  )) %>%
  mutate_cond(el1_1.1_elsrcpri	 == 3, mtfdur_value = case_when(
    el1_4.16.2_nrhrshssum >= 23 ~ el1_4.16.2_nrhrshssum,
    el1_4.16.2_nrhrshssum >= 16 ~ el1_4.16.2_nrhrshssum,
    el1_4.16.2_nrhrshssum >= 8 ~ el1_4.16.2_nrhrshssum,
    el1_4.16.2_nrhrshssum >= 4 ~ el1_4.16.2_nrhrshssum,
    TRUE ~ as.integer(4)
  ))%>%
  mutate_cond(el1_1.1_elsrcpri	 == 1, mtfdur_value = case_when(
    pmin(as.numeric(el1_5.7_nrhrpicosumday), as.numeric(el1_5.8_nrhrpicowinday), na.rm = TRUE) >= 4 ~ 
      pmin(as.numeric(el1_5.7_nrhrpicosumday), as.numeric(el1_5.8_nrhrpicowinday), na.rm = TRUE),
    TRUE ~ 2
  )) %>%
  mutate_cond(el1_1.1_elsrcpri	 == 0, mtfdur_value = 0
  )

prov17 <- left_join(prov17, data_mtf %>% select(gen_10_uuid, mtfdur, mtfdur_value, mtfcap, mtfcap_value),
                      by = "gen_10_uuid")

prov17$useelec <- as.numeric(prov17$mtfdur_value > 0 & !is.na(prov17$mtfdur_value))

rm(data_mtf)

# Cooking framework ------------------------------------------------------------

prov17 <- prov17 %>% 
  mutate(usebasfuel = co2_1.8_cookfuelsrc	 %in% c(1,3,4,5,6,8),
         useintfuel = co2_1.8_cookfuelsrc %in% c(2,9,7), 
         usemodfuel = co2_1.8_cookfuelsrc %in% c(10,11),
         usebasstove = co2_1.0_cookstove %in% c(1,2,4),
         useintstove = co2_1.0_cookstove %in% c(3.1, 3.2, 3.3),
         usemodstove = co2_1.0_cookstove %in% c(5,6, 7.1, 7.2),
         accesslevel = case_when(
           usemodstove == 1 ~ "Modern",
           useintstove == 1 & usebasfuel == 0 ~ "Intermediate",
           useintstove == 1 & usebasfuel == 1 ~ "Partial",
           TRUE ~ "Low"),
         accesslevel = factor(accesslevel, levels = c("Modern", "Intermediate",
                                                      "Partial", "Low")),
         access_mod = as.numeric(accesslevel == "Modern"),
         access_int = as.numeric(accesslevel == "Intermediate"),
         access_par = as.numeric(accesslevel == "Partial"),
         access_low = as.numeric(accesslevel == "Low"))

# Change municipal label into named factor -------------------------------------

prov17$municiplabel <- fct_reorder(
  as_character(labeler(prov17, "gen_6_municip", "municiplist")),
  as.numeric(as.character(prov17$gen_6_municip)) + 30)

# Winsorise specific continuous variables to 99th percentile -------------------

prov17$se3_6_nrdwelrooms <- rm.outlier(prov17, "se3_6_nrdwelrooms")
prov17$mtfdur_value <- rm.outlier(prov17, "mtfdur_value")

# Save data as RDS file --------------------------------------------------------

saveRDS(prov17, here("Data", "processed", "analysisdataset.rds"))
