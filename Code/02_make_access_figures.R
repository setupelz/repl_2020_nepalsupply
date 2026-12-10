# Step 2: energy expenditure, electricity supply, service-level and cooking figures.
# Reads: Data/processed/analysisdataset.rds, Data/raw/codebook.xlsx, choices.xlsx.
# Writes: Manuscript/Figures/fig5a_* to fig9b_*.png; figures and tables not in the
#         paper go to Data/processed/unused/.
# Paper: Figs. 5 to 9.

# Load necessary packages and custom functions ---------------------------------

# install.packages("pacman")
library(pacman)

p_load(dplyr, tidyr, ggplot2, here, PropCIs, readxl, sjlabelled, stringr, 
       ggrepel, patchwork, stargazer, forcats, ggforce, ggmosaic)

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

model_df <- readRDS(here("Data", "processed", "analysisdataset.rds")) %>% 
  filter(municiplabel %in% c("Dogadaker", "Kedarseu", "Bithadchir", 
                             "Badimalika", "Baddikedar", "Chure"))

# Calculate energy expenditures ------------------------------------------------

model_df <- model_df %>% 
  rowwise() %>% 
  mutate(se3_1_nradults = ifelse(se3_1_nradults == 0, NA, se3_1_nradults),
         se1_16_expfoodmonann = se1_16_expfoodmon*12,
         se1_17_expgsmonann = se1_17_expgsmon*12,
         annexp = sum(se1_16_expfoodmonann, se1_17_expgsmonann, se1_18_expgsann, na.rm = T),
         anngridexp = (sum(el1_2.12_gridsumexp, el1_2.13_gridwinexp, na.rm = T) / 2) * 12,
         annmgexp = (sum(el1_3.13_mgsumexp, el1_3.14_mgwinexp, na.rm = T) / 2) * 12,
         annshsexp = (el1_4.7_shscost * 0.07) / (1 - (1 + 0.07)^-10),
         annslnexp = (el1_5.5_picoyrcost * el1_5.1_nrpico * 0.07) / (1 - (1 + 0.07)^-5),
         el1_9.3_extphonechgexpann = el1_9.3_extphonechgexp * 52,
         el1_8.1.3_ofuelexpann = el1_8.1.3_ofuelexp * 12,
         el1_8.2.1_obattexpann = el1_8.2.1_obattexp * 12,
         annnonelexp = sum(el1_8.1.3_ofuelexpann, el1_8.2.1_obattexpann, na.rm = T),
         totannelexp = sum(anngridexp, annmgexp, annshsexp, annslnexp, annnonelexp, na.rm = T),
         elecexpshare = round(totannelexp / annexp,2),
         annexpadult = annexp / se3_1_nradults,
         annelexpadult = totannelexp / annexp / se3_1_nradults
  ) %>% 
  group_by(municiplabel) %>% 
  group_modify(~ {
    .x %>% 
    mutate(annexpquintile = cut(annexp, breaks = quantile(annexp, probs = seq(0, 1, 1/3)), 
        include.lowest = TRUE, labels = 1:3))
  })

# Label key variables ----------------------------------------------------------

model_df$el1_1.1_elsrcpri <- as_label(labeler(model_df, "el1_1.1_elsrcpri", "esrclist"))

model_df$co1_3.11_woodfuelcolloc <- as_label(labeler(model_df, "co1_3.11_woodfuelcolloc", "fuelcolloclist"))

model_df$co2_2_secstoveyn <- as_label(labeler(model_df, "co2_2_secstoveyn", "yesno"))

model_df$co1_3.9_woodfuelcolperson <- as_label(labeler(model_df, "co1_3.9_woodfuelcolperson", "fuelcolperslist"))

model_df <- model_df %>% 
  mutate(
    co2_1.0_cookstove = case_when(
      co2_1.0_cookstove %in% c(1, 2, 4) ~ "UCS",
      co2_1.0_cookstove %in% c(3.1, 3.2, 3.3) ~ "ICS",
      co2_1.0_cookstove %in% c(5) ~ "BIO",
      co2_1.0_cookstove %in% c(6) ~ "LPG",
      co2_1.0_cookstove %in% c(7.1, 7.2) ~ "ELE",
      TRUE ~ NA_character_),
    co2_1.0_cookstove = fct_rev(factor(co2_1.0_cookstove, levels = c("ELE", "LPG", "BIO", "ICS", "UCS"))), 
    co2_2.1_secstove = case_when(
      co2_2.1_secstove %in% c(1, 2, 4) ~ "UCS",
      co2_2.1_secstove %in% c(3.1, 3.2, 3.3) ~ "ICS",
      co2_2.1_secstove %in% c(5) ~ "BIO",
      co2_2.1_secstove %in% c(6) ~ "LPG",
      co2_2.1_secstove %in% c(7.1, 7.2) ~ "ELE",
      TRUE ~ NA_character_),
    co2_2.1_secstove = fct_rev(factor(co2_2.1_secstove, levels = c("ELE", "LPG", "BIO", "ICS", "UCS")))
  )

model_df <- model_df %>% 
  mutate(
    lpgannexp = co1_2.1_nrcyllpgfuel * co1_2.2_lpgfuelcypay,
    woodannfreq = case_when(
      co1_3.2_woodfuelpayfreq	== 1 ~ 365,
      co1_3.2_woodfuelpayfreq	== 2 ~ 54,
      co1_3.2_woodfuelpayfreq	== 3 ~ 27,
      co1_3.2_woodfuelpayfreq	== 4 ~ 12,
      co1_3.2_woodfuelpayfreq	== 5 ~ 6,
      co1_3.2_woodfuelpayfreq	== 6 ~ 4,
      co1_3.2_woodfuelpayfreq	== 7 ~ 2,
      co1_3.2_woodfuelpayfreq	== 8 ~ 1,
      TRUE ~ NA_real_),
    woodannexp = woodannfreq * co1_3.4_nrkgwoodfuelpay * co1_3.5_woodfuelpay,
    woodanncolfreq = case_when(
      co1_3.6_woodfuelcolfreq	== 1 ~ 365,
      co1_3.6_woodfuelcolfreq	== 2 ~ 54,
      co1_3.6_woodfuelcolfreq	== 3 ~ 27,
      co1_3.6_woodfuelcolfreq	== 4 ~ 12,
      co1_3.6_woodfuelcolfreq	== 5 ~ 6,
      co1_3.6_woodfuelcolfreq	== 6 ~ 4,
      co1_3.6_woodfuelcolfreq	== 7 ~ 2,
      co1_3.6_woodfuelcolfreq	== 8 ~ 1,
      TRUE ~ NA_real_),
    woodanncolkg = woodanncolfreq * co1_3.8_nrkgwoodfuelcol,
    woodanncoltime = woodanncolfreq * co1_3.10_woodfuelcolnum * co1_3.12_woodfuelcoltime)

model_df$woodanncolkg <- rm.outlier(model_df, "woodanncolkg")

# Establish normative energy services ------------------------------------------

# Correct case where households with solar lantern or solar home system weren't assigned lighting services
model_df <- model_df %>% 
  mutate(srv_light = case_when(el1_1.1_elsrcpri == "Solar Lantern" ~ 5,
                               el1_1.1_elsrcpri %in% c("Solar Home System", "SHS") ~ 5,  # choices.xlsx labels it "SHS" since July 2020
                               TRUE ~ srv_light))

model_df <- model_df %>% 
  mutate(srv_tier = case_when(
    srv_cook > 0 | srv_frdg > 0 | srv_mech > 0 | srv_thrm > 0 ~ 3,
    srv_ent > 0 | srv_spch > 0 ~ 2,
    srv_light > 0 ~ 1,
    TRUE ~ 0),
    bas_srv_tier = case_when(
      bas_srv_cook > 0 | bas_srv_frdg > 0 | bas_srv_mech > 0 | bas_srv_thrm > 0 ~ 3,
      bas_srv_ent > 0 | bas_srv_spch > 0 ~ 2,
      bas_srv_light > 0 ~ 1,
      TRUE ~ 0),
    dem_srv_tier = case_when(
      dem_srv_cook > 0 | dem_srv_frdg > 0 | dem_srv_mech > 0 | dem_srv_thrm > 0 ~ 3,
      dem_srv_ent > 0 | dem_srv_spch > 0 ~ 2,
      dem_srv_light > 0 ~ 1,
      TRUE ~ 0)
  )

# Measuring access to electricity ----------------------------------------------

# Primary electricity supply technology

esrcpridf <- model_df %>%
  group_by(municiplabel, el1_1.1_elsrcpri) %>%
  summarise(n = n()) %>%
  mutate(prop = round(n / sum(n),2),
         se =round(sqrt(prop*(1-prop)/n),2)) %>%
  na.omit() %>%
  filter(el1_1.1_elsrcpri != 2) %>%
  transmute(el1_1.1_elsrcpri = el1_1.1_elsrcpri,
            prop_moe = paste0(scales::percent(prop, accuracy = 1), " (",
                              scales::percent(se, accuracy = 1), ")"))

esrcpridf <- esrcpridf %>%
  ungroup() %>%
  spread(el1_1.1_elsrcpri, prop_moe) %>%
  mutate(municiplabel = as.character(municiplabel)) %>%
  rename(Municipality = municiplabel) %>%
  mutate_all(~ifelse(is.na(.), "", .))

stargazer(esrcpridf, summary = F, rownames = F,  float = F,
          out = here("Data", "processed", "unused", "1_esrcpridf.tex"))

elecframework <- model_df %>% 
  filter(useelec == 1) %>% 
  group_by(municiplabel) %>% 
  summarise(meandurvalue = mean(mtfdur_value, na.rm = T),
            sedurvalue = std(mtfdur_value, na.rm = T),
            meancapvalue = mean(mtfcap_value, na.rm = T),
            secapvalue = std(mtfcap_value, na.rm = T)
  ) %>% 
  left_join(
    model_df %>% 
      group_by(municiplabel) %>%
      summarise(useelec = mean(useelec == 1),
                srv_tot_ = mean(srv_tot, na.rm = T),
                se_srv = std(srv_tot, na.rm = T),
                n = n()) %>% 
      rowwise() %>% 
      mutate(se_elec = sqrt(useelec*(1-useelec)/n)) %>% 
      select(municiplabel, useelec, se_elec, srv_tot_, se_srv)
  ) %>% 
  mutate(supplyaccess = scales::percent(round(meandurvalue * useelec / 24,2), accuracy = 1)) %>% 
  transmute(Municipality = as.character(municiplabel),
         "Mean Capacity" = paste0(round(meancapvalue,0), " (", round(secapvalue), ")"),
         "Supply-Access Index" = supplyaccess,
         "Mean Distinct Services" = paste0(round(srv_tot_,1), " (", round(se_srv,2), ")"),
         "Mean Duration" = paste0(round(meandurvalue,0), " (", round(sedurvalue,1), ")"),
         "Access Rate" = paste0(scales::percent(useelec, accuracy = 1), " (", 
                                scales::percent(se_elec, accuracy = 1),")"))

stargazer(elecframework, summary = F, rownames = F,  float = F,
          out = here("Data", "processed", "unused", "2_elecframework.tex"))

# Electricity expenditures by technology

model_df %>% 
  group_by(annexpquintile) %>% 
  mutate(n = n()) %>% 
  filter(n > 20) %>% 
  ggplot(aes(annexpquintile, totannelexp / annexp)) +
  geom_boxplot() +
  stat_summary(fun.data=box_med_perc, geom="label", size = 3) +
  coord_cartesian(ylim = c(0,0.2)) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     breaks = seq(0,0.2,0.05)) +
  labs(x = "Expenditure group",
       y = "Share of annual expenditures on electricity") +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1))

ggsave(here("Data", "processed", "unused", "1_annelexp.png"),
       device = "png", width = 4, height = 4, units = "in")

# Annual expenditures

model_df %>% 
  ggplot(aes(annexpquintile, annexp / 1000)) +
  geom_boxplot() +
  stat_summary(fun.data=box_med, geom="label", size = 3) +
  facet_wrap(~municiplabel) +
  labs(y = "Annual expenditures ('000)", 
       x = "Expenditure group") +
  coord_cartesian(ylim = c(0,400)) +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1), legend.position = "top") +
  guides(size = guide_legend(nrow = 1))

ggsave(here("Manuscript","Figures","fig5a_annual_expenditure.png"),
       device = "png", width = 6, height = 6, units = "in")

model_df %>% 
  group_by(annexpquintile) %>% 
  summarise("Mean Time to Market (Minutes)" = mean(se1_8_timemkt, na.rm = T),
            "Share Female Household Heads" = mean(se1_1_ghead == 1, na.rm = T),
            "Mean Number of Rooms" = mean(se3_6_nrdwelrooms, na.rm = T),
            "Share Households Banked" = mean(se5_1_bankacyn == 1, na.rm = T),
            "Mean Expenditure per Adult (NPR)" = mean(annexpadult, na.rm = T),
            "Share Primary Non-farm Income" = mean(se1_11_incsrc %in% c(1,2,6))) %>% 
  gather(stat, value, -c(annexpquintile)) %>% 
  ggplot(aes(annexpquintile, value)) +
  geom_col(position = "dodge") +
  facet_wrap(~stat, scales = "free_y") +
  labs(y = NULL, 
       x = "Expenditure group") +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1), legend.position = "top") +
  guides(size = guide_legend(nrow = 1))

ggsave(here("Manuscript","Figures","fig5b_annual_expenditure_by_group.png"),
       device = "png", width = 7, height = 6, units = "in")

# elecframework_src <- model_df %>%
#   select(municiplabel, usegrid, usemg, useshs, mtfdur_value, mtfcap_value, srv_tot) %>%
#   tidyr::gather(src, use, -c(municiplabel, mtfdur_value, mtfcap_value, srv_tot)) %>%
#   filter(use == 1) %>%
#   group_by(municiplabel, src) %>%
#   summarise(dur = median(mtfdur_value, na.rm = T),
#             cap = median(mtfcap_value, na.rm = T)
#   ) %>%
#   ungroup() %>%
#   pivot_wider(names_from = c("src"), values_from = c("dur", "cap")) %>%
#   transmute(Municipality = as.character(municiplabel),
#             "Grid Capacity" = cap_usegrid,
#             "Grid Duration" = dur_usegrid,
#             "Minigrid Capacity" = cap_usemg,
#             "Minigrid Duration" = dur_usemg,
#             "SHS Capacity" = cap_useshs,
#             "SHS Duration" = dur_useshs) %>%
#   mutate_if(is.numeric, ~round(.,0)) %>%
#   mutate_all(~ifelse(is.na(.),"",.))
# 
# stargazer(elecframework_src, summary = F, rownames = F,  float = F,
#           out = here("Manuscript", "Tables", "elecframework_src.tex"))

# model_df %>% 
#   select(municiplabel, Duration = mtfdur, Capacity = mtfcap) %>% 
#   na.omit() %>% 
#   gather(mtfattribute, tier, -municiplabel) %>% 
#   ggplot(aes(mtfattribute, fill = factor(tier, levels = seq(5,0,-1)))) +
#   geom_bar(position = "fill") +
#   facet_wrap(~municiplabel, ncol = 3) +
#   scale_y_continuous(labels = scales::percent) +
#   scale_fill_viridis_d(direction = -1) +
#   labs(x = NULL,
#        y = "Proportion of population",
#        fill = "Tier level") +
#   theme_bw() +
#   theme(strip.background = element_rect(fill = NA, color = "black"),
#         plot.caption = element_text(hjust = 1))
# 
# ggsave(here("Manuscript","Figures","1_mtfcapdurtier_bar.png"),
#        device = "png", width = 8, height = 8, units = "in")


model_df %>% 
  group_by(municiplabel, annexpquintile, el1_1.1_elsrcpri) %>% 
  summarise(n = n()) %>% 
  group_by(municiplabel, annexpquintile) %>% 
  mutate(prop = n / sum(n)) %>% 
  ggplot(aes(annexpquintile, prop, fill = el1_1.1_elsrcpri)) +
  geom_col() +
  geom_label_repel(aes(label = scales::percent(prop, accuracy = 1)), seed = 1, 
                   show.legend = F, position = position_stack(vjust = .5), direction = "y",
                   size = 3) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     breaks = seq(0,1,0.2)) +
  scale_fill_brewer(type = "qual", palette = "Pastel1", drop = T) +
  facet_wrap(~municiplabel) +
  labs(y = "Proportion of population", 
       x = "Expenditure group",
       fill = "Technology") +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1), legend.position = "top") +
  guides(size = guide_legend(nrow = 1))

ggsave(here("Manuscript","Figures","fig6a_electricity_technology.png"),
       device = "png", width = 6, height = 6, units = "in")

model_df %>% 
  filter(useelec == 1) %>% 
  group_by(municiplabel, annexpquintile) %>% 
  summarise(meandurvalue = mean(mtfdur_value, na.rm = T),
            meancapvalue = mean(mtfcap_value, na.rm = T)
  ) %>% 
  left_join(
    model_df %>% 
      group_by(municiplabel, annexpquintile) %>%
      summarise(useelec = mean(useelec == 1),
                srv_tot = mean(srv_tot, na.rm = T))
  ) %>% 
  ungroup() %>% 
  mutate(supplyaccess = round(meandurvalue * useelec / 24,2)) %>% 
  ggplot(aes(supplyaccess, meancapvalue, shape = annexpquintile)) +
  geom_point(size = 4) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1),
                     breaks = seq(0,1,0.1)) +
  scale_y_continuous() +
  facet_wrap(~municiplabel) +
  labs(y = "Mean Capacity (Watts)", 
       x = "Supply-Access Index (%)",
       colour = "Expenditure group",
       shape = "Expenditure group") +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1), legend.position = "top") +
  guides(size = guide_legend(nrow = 1))

ggsave(here("Manuscript","Figures","fig6b_supply_access.png"),
       device = "png", width = 6, height = 6, units = "in")

# model_df %>% 
#   select(municiplabel, mtfdur, mtfcap) %>% 
#   na.omit() %>% 
#   ggplot(aes(as.numeric(mtfdur), as.numeric(mtfcap))) +
#   geom_count(aes(size = stat(prop),
#                  group = municiplabel)) +
#   scale_size_continuous(labels = scales::percent_format(accuracy = 1),
#                         breaks = seq(0,1,0.25), limits = c(0,1)) +
#   scale_x_continuous(limits = c(0,5)) +
#   facet_wrap(~municiplabel, ncol = 3) +
#   labs(x = "Duration Tier",
#        y = "Capacity Tier",
#        size = "Proportion") +
#   theme_bw() +
#   theme(strip.background = element_rect(fill = NA, color = "black"),
#         plot.caption = element_text(hjust = 1))
# 
# ggsave(here("Manuscript","Figures","3_mtfcapdur_point.png"),
#        device = "png", width = 8, height = 4, units = "in")

model_df %>% 
  group_by(municiplabel, annexpquintile, factor(srv_tier)) %>% 
  summarise(n = n()) %>% 
  group_by(municiplabel, annexpquintile) %>% 
  mutate(prop = n / sum(n)) %>% 
  ggplot(aes(annexpquintile, prop, fill = `factor(srv_tier)`)) +
  geom_col() +
  geom_label_repel(aes(label = scales::percent(prop, accuracy = 1)), seed = 1, 
                   show.legend = F, position = position_stack(vjust = .5), direction = "y",
                   size = 3) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     breaks = seq(0,1,0.2)) +
  scale_fill_brewer(type = "qual", palette = 4) +
  facet_wrap(~municiplabel) +
  labs(x = "Expenditure group",
       y = "Proportion of population",
       fill = "Level of energy service utilised") +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1), legend.position = "top")

ggsave(here("Manuscript","Figures","fig7a_energy_service_levels.png"),
       device = "png", width = 6, height = 6, units = "in")

model_df %>% 
  ggplot(aes(annexpquintile, totannelexp)) +
  geom_boxplot() +
  stat_summary(fun.data=box_med, geom="label", size = 3) +
  coord_cartesian(ylim = c(0,7000)) +
  facet_wrap(~municiplabel) +
  labs(x = "Expenditure group",
       y = "Average annual expenditures on lighting and electricity") +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1))

ggsave(here("Manuscript","Figures","fig7b_electricity_cost.png"),
       device = "png", width = 6, height = 6, units = "in")

model_df %>% 
  ggplot(aes(annexpquintile, elecexpshare)) +
  geom_boxplot() +
  stat_summary(fun.data=box_med_perc, geom="label", size = 3) +
  coord_cartesian(ylim = c(0,0.1)) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  facet_wrap(~municiplabel) +
  labs(x = "Expenditure group",
       y = "Average annual expenditures on lighting and electricity") +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1))

ggsave(here("Data", "processed", "unused", "7_electricitycostshare.png"),
       device = "png", width = 6, height = 6, units = "in")

model_df %>% 
  group_by(municiplabel, annexpquintile, factor(bas_srv_tier)) %>% 
  summarise(n = n()) %>% 
  group_by(municiplabel, annexpquintile) %>% 
  mutate(prop = n / sum(n)) %>% 
  ggplot(aes(annexpquintile, prop, fill = `factor(bas_srv_tier)`)) +
  geom_col() +
  geom_label_repel(aes(label = scales::percent(prop, accuracy = 1)), seed = 1, 
                   show.legend = F, position = position_stack(vjust = .5), direction = "y",
                   size = 3) +
  scale_fill_brewer(type = "qual", palette = 4) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     breaks = seq(0,1,0.2)) +
  facet_wrap(~municiplabel) +
  labs(x = "Expenditure group",
       y = "Proportion of population",
       fill = "Stated 'basic' level of energy service") +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1), legend.position = "top")

ggsave(here("Data", "processed", "unused", "8_energyervicebas.png"),
       device = "png", width = 6, height = 6, units = "in")

model_df %>% 
  group_by(municiplabel, annexpquintile, factor(dem_srv_tier)) %>% 
  summarise(n = n()) %>% 
  group_by(municiplabel, annexpquintile) %>% 
  mutate(prop = n / sum(n)) %>% 
  ggplot(aes(annexpquintile, prop, fill = `factor(dem_srv_tier)`)) +
  geom_col() +
  geom_label_repel(aes(label = scales::percent(prop, accuracy = 1)), seed = 1, 
                   show.legend = F, position = position_stack(vjust = .5), direction = "y",
                   size = 3) +
  scale_fill_brewer(type = "qual", palette = 4) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     breaks = seq(0,1,0.2)) +
  facet_wrap(~municiplabel) +
  labs(x = "Expenditure group",
       y = "Proportion of population",
       fill = "Stated 'desired' level of energy service") +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1), legend.position = "top")

ggsave(here("Data", "processed", "unused", "9_energyervicedes.png"),
       device = "png", width = 6, height = 6, units = "in")

# Measuring access to cooking --------------------------------------------------

model_df %>% 
  filter(co2_1.0_cookstove != "BIO") %>% 
  select(municiplabel, annexpquintile, co2_1.0_cookstove) %>% 
  group_by(municiplabel, annexpquintile, co2_1.0_cookstove) %>% 
  summarise(n = n()) %>% 
  group_by(municiplabel, annexpquintile) %>% 
  mutate(prop = n / sum(n)) %>% 
  filter(!is.na(co2_1.0_cookstove)) %>% 
  ggplot(aes(annexpquintile, prop, fill = co2_1.0_cookstove)) +
  geom_col() +
  geom_label_repel(aes(label = scales::percent(prop, accuracy = 1)), seed = 1, 
                   show.legend = F, position = position_stack(vjust = .5), direction = "y",
                   size = 3) +
  scale_fill_brewer(type = "qual", palette = 4) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     breaks = seq(0,1,0.2)) +
  facet_wrap(~municiplabel) +
  labs(x = "Expenditure group",
       y = "Proportion of population",
       fill = "Current Primary Cookstove") +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1), legend.position = "top")

ggsave(here("Manuscript","Figures","fig8a_current_stove.png"),
       device = "png", width = 6, height = 6, units = "in")

model_df %>% 
  group_by(municiplabel, annexpquintile, co2_2_secstoveyn) %>% 
  summarise(n = n()) %>% 
  group_by(municiplabel, annexpquintile) %>% 
  mutate(prop = n / sum(n)) %>% 
  filter(!is.na(co2_2_secstoveyn)) %>% 
  ggplot(aes(annexpquintile, prop, fill = co2_2_secstoveyn)) +
  geom_col(position = "fill") +
  geom_label_repel(aes(label = scales::percent(prop, accuracy = 1)), seed = 1, 
                   show.legend = F, position = position_stack(vjust = .5), direction = "y",
                   size = 3) +
  scale_fill_brewer(type = "qual", palette = 4) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     breaks = seq(0,1,0.2)) +
  facet_wrap(~municiplabel) +
  labs(x = "Expenditure group",
       y = "Proportion of population",
       fill = "Using more than one stove") +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1), legend.position = "top")

ggsave(here("Manuscript","Figures","fig8b_stove_stacking.png"),
       device = "png", width = 6, height = 6, units = "in")

table(model_df$co2_1.0_cookstove, model_df$co2_2.1_secstove)

model_df %>% 
  group_by(municiplabel, annexpquintile, co1_3.11_woodfuelcolloc, co1_3.1_woodfuelpaycol) %>% 
  summarise(n = n()) %>% 
  mutate(co1_3.11_woodfuelcolloc = case_when(
    is.na(co1_3.11_woodfuelcolloc) & co1_3.1_woodfuelpaycol == 1 ~ "Buying", 
    is.na(co1_3.11_woodfuelcolloc) & is.na(co1_3.1_woodfuelpaycol) ~ "Not Using",
    co1_3.11_woodfuelcolloc == "Local market forest" | co1_3.11_woodfuelcolloc == "Community forest" ~ "Community forest",
    TRUE ~ as.character(co1_3.11_woodfuelcolloc))
    ) %>% 
  group_by(municiplabel, annexpquintile, co1_3.11_woodfuelcolloc) %>% 
  summarise(n = sum(n)) %>% 
  group_by(municiplabel, annexpquintile) %>% 
  mutate(prop = n / sum(n)) %>% 
  filter(!is.na(co1_3.11_woodfuelcolloc)) %>% 
  mutate(co1_3.11_woodfuelcolloc = factor(co1_3.11_woodfuelcolloc, 
                                          levels = c("Not Using", "Buying", 
                                                     "Community forest",
                                                     "Government forest",
                                                     "Own farm",
                                                     "Private forest"))
  ) %>% 
  ggplot(aes(annexpquintile, prop, fill = co1_3.11_woodfuelcolloc)) +
  geom_col() +
  geom_label_repel(aes(label = scales::percent(prop, accuracy = 1)), seed = 1, 
                   show.legend = F, position = position_stack(vjust = .5), direction = "y",
                   size = 3) +
  scale_fill_brewer(type = "qual", palette = 7, direction = -1) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     breaks = seq(0,1,0.2)) +
  facet_wrap(~municiplabel) +
  labs(x = "Expenditure group",
       y = "Proportion of population",
       fill = "Source of Woodfuel") +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1), legend.position = "top")

ggsave(here("Manuscript","Figures","fig9a_woodfuel_bought_collected.png"),
       device = "png", width = 6, height = 6, units = "in")

model_df %>% 
  mutate(co1_3.9_woodfuelcolperson = case_when(
    is.na(co1_3.9_woodfuelcolperson) ~ ifelse(co1_3.1_woodfuelpaycol == 1, "Buying", "No Answer"),
    TRUE ~ as.character(co1_3.9_woodfuelcolperson))
    ) %>% 
  group_by(municiplabel, annexpquintile, co1_3.9_woodfuelcolperson) %>% 
  summarise(n = n()) %>% 
  filter(!is.na(co1_3.9_woodfuelcolperson)) %>% 
  mutate(co1_3.9_woodfuelcolperson = factor(co1_3.9_woodfuelcolperson,
                                       levels = c("Women", "Men", "Women and Men",
                                                  "Boys", "Girls", 
                                                  "No Answer", "Buying"))
  ) %>% 
  group_by(municiplabel, annexpquintile) %>% 
  mutate(prop = n / sum(n)) %>% 
  ggplot(aes(annexpquintile, prop, fill = co1_3.9_woodfuelcolperson)) +
  geom_col() +
  geom_label_repel(aes(label = scales::percent(prop, accuracy = 1)), seed = 1, 
                   show.legend = F, position = position_stack(vjust = .5), direction = "y",
                   size = 3) +
  scale_fill_brewer(type = "qual", palette = 7, direction = -1) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     breaks = seq(0,1,0.2)) +
  facet_wrap(~municiplabel) +
  labs(x = "Expenditure group",
       y = "Proportion of population",
       fill = "Persons collecting") +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1), legend.position = "top")

ggsave(here("Manuscript","Figures","fig9b_woodfuel_bought_collected_per_person.png"),
       device = "png", width = 6, height = 6, units = "in")

model_df %>% 
  ggplot(aes(annexpquintile, lpgannexp / annexp)) +
  geom_boxplot() +
  coord_cartesian(ylim = c(0,0.20)) +
  stat_summary(fun.data=box_med_perc, geom="label", size = 3) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     breaks = seq(0,0.2,0.05)) +
  labs(x = "Expenditure group",
       y = "Share of annual expenditures on LPG fuel") +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1))

ggsave(here("Data", "processed", "unused", "12_lpgannexp.png"),
       device = "png", width = 4, height = 4, units = "in")

model_df %>% filter(lpgannexp > 0) %>% 
  ggplot(aes(annexpquintile, totannelexp / annexp)) +
  geom_boxplot() +
  coord_cartesian(ylim = c(0,0.20)) +
  stat_summary(fun.data=box_med_perc, geom="label", size = 3) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     breaks = seq(0,0.2,0.05)) +
  labs(x = "Expenditure group",
       y = "Share of annual expenditures on electricity") +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1))

ggsave(here("Data", "processed", "unused", "12b_elannexp.png"),
       device = "png", width = 4, height = 4, units = "in")

model_df %>% 
  select(municiplabel, annexpquintile, co3_4.1_stoveprefprim) %>% 
  mutate(
    stove = case_when(
      co3_4.1_stoveprefprim %in% c(1, 2, 4) ~ "UCS",
      co3_4.1_stoveprefprim %in% c(3.1, 3.2, 3.3) ~ "ICS",
      co3_4.1_stoveprefprim %in% c(5) ~ "BIO",
      co3_4.1_stoveprefprim %in% c(6) ~ "LPG",
      co3_4.1_stoveprefprim %in% c(7.1, 7.2) ~ "ELE",
      TRUE ~ NA_character_),
    stove = fct_rev(factor(stove, levels = c("ELE", "LPG", "BIO", "ICS", "UCS")))
  ) %>% 
  filter(!is.na(stove)) %>% 
  group_by(municiplabel, annexpquintile, stove) %>% 
  summarise(n = n()) %>% 
  group_by(municiplabel, annexpquintile) %>% 
  mutate(prop = n / sum(n)) %>% 
  ggplot(aes(annexpquintile, prop, fill = stove)) +
  geom_col() +
  geom_label_repel(aes(label = scales::percent(prop, accuracy = 1)), seed = 1, 
                   show.legend = F, position = position_stack(vjust = .5), direction = "y",
                   size = 3) +
  scale_fill_brewer(type = "qual", palette = 4) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                     breaks = seq(0,1,0.2)) +
  facet_wrap(~municiplabel) +
  labs(x = "Expenditure group",
       y = "Proportion of population",
       fill = "Desired Primary Cookstove") +
  theme_bw() +
  theme(strip.background = element_rect(fill = NA, color = "black"),
        plot.caption = element_text(hjust = 1), legend.position = "top")

ggsave(here("Data", "processed", "unused", "12_desiredstove.png"),
       device = "png", width = 6, height = 6, units = "in")

# cookstovedf <- model_df %>% 
#   select(municiplabel, co2_1.0_cookstove) %>% 
#   mutate(
#     stove = case_when(
#       co2_1.0_cookstove %in% c(1, 2, 4) ~ "UCS",
#       co2_1.0_cookstove %in% c(3.1, 3.2, 3.3) ~ "ICS",
#       co2_1.0_cookstove %in% c(5) ~ "BIO",
#       co2_1.0_cookstove %in% c(6) ~ "LPG",
#       co2_1.0_cookstove %in% c(7.1, 7.2) ~ "ELE"),
#     stove = fct_rev(factor(stove, levels = c("LPG", "ICS", "UCS")))
#   ) %>% 
#   group_by(municiplabel, stove) %>% 
#   summarise(n = n()) %>% 
#   group_by(municiplabel) %>% 
#   mutate(prop = n / sum(n),
#          se = round(sqrt(prop*(1-prop)/sum(n)),2)) %>%
#   na.omit() %>% 
#   transmute(stove = stove,
#             prop_se = paste0(scales::percent(prop, accuracy = 1), " (",
#                               scales::percent(se, accuracy = 1), ")")
#             ) %>% 
#   ungroup() %>% 
#   spread(stove, prop_se) %>% 
#   mutate(municiplabel = as.character(municiplabel)) %>% 
#   rename(Municipality = municiplabel) %>% 
#   mutate_all(~ifelse(is.na(.) | . < 1, "", .))
# 
# stargazer(cookstovedf, summary = F, rownames = F,  float = F,
#           out = here("Manuscript", "Tables", "cookstovedf.tex"))

# stovepref_df <- model_df %>% 
#   select(municiplabel, gen_10_uuid, matches("stovepref"))
# 
# stovepref_df <- stovepref_df %>% 
#   mutate(
#     co3_4.1_stoveprefprim = case_when(
#       co3_4.1_stoveprefprim %in% c(1, 2, 4) ~ "UCS",
#       co3_4.1_stoveprefprim %in% c(3.1, 3.2, 3.3) ~ "ICS",
#       co3_4.1_stoveprefprim %in% c(5) ~ "BIO",
#       co3_4.1_stoveprefprim %in% c(6) ~ "LPG",
#       co3_4.1_stoveprefprim %in% c(7.1, 7.2) ~ "ELE",
#       TRUE ~ NA_character_),
#     co3_4.2_stoveprefsec = case_when(
#       co3_4.2_stoveprefsec %in% c(1,2,4) ~ "UCS",
#       co3_4.2_stoveprefsec %in% c(3.1, 3.2, 3.3) ~ "ICS",
#       co3_4.2_stoveprefsec %in% c(5) ~ "BIO",
#       co3_4.2_stoveprefsec %in% c(6) ~ "LPG",
#       co3_4.2_stoveprefsec %in% c(7.1, 7.2) ~ "ELE",
#       TRUE ~ NA_character_),
#     co3_4.3_stoveprefter = case_when(
#       co3_4.3_stoveprefter %in% c(1,2,4) ~ "UCS",
#       co3_4.3_stoveprefter %in% c(3.1, 3.2, 3.3) ~ "ICS",
#       co3_4.3_stoveprefter %in% c(5) ~ "BIO",
#       co3_4.3_stoveprefter %in% c(6) ~ "LPG",
#       co3_4.3_stoveprefter %in% c(7.1, 7.2) ~ "ELE",
#       TRUE ~ NA_character_),
#     co3_4.2_stoveprefsec = 
#       case_when(co3_4.2_stoveprefsec == co3_4.1_stoveprefprim ~ NA_character_,
#                 TRUE ~ co3_4.2_stoveprefsec))
# 
# stoveprefpri_out <- stovepref_df %>% 
#   group_by(municiplabel) %>% 
#   mutate(total_n = n_distinct(gen_10_uuid)) %>% 
#   group_by(municiplabel, total_n, co3_4.1_stoveprefprim) %>% 
#   count() %>% 
#   na.omit() %>% 
#   ungroup() %>% 
#   transmute(Municipality = as.character(municiplabel), 
#             co3_4.1_stoveprefprim = co3_4.1_stoveprefprim,
#             Proportion = n / total_n,
#             Proportion  = paste0(scales::percent(Proportion, accuracy = 1), 
#                                  " (", 
#                                  scales::percent(sqrt(Proportion*(1-Proportion)/total_n), accuracy = 1), 
#                                  ")")) %>% 
#   spread(co3_4.1_stoveprefprim, Proportion) %>% 
#   mutate_all(~ifelse(is.na(.), "0%", .)) %>% 
#   select(Municipality, UCS, ICS, BIO, LPG, ELE)
# 
# stargazer(stoveprefpri_out, summary = F, rownames = F, float = F,
#           out = here("Manuscript", "Tables", "stovepref.tex"))

