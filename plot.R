library(sf)
library(ggplot2)
library(dplyr)
library(rnaturalearth)
library(rnaturalearthdata)
library(readxl)
library(readr)
library(gdxrrw)
library(countrycode)
library(patchwork)
library(tidyverse)
library(RColorBrewer)
library(ggpattern)

#------SET-----------------------------------------------------------------------------------------------
map_data_r17 <- read.table("../../data/Analysis_lu/region_iso_17.map", header = TRUE, sep = "\t", stringsAsFactors = FALSE)

Load_agr_a <- rgdx.param("../../data/thesis/IAMC_templatePlus_CGE_limit_a.gdx", "IAMC_templatePlus")
Load_agr_b <- rgdx.param("../../data/thesis/IAMC_templatePlus_CGE_limit_b.gdx", "IAMC_templatePlus")
Load_agr <- full_join(Load_agr_a, Load_agr_b, by = c("REMF", "Scenario", "YEMF","VEMF","IAMC_templatePlus"))
Load_agr <- Load_agr %>%
  group_by(REMF,Scenario,YEMF,VEMF) %>%
  summarise(IAMC_templatePlus = sum(IAMC_templatePlus, na.rm = TRUE)) %>% 
  filter(VEMF %in% c("Emi_Red_equ_CH4_AFO_Agr_Liv_Ent_Fer_Bre","Emi_Red_equ_CH4_AFO_Agr_Liv_Ent_Fer_Fee","Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Cad","Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_And","Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Cfl","Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Adc",
                     "Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Ams","Emi_Red_equ_CH4_AFO_Agr_Ric_Wat","Emi_Red_equ_CH4_AFO_Agr_Ric_Res","Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Til","Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Fer","Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Res","Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Slo","Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Nin"))

Load_lu_a <- rgdx.param("../../data/thesis/IAMC_templatePlus_CGE_nolimit_a.gdx", "IAMC_templatePlus")
Load_lu_b <- rgdx.param("../../data/thesis/IAMC_templatePlus_CGE_nolimit_b.gdx", "IAMC_templatePlus")
Load_lu <- full_join(Load_lu_a, Load_lu_b, by = c("REMF", "Scenario", "YEMF","VEMF","IAMC_templatePlus"))
Load_lu <- Load_lu %>%
  group_by(REMF,Scenario,YEMF,VEMF) %>%
  summarise(IAMC_templatePlus = sum(IAMC_templatePlus, na.rm = TRUE)) %>% 
  filter(VEMF %in% c("Emi_Red_CO2_AFO_Lan_Pla","Emi_Red_CO2_AFO_Lan_Ref","Emi_Red_CO2_AFO_Lan_FPr","Emi_Red_CO2_AFO_Lan_Pff","Emi_Red_CO2_AFO_Lan_Ril","Emi_Red_CO2_AFO_Lan_Enr","Emi_Red_CO2_AFO_Lan_Agf","Emi_Red_CO2_AFO_Lan_Bch","Emi_Red_CO2_AFO_Lan_Scs",
                     "Emi_equ_CH4_AFO_Agr_Liv_Ent_Fer","Emi_equ_CH4_AFO_Agr_Liv_Man_Man","Emi_equ_N2O_AFO_Agr_Liv_Man_Man","Emi_equ_CH4_AFO_Agr_Ric","Emi_equ_N2O_AFO_Agr_Man_Soi",
                     "Emi_CO2_Lan_Use_Flo_Pos_Emi_Lan_Use_Cha","Emi_CO2_Lan_Use_Flo_RemForest","Emi_CO2_AFO_Lan_For_Gra_Con","Emi_CO2_Lan_Use_Flo_Pos_Emi_Fir",
                     "Red_Cos_AFO_Agr_Liv_Ent_Fer_Bre","Red_Cos_AFO_Agr_Liv_Ent_Fer_Fee","Red_Cos_AFO_Agr_Liv_Man_Man_Cad","Red_Cos_AFO_Agr_Liv_Man_Man_And",
                     "Red_Cos_AFO_Agr_Liv_Man_Man_Cfl","Red_Cos_AFO_Agr_Liv_Man_Man_Adc","Red_Cos_AFO_Agr_Liv_Man_Man_Ams","Red_Cos_AFO_Agr_Ric_Res",
                     "Red_Cos_AFO_Agr_Man_Soi_Fer","Red_Cos_AFO_Agr_Man_Soi_Res","Red_Cos_AFO_Agr_Man_Soi_Slo","Red_Cos_AFO_Agr_Man_Soi_Nin",
                     "Red_Cos_AFO_Lan_Pla","Red_Cos_AFO_Lan_FPr","Red_Cos_AFO_Lan_Pff","Red_Cos_AFO_Lan_Ril",
                     "Red_Cos_AFO_Lan_Enr","Red_Cos_AFO_Lan_Agf","Red_Cos_AFO_Lan_Bch","Red_Cos_AFO_Lan_Scc","Red_Cos_AFO_Lan_Scg",
                     "Emi_Red_CO2_AFO_Lan_Pla","Emi_Red_CO2_AFO_Lan_FPr","Emi_Red_CO2_AFO_Lan_Pff","Emi_Red_CO2_AFO_Lan_Ril","Emi_Red_CO2_AFO_Lan_Enr","Emi_Red_CO2_AFO_Lan_Agf","Emi_Red_CO2_AFO_Lan_Bch","Emi_Red_CO2_AFO_Lan_Scs"))

Load <- full_join(Load_agr, Load_lu, by = c("REMF", "Scenario", "YEMF","VEMF","IAMC_templatePlus"))

#Reduction
df_set_red <- Load %>%
  filter(Scenario %in% c("SSP2_CM_NoCC")) %>%
  filter(!YEMF %in% c("2005"))%>%
  filter(VEMF %in% c("Emi_Red_equ_CH4_AFO_Agr_Liv_Ent_Fer_Bre","Emi_Red_equ_CH4_AFO_Agr_Liv_Ent_Fer_Fee","Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Cad","Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_And","Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Cfl","Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Adc",
                     "Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Ams","Emi_Red_equ_CH4_AFO_Agr_Ric_Wat","Emi_Red_equ_CH4_AFO_Agr_Ric_Res","Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Til","Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Fer","Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Res","Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Slo","Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Nin",
                     "Emi_Red_CO2_AFO_Lan_Pla","Emi_Red_CO2_AFO_Lan_Ref","Emi_Red_CO2_AFO_Lan_FPr","Emi_Red_CO2_AFO_Lan_Pff","Emi_Red_CO2_AFO_Lan_Ril","Emi_Red_CO2_AFO_Lan_Enr","Emi_Red_CO2_AFO_Lan_Agf","Emi_Red_CO2_AFO_Lan_Bch","Emi_Red_CO2_AFO_Lan_Scs")) %>% 
  mutate(VEMF=recode(VEMF,Emi_Red_equ_CH4_AFO_Agr_Liv_Ent_Fer_Bre="High genetic merit",Emi_Red_equ_CH4_AFO_Agr_Liv_Ent_Fer_Fee="Replacement of roughage with concentrates",
                     Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Cad="Covered anaerobic digesters",Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_And="Anaerobic Digestion-Centralised plant",Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Cfl="Dome digester",Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Adc="Aerobic decomposition",
                     Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Ams="Ammonium sulfate",Emi_Red_equ_CH4_AFO_Agr_Ric_Wat="Midseason drainage",Emi_Red_equ_CH4_AFO_Agr_Ric_Res="Off-season incorporation",
                     Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Til="no-tillage",Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Fer="High efficiency fertilizer application",Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Res="Replacing fertilizer with manure-N and residue",Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Slo="Use of slow-release type fertilizers",Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Nin="Nitrification inhibitors",
                     Emi_Red_CO2_AFO_Lan_Pla="Afforestation",Emi_Red_CO2_AFO_Lan_Ref="Reforestation",Emi_Red_CO2_AFO_Lan_FPr="Forest protection",Emi_Red_CO2_AFO_Lan_Pff="Prevention of forest fire","Emi_Red_CO2_AFO_Lan_Ril"="Reduced impact logging",
                     Emi_Red_CO2_AFO_Lan_Enr="Enhanced natural regeneration",Emi_Red_CO2_AFO_Lan_Agf="Agroforestry",Emi_Red_CO2_AFO_Lan_Bch="Biochar",Emi_Red_CO2_AFO_Lan_Scs="Soil carbon sequestration")) %>% 
  mutate(main = case_when(
    VEMF == "Afforestation" ~ "CDR",
    VEMF == "Reforestation" ~ "CDR",
    VEMF == "Forest protection" ~ "LULUCF(other)",
    VEMF == "Reduced impact logging" ~ "LULUCF(other)",
    VEMF == "Enhanced natural regeneration" ~ "LULUCF(other)",
    VEMF == "Prevention of forest fire" ~ "LULUCF(other)",
    VEMF == "Agroforestry" ~ "CDR",
    VEMF == "Biochar" ~ "CDR",
    VEMF == "Soil carbon sequestration" ~ "CDR",
    VEMF == "High genetic merit" ~ "Enteric fermentation mitigation",
    VEMF == "Replacement of roughage with concentrates" ~ "Enteric fermentation mitigation",
    VEMF == "Covered anaerobic digesters" ~ "Manure management mitigation",
    VEMF == "Anaerobic Digestion-Centralised plant" ~ "Manure management mitigation",
    VEMF == "Dome digester" ~ "Manure management mitigation",
    VEMF == "Aerobic decomposition" ~ "Manure management mitigation",
    VEMF == "Ammonium sulfate" ~ "Rice cultivation mitigation",
    VEMF == "Midseason drainage" ~ "Rice cultivation mitigation",
    VEMF == "Off-season incorporation" ~ "Rice cultivation mitigation",
    VEMF == "no-tillage" ~ "Soil-based mitigation",
    VEMF == "High efficiency fertilizer application" ~ "Soil-based mitigation",
    VEMF == "Replacing fertilizer with manure-N and residue" ~ "Soil-based mitigation",
    VEMF == "Use of slow-release type fertilizers" ~ "Soil-based mitigation",
    VEMF == "Nitrification inhibitors" ~ "Soil-based mitigation")) %>% 
  mutate(sourse = case_when(
    main == "Enteric fermentation mitigation" ~ "Agriculture(other)",
    main == "Manure management mitigation" ~ "Agriculture(other)",
    main == "Rice cultivation mitigation" ~ "Agriculture(other)",
    main == "Soil-based mitigation" ~ "Agriculture(other)",
    main == "CDR" ~ "CDR",
    main == "LULUCF(other)" ~ "LULUCF(other)")) %>% 
  mutate(IAMC_templatePlus = ifelse(IAMC_templatePlus < 0, -IAMC_templatePlus, IAMC_templatePlus))%>% 
  filter(!is.na(IAMC_templatePlus))
df_set_red_re <- left_join(map_data_r17, df_set_red, by = c("X.ISO" = "REMF"))
df_set_red_re <- df_set_red_re %>% 
  rename("REMF" = "X.ISO") %>% 
  subset(select = -X) %>% 
  subset(select = -X.asterisks.for.map)%>%
  mutate(AIM5 = case_when(
    AIM17 == "XE25" ~ "R5OECD90+EU",
    AIM17 == "XER" ~ "R5OECD90+EU",
    AIM17 == "TUR" ~ "R5OECD90+EU",
    AIM17 == "JPN" ~ "R5OECD90+EU",
    AIM17 == "CAN" ~ "R5OECD90+EU",
    AIM17 == "USA" ~ "R5OECD90+EU",
    AIM17 == "CHN" ~ "R5ASIA",
    AIM17 == "IND" ~ "R5ASIA",
    AIM17 == "XSE" ~ "R5ASIA",
    AIM17 == "XSA" ~ "R5ASIA",
    AIM17 == "BRA" ~ "R5LAM",
    AIM17 == "XLM" ~ "R5LAM",
    AIM17 == "CIS" ~ "R5REF",
    AIM17 == "XME" ~ "R5MAF",
    AIM17 == "XNF" ~ "R5MAF",
    AIM17 == "XAF" ~ "R5MAF",
    AIM17 == "XOC" ~ "R5OECD90+EU"
  ))

df_set_red_mac <- Load %>%
  filter(Scenario %in% c("SSP2_CM_NoCC")) %>%
  filter(!YEMF %in% c("2005"))%>%
  filter(VEMF %in% c("Emi_Red_equ_CH4_AFO_Agr_Liv_Ent_Fer_Bre","Emi_Red_equ_CH4_AFO_Agr_Liv_Ent_Fer_Fee","Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Cad","Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_And","Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Cfl","Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Adc",
                     "Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Ams","Emi_Red_equ_CH4_AFO_Agr_Ric_Wat","Emi_Red_equ_CH4_AFO_Agr_Ric_Res","Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Til","Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Fer","Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Res","Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Slo","Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Nin",
                     "Emi_Red_CO2_AFO_Lan_Pla","Emi_Red_CO2_AFO_Lan_Ref","Emi_Red_CO2_AFO_Lan_FPr","Emi_Red_CO2_AFO_Lan_Pff","Emi_Red_CO2_AFO_Lan_Ril","Emi_Red_CO2_AFO_Lan_Enr","Emi_Red_CO2_AFO_Lan_Agf","Emi_Red_CO2_AFO_Lan_Bch","Emi_Red_CO2_AFO_Lan_Scs")) %>% 
  mutate(VEMF=recode(VEMF,Emi_Red_equ_CH4_AFO_Agr_Liv_Ent_Fer_Bre="High genetic merit",Emi_Red_equ_CH4_AFO_Agr_Liv_Ent_Fer_Fee="Replacement of roughage with concentrates",Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Cad="Covered anaerobic digesters",Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_And="Anaerobic Digestion-Centralised plant",Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Cfl="Dome digester",Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Adc="Aerobic decomposition",
                     Emi_Red_equ_CH4_AFO_Agr_Liv_Man_Man_Ams="Ammonium sulfate",Emi_Red_equ_CH4_AFO_Agr_Ric_Wat="Midseason drainage",Emi_Red_equ_CH4_AFO_Agr_Ric_Res="Off-season incorporation",
                     Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Til="no-tillage",Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Fer="High efficiency fertilizer application",Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Res="Replacing fertilizer with manure-N and residue",Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Slo="Use of slow-release type fertilizers",Emi_Red_equ_N2O_AFO_Agr_Man_Soi_Nin="Nitrification inhibitors",
                     Emi_Red_CO2_AFO_Lan_Pla="Afforestation",Emi_Red_CO2_AFO_Lan_Ref="Reforestation",Emi_Red_CO2_AFO_Lan_FPr="Forest protection",Emi_Red_CO2_AFO_Lan_Pff="Prevention of forest fire","Emi_Red_CO2_AFO_Lan_Ril"="Reduced impact logging",
                     Emi_Red_CO2_AFO_Lan_Enr="Enhanced natural regeneration",Emi_Red_CO2_AFO_Lan_Agf="Agroforestry",Emi_Red_CO2_AFO_Lan_Bch="Biochar",Emi_Red_CO2_AFO_Lan_Scs="Soil carbon sequestration")) %>% 
  mutate(main = case_when(
    VEMF == "Afforestation" ~ "CO2-LULUCF",
    VEMF == "Forest protection" ~ "CO2-LULUCF",
    VEMF == "Reduced impact logging" ~ "CO2-LULUCF",
    VEMF == "Enhanced natural regeneration" ~ "CO2-LULUCF",
    VEMF == "Prevention of forest fire" ~ "CO2-LULUCF",
    VEMF == "Agroforestry" ~ "CO2-LULUCF",
    VEMF == "Biochar" ~ "CO2-LULUCF",
    VEMF == "Soil carbon sequestration" ~ "CO2-LULUCF",
    VEMF == "High genetic merit" ~ "CH4-Enteric fermentation",
    VEMF == "Replacement of roughage with concentrates" ~ "CH4-Enteric fermentation",
    VEMF == "Covered anaerobic digesters" ~ "CH4-Manure management",
    VEMF == "Anaerobic Digestion-Centralised plant" ~ "CH4-Manure management",
    VEMF == "Dome digester" ~ "CH4-Manure management",
    VEMF == "Aerobic decomposition" ~ "CH4-Manure management",
    VEMF == "Ammonium sulfate" ~ "CH4-Rice cultivation",
    VEMF == "Midseason drainage" ~ "CH4-Rice cultivation",
    VEMF == "Off-season incorporation" ~ "CH4-Rice cultivation",
    VEMF == "no-tillage" ~ "N2O-Soil management",
    VEMF == "High efficiency fertilizer application" ~ "N2O-Soil management",
    VEMF == "Replacing fertilizer with manure-N and residue" ~ "N2O-Soil management",
    VEMF == "Use of slow-release type fertilizers" ~ "N2O-Soil management",
    VEMF == "Nitrification inhibitors" ~ "N2O-Soil management"))%>% 
  mutate(IAMC_templatePlus = ifelse(IAMC_templatePlus < 0, -IAMC_templatePlus, IAMC_templatePlus))%>% 
  filter(!is.na(IAMC_templatePlus)) %>% 
  rename(RED=IAMC_templatePlus)

#Emission
df_set_emi <- Load %>%
  filter(Scenario %in% c("SSP2_CM_NoCC","FAO-FAOTier1","EDGAR"))%>%
  mutate(Scenario=recode(Scenario,SSP2_CM_NoCC="AFOLUB","FAO-FAOTier1"="FAOSTAT",EDGAR="EDGAR")) %>% 
  filter(VEMF %in% c("Emi_equ_CH4_AFO_Agr_Liv_Ent_Fer","Emi_equ_CH4_AFO_Agr_Liv_Man_Man","Emi_equ_N2O_AFO_Agr_Liv_Man_Man","Emi_equ_CH4_AFO_Agr_Ric","Emi_equ_N2O_AFO_Agr_Man_Soi",
                     "Emi_CO2_Lan_Use_Flo_Pos_Emi_Lan_Use_Cha","Emi_CO2_Lan_Use_Flo_RemForest","Emi_CO2_AFO_Lan_For_Gra_Con","Emi_CO2_Lan_Use_Flo_Pos_Emi_Fir"))%>%
  mutate(VEMF = case_when(
    VEMF == "Emi_CO2_AFO_Lan_For_Gra_Con" ~ "Emi_CO2_Lan_Use_Flo_Pos_Emi_Lan_Use_Cha",
    TRUE ~ VEMF
  )) %>% 
  mutate(VEMF=recode(VEMF,Emi_CO2_Lan_Use_Flo_Pos_Emi_Lan_Use_Cha="Land use change","Emi_CO2_Lan_Use_Flo_Pos_Emi_Fir"="Forest fire","Emi_CO2_Lan_Use_Flo_RemForest"="Biomass carbon sequestration",
                     Emi_equ_CH4_AFO_Agr_Liv_Ent_Fer="Enteric fermentation",Emi_equ_CH4_AFO_Agr_Ric="Rice cultivation",Emi_equ_N2O_AFO_Agr_Man_Soi="Soil management"))
df_set_emi <- distinct(df_set_emi)
df_MM <- df_set_emi %>%
  filter(VEMF %in% c("Emi_equ_CH4_AFO_Agr_Liv_Man_Man","Emi_equ_N2O_AFO_Agr_Liv_Man_Man")) %>%
  group_by(Scenario,REMF,YEMF) %>%
  summarize(IAMC_templatePlus = sum(IAMC_templatePlus),
            VEMF = "Manure management",
            .groups = 'drop')
df_set_emi <- bind_rows(
  df_set_emi %>% filter(!VEMF %in% c("Emi_equ_CH4_AFO_Agr_Liv_Man_Man","Emi_equ_N2O_AFO_Agr_Liv_Man_Man")),
  df_MM)
df_set_emi2<- df_set_emi %>%
  mutate(sourse = case_when(
    VEMF == "Enteric fermentation" ~ "Agriculture",
    VEMF == "Manure management" ~ "Agriculture",
    VEMF == "Rice cultivation" ~ "Agriculture",
    VEMF == "Soil management" ~ "Agriculture",
    VEMF == "Land use change" ~ "LULUCF",
    VEMF == "Forest fire" ~ "LULUCF",
    VEMF == "Biomass carbon sequestration" ~ "LULUCF")) %>% 
  mutate(main = case_when(
    VEMF == "Land use change" ~ "CO2-LULUCF",
    VEMF == "Forest fire" ~ "CO2-LULUCF",
    VEMF == "Biomass carbon sequestration" ~ "CO2-LULUCF",
    VEMF == "Enteric fermentation" ~ "CH4-Enteric fermentation",
    VEMF == "Manure management" ~ "CH4-Manure management",
    VEMF == "Rice cultivation" ~ "CH4-Rice cultivation",
    VEMF == "Soil management" ~ "N2O-Soil management"))

#Cost
comb <- expand.grid(
  REMF = unique(Load$REMF), 
  Scenario = unique(Load$Scenario),
  YEMF = unique(Load$YEMF)
)

Wat <- data.frame(
  REMF = comb$REMF,
  Scenario = comb$Scenario,
  YEMF = comb$YEMF,
  VEMF = "Midseason drainage",
  IAMC_templatePlus = 0
)

Til <- data.frame(
  REMF = comb$REMF,
  Scenario = comb$Scenario,
  YEMF = comb$YEMF,
  VEMF = "no-tillage",
  IAMC_templatePlus = 0
)

Scs <- Load %>%
  filter(VEMF %in% c("Red_Cos_AFO_Lan_Scc","Red_Cos_AFO_Lan_Scg")) %>%
  group_by(Scenario,REMF,YEMF) %>%
  summarize(IAMC_templatePlus = sum(IAMC_templatePlus),
            VEMF = "Soil carbon sequestration",
            .groups = 'drop')

df_set_cost <- Load %>%
  rbind(Til) %>%
  rbind(Scs) %>%
  rbind(Wat) %>% 
  filter(Scenario %in% c("SSP2_CM_NoCC")) %>%
  filter(!YEMF %in% c("2005","2010","2020"))%>%
  filter(VEMF %in% c("Red_Cos_AFO_Agr_Liv_Ent_Fer_Bre","Red_Cos_AFO_Agr_Liv_Ent_Fer_Fee","Red_Cos_AFO_Agr_Liv_Man_Man_Cad","Red_Cos_AFO_Agr_Liv_Man_Man_And",
                     "Red_Cos_AFO_Agr_Liv_Man_Man_Cfl","Red_Cos_AFO_Agr_Liv_Man_Man_Adc","Red_Cos_AFO_Agr_Liv_Man_Man_Ams","Red_Cos_AFO_Agr_Ric_Res",
                     "Red_Cos_AFO_Agr_Man_Soi_Fer","Red_Cos_AFO_Agr_Man_Soi_Res","Red_Cos_AFO_Agr_Man_Soi_Slo","Red_Cos_AFO_Agr_Man_Soi_Nin",
                     "Red_Cos_AFO_Lan_Pla","Red_Cos_AFO_Lan_FPr","Red_Cos_AFO_Lan_Pff","Red_Cos_AFO_Lan_Ril",
                     "Red_Cos_AFO_Lan_Enr","Red_Cos_AFO_Lan_Agf","Red_Cos_AFO_Lan_Bch","Midseason drainage","no-tillage","Soil carbon sequestration")) %>% 
  mutate(VEMF=recode(VEMF,Red_Cos_AFO_Agr_Liv_Ent_Fer_Bre="High genetic merit",Red_Cos_AFO_Agr_Liv_Ent_Fer_Fee="Replacement of roughage with concentrates",Red_Cos_AFO_Agr_Liv_Man_Man_Cad="Covered anaerobic digesters",Red_Cos_AFO_Agr_Liv_Man_Man_And="Anaerobic Digestion-Centralised plant",
                     Red_Cos_AFO_Agr_Liv_Man_Man_Cfl="Dome digester",Red_Cos_AFO_Agr_Liv_Man_Man_Adc="Aerobic decomposition",Red_Cos_AFO_Agr_Liv_Man_Man_Ams="Ammonium sulfate",Red_Cos_AFO_Agr_Ric_Res="Off-season incorporation",
                     Red_Cos_AFO_Agr_Man_Soi_Fer="High efficiency fertilizer application",Red_Cos_AFO_Agr_Man_Soi_Res="Replacing fertilizer with manure-N and residue",Red_Cos_AFO_Agr_Man_Soi_Slo="Use of slow-release type fertilizers",Red_Cos_AFO_Agr_Man_Soi_Nin="Nitrification inhibitors",
                     Red_Cos_AFO_Lan_Pla="Afforestation",Red_Cos_AFO_Lan_FPr="Forest protection",Red_Cos_AFO_Lan_Pff="Prevention of forest fire","Red_Cos_AFO_Lan_Ril"="Reduced impact logging",
                     Red_Cos_AFO_Lan_Enr="Enhanced natural regeneration",Red_Cos_AFO_Lan_Agf="Agroforestry",Red_Cos_AFO_Lan_Bch="Biochar"))%>% 
  mutate(main = case_when(
    VEMF == "Afforestation" ~ "CO2-LULUCF",
    VEMF == "Forest protection" ~ "CO2-LULUCF",
    VEMF == "Reduced impact logging" ~ "CO2-LULUCF",
    VEMF == "Enhanced natural regeneration" ~ "CO2-LULUCF",
    VEMF == "Prevention of forest fire" ~ "CO2-LULUCF",
    VEMF == "Agroforestry" ~ "CO2-LULUCF",
    VEMF == "Biochar" ~ "CO2-LULUCF",
    VEMF == "Soil carbon sequestration" ~ "CO2-LULUCF",
    VEMF == "High genetic merit" ~ "CH4-Enteric fermentation",
    VEMF == "Replacement of roughage with concentrates" ~ "CH4-Enteric fermentation",
    VEMF == "Covered anaerobic digesters" ~ "CH4-Manure management",
    VEMF == "Anaerobic Digestion-Centralised plant" ~ "CH4-Manure management",
    VEMF == "Dome digester" ~ "CH4-Manure management",
    VEMF == "Aerobic decomposition" ~ "CH4-Manure management",
    VEMF == "Ammonium sulfate" ~ "CH4-Rice cultivation",
    VEMF == "Midseason drainage" ~ "CH4-Rice cultivation",
    VEMF == "Off-season incorporation" ~ "CH4-Rice cultivation",
    VEMF == "no-tillage" ~ "N2O-Soil management ",
    VEMF == "High efficiency fertilizer application" ~ "N2O-Soil management",
    VEMF == "Replacing fertilizer with manure-N and residue" ~ "N2O-Soil management",
    VEMF == "Use of slow-release type fertilizers" ~ "N2O-Soil management",
    VEMF == "Nitrification inhibitors" ~ "N2O-Soil management"))%>%  
  mutate(IAMC_templatePlus = ifelse(IAMC_templatePlus < 0, -IAMC_templatePlus, IAMC_templatePlus))%>% 
  filter(!is.na(IAMC_templatePlus)) %>% 
  rename(Cost=IAMC_templatePlus)

#Area
df_set_area <- Load %>%
  filter(Scenario %in% c("SSP2_CM_NoCC")) %>%
  filter(!YEMF %in% c("2005"))%>%
  filter(VEMF %in% c("Emi_Red_CO2_AFO_Lan_Pla","Emi_Red_CO2_AFO_Lan_FPr","Emi_Red_CO2_AFO_Lan_Pff","Emi_Red_CO2_AFO_Lan_Ril","Emi_Red_CO2_AFO_Lan_Enr","Emi_Red_CO2_AFO_Lan_Agf","Emi_Red_CO2_AFO_Lan_Bch","Emi_Red_CO2_AFO_Lan_Scs"))%>%
  mutate(VEMF=recode(VEMF,Emi_Red_CO2_AFO_Lan_Pla="植林",Emi_Red_CO2_AFO_Lan_FPr="森林保護",Emi_Red_CO2_AFO_Lan_Pff="Prevention of forest fire",Emi_Red_CO2_AFO_Lan_Ril="環境負荷の少ない伐採",
                     Emi_Red_CO2_AFO_Lan_Enr="自然再生の強化",Emi_Red_CO2_AFO_Lan_Agf="アグロフォレストリー",Emi_Red_CO2_AFO_Lan_Bch="バイオ炭",Emi_Red_CO2_AFO_Lan_Scs="土壌炭素隔離"))

#------GraphSET-----------------------------------------------------------------------------------------------
theme <- theme(
  plot.title = element_blank(),
  axis.text.x = element_text(size = 16, color = "black", angle = 45, hjust = 1),
  axis.text.y = element_text(size = 16, color = "black"),
  axis.title.x = element_blank(),axis.title.y = element_text(size = 22),
  strip.text.x = element_text(size = 17.5),strip.text.y = element_text(size = 20),
  legend.text = element_text(size = 20,margin = margin(t = 5, b = 5)),legend.position = "right",
  legend.title = element_blank(),legend.spacing.y = unit(1, "cm"),
  panel.grid.minor = element_line(color = NA),
  axis.line = element_line(colour = "black"),
  panel.background = element_rect(fill = "white"),
  panel.grid.major = element_blank(),
  strip.background = element_rect(fill = "white", colour = "white")
)

theme2 <- theme(
  plot.title = element_blank(), 
  axis.text.x =  element_blank(), axis.text.y = element_blank(), 
  axis.title.x = element_blank(), element_blank(),
  strip.text.x = element_text(size = 10),legend.text = element_text(size =12),
  legend.position = c(0.1, 0.2),legend.title = element_text(size =12.75,margin = margin(b = 10)),
  panel.grid.minor = element_line(color = NA), panel.grid.major = element_blank(),
  strip.background = element_rect(fill="white", colour="white"),axis.ticks = element_blank(),
  panel.border = element_blank(),plot.margin = margin(t = 1, r = 1, b = 1, l = 1)
)
theme3 <- theme(
  plot.title = element_text(size = 20), plot.tag=element_text(size = 18),
  axis.text.x = element_text(size = 16,color="black",angle = 45, hjust = 1), axis.text.y = element_text(size = 18,color="black"), 
  axis.title.x = element_blank(), axis.title.y = element_blank(),
  strip.text.x = element_text(size = 17.5),legend.text = element_text(size =22),
  legend.position = "none",legend.title = element_blank(),
  panel.grid.minor = element_line(color = NA), axis.line = element_line(colour="black"),
  panel.background = element_rect(fill = "white"),panel.grid.major = element_blank(),
  strip.background = element_rect(fill="white", colour="white")
)

mutate(sourse = case_when(
  main == "Enteric fermentation mitigation" ~ "Agriculture(other)",
  main == "Manure management mitigation" ~ "Agriculture(other)",
  main == "Rice cultivation mitigation" ~ "Agriculture(other)",
  main == "Soil-based mitigation" ~ "Agriculture(other)",
  main == "CDR" ~ "CDR",
  main == "LULUCF(other)" ~ "LULUCF(other)"))

color_bar1<- c("Enteric fermentation mitigation" = "#FFA040","Manure management mitigation" = "#F48FB1","Rice cultivation mitigation" = "#FFEE58",
               "Soil-based mitigation" = "#CE93D8","CDR" = "#A5D6A7","LULUCF(other)" = "#90CAF9")

color_bar_2 <- c(
  "Afforestation" = "#66c2a5",                # 緑青
  "Reforestation" = "#8da0cb",              # ラベンダーブルー
  "Forest protection" = "#1b7837",            # 濃緑
  "Prevention of forest fire" = "#e41a1c",     # 赤（警戒色）
  "Reduced impact logging" = "#a65628", # 茶色
  "Enhanced natural regeneration" = "#4daf4a",      # 明るい緑
  
  "Agroforestry" = "#bf812d", # 緑青（植林と同系色）
  "Biochar" = "#b3b3b3",              # 中間グレー（炭）
  "Soil carbon sequestration" = "#a6d854",          # 黄緑（自然的）
  
  "High genetic merit" = "#fc8d62", # オレンジ
  "Replacement of roughage with concentrates"="#A52A2A",
  #"Covered anaerobic digesters"="lightgreen",
  "Aerobic decomposition" = "#e78ac3",              # ピンク
  "Ammonium sulfate" = "#80b1d3",  # 明るい水色
  
  "Midseason drainage" = "#b3de69", # ライトグリーン（農業）
  "no-tillage" = "#ffd92f",         # 黄色
  "High efficiency fertilizer application"="#984ea3",
  "Replacing fertilizer with manure-N and residue" = "#e5c494", # 薄茶色
  "Nitrification inhibitors" = "#377eb8"       # 青
)

color_bar3 <- c("Enteric fermentation"="lightsalmon","Manure management"="darkolivegreen3","Rice cultivation"="peru","Soil management"="lightskyblue3",
                "Biomass carbon sequestration"="forestgreen","Forest fire"="#d94801","Land use change"="#FFE082")

color_bar4 <- c("AFOLUB"="lightsalmon","FAOSTAT"="grey60")

color_bar5 <- c("CDR"="#A5D6A7","LULUCF(other)"="#90CAF9","Agriculture(other)"="#F4B400")

color_bar6 <- c(
  "Afforestation" = "#4C9A2A",
  "Agroforestry" = "#E39C3E",
  "Biochar" = "#5E5E5E",
  "Soil carbon sequestration" = "#C2A878"
)

#------Grobal/Region-----------------------------------------------------------------------------------------------
df_tech_R5 <- df_set_red %>% 
  filter(REMF %in% c("World","R5REF","R5LAM","R5ASIA","R5OECD90+EU","R5MAF")) %>% 
  mutate(REMF=recode(REMF,R5REF="CIS",R5LAM="Latin America",R5ASIA="Asia",R5MAF="Africa/Middle East","R5OECD90+EU"="OECD/EU"))
df_tech_R5_2100 <- filter(df_tech_R5, YEMF %in% c("2100"))

color_bar_2a <- c(
  "【CDR】" = NA,
  "【Agriculture(other)】" = NA,
  "【LULUCF(other)】" = NA,
  color_bar_2
)

legend_order <- c(
  "【Agriculture(other)】",
  "High genetic merit",
  "Replacement of roughage with concentrates",
  "Aerobic decomposition",
  "Ammonium sulfate",
  "Midseason drainage",
  "no-tillage",
  "High efficiency fertilizer application",
  "Replacing fertilizer with manure-N and residue",
  "Nitrification inhibitors",
  
  "【LULUCF(other)】",
  "Forest protection",
  "Reduced impact logging",
  "Prevention of forest fire",
  "Enhanced natural regeneration",
  
  "【CDR】",
  "Afforestation",
  "Agroforestry",
  "Biochar",
  "Soil carbon sequestration"
)

dummy_rows <- data.frame(
  main = NA,
  IAMC_templatePlus = NA,
  sourse = NA,
  VEMF = c("【Agriculture(other)】", "【LULUCF(other)】","【CDR】")
)

df_tech_plot <- bind_rows(df_tech_R5_2100, dummy_rows)
df_tech_plot$VEMF <- factor(df_tech_plot$VEMF, levels = legend_order)
df_tech_plot <-df_tech_plot %>% 
  mutate(REMF = factor(REMF, levels = c("World","OECD/EU","Asia","Africa/Middle East","Latin America","CIS"))) %>%
  mutate(sourse = factor(sourse, levels = c("Agriculture(other)","LULUCF(other)", "CDR")))

g1 <- 
  ggplot() +
  geom_bar(data = subset(df_tech_plot, !is.na(IAMC_templatePlus)),aes(x=sourse,y=IAMC_templatePlus/1000,fill=VEMF),stat = "identity",width = 0.8,position = "stack",color="black",size = 0.15)+
  labs(tag = "(b)",, x="", y = expression(paste('Reduction potential (Gt',{CO[2]},'eq/yr)',seq="")))+
  facet_wrap(~REMF, nrow = 2, scales = "free_y")+
  theme_bw()+
  scale_x_discrete(
    labels = c(
      "Agriculture(other)" = "Agriculture\n(other)",
      "LULUCF(other)" = "LULUCF\n(other)",
      "CDR" = "CDR"
    ))+
  scale_fill_manual(
    values = color_bar_2a,
    breaks = legend_order,
    drop = FALSE,
    labels = function(x) str_wrap(x, width = 25.5)
  )+
  theme(plot.title = element_blank(),plot.tag=element_text(size = 16),
        axis.text.x = element_text(size = 16, color = "black", angle = 45, hjust = 1),
        axis.text.y = element_text(size = 16, color = "black"),
        axis.title.x = element_blank(),axis.title.y = element_text(size = 20),
        strip.text.x = element_text(size = 17.5),strip.text.y = element_text(size = 20),
        legend.text = element_text(size = 16,margin = margin(t = 5, b = 5)),legend.position = "right",
        legend.title = element_blank(),legend.spacing.y = unit(1.5, "cm"),
        panel.grid.minor = element_line(color = NA),
        axis.line = element_line(colour = "black"),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),
        strip.background = element_rect(fill = "white", colour = "white"))
plot(g1)

df_GL <- df_tech_R5 %>% 
  filter(REMF %in% c("World"))%>%
  group_by(REMF,YEMF,sourse) %>%
  summarize(
    IAMC_templatePlus = sum(IAMC_templatePlus)
  ) %>% 
  filter(YEMF %in% c("2030","2050","2100"))

g2 <- df_GL %>%
  mutate(sourse = factor(sourse, levels = c("Agriculture(other)","LULUCF(other)","CDR"))) %>%
  ggplot() +
  geom_bar(aes(x=YEMF,y=IAMC_templatePlus/1000,fill=sourse),stat = "identity",position = position_stack(reverse = TRUE))+
  #facet_wrap(~REMF, nrow = 5, scales = "free_y")+
  #annotate("text", x = -Inf, y = Inf, label = "(b)", hjust = -0.2, vjust = 1.5, size = 5)
  labs(tag = "(a)", x="", y = expression(paste('Reduction potential (Gt',{CO[2]},'eq/yr)',seq="")))+
  theme_bw()+
  scale_fill_manual(values = color_bar5,
                    labels = c(
                      "Agriculture\n(other)",
                      "LULUCF\n(other)",
                      "CDR"
                      
                    ))+
  theme(plot.title = element_blank(),plot.tag=element_text(size = 16),
        axis.text.x = element_text(size = 16, color = "black", angle = 45, hjust = 1),
        axis.text.y = element_text(size = 16, color = "black"),
        axis.title.x = element_blank(),axis.title.y = element_text(size = 20),
        strip.text.x = element_text(size = 17.5),strip.text.y = element_text(size = 20),legend.text = element_text(size =16),
        legend.position =  c(0.250, 0.875),legend.title = element_blank(),
        panel.grid.minor = element_line(color = NA), 
        axis.line = element_blank(),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),axis.ticks = element_blank(),
        strip.background = element_rect(fill="white", colour="white"))
plot(g2)

p1 <-(g2 | g1) + plot_layout(widths = c(0.85, 2), heights = c(1, 1))
plot(p1)
ggsave(file = "../../output/Paper/世界全体.png", plot=p1, width = 16, height = 8.5)


#------Country-----------------------------------------------------------------------------------------------
df_TOP_R50 <- df_set_red_re %>%
  filter((YEMF %in% c("2100"))) %>% 
  group_by(Scenario,REMF,YEMF) %>%
  summarize(
    IAMC_templatePlus = sum(IAMC_templatePlus)
  ) %>%
  arrange(desc(IAMC_templatePlus)) %>%
  head(50) %>% 
  pull(REMF)
df_red_R50 <- df_set_red_re %>%
  filter(REMF %in% df_TOP_R50) %>% 
  group_by(REMF,YEMF,sourse) %>%
  summarize(
    IAMC_templatePlus = sum(IAMC_templatePlus)
  ) %>% 
  filter(YEMF %in% c("2100"))
df_red_R50_rename <- df_red_R50 %>%
  mutate(REMF = recode(REMF,
                       "IND" = "India", "USA" = "United States", "BRA" = "Brazil", "CHN" = "China", "PAK" = "Pakistan",
                       "CAN" = "Canada", "RUS" = "Russia", "NGA" = "Nigeria", "AUS" = "Australia", "ETH" = "Ethiopia",
                       "BGD" = "Bangladesh", "ARG" = "Argentina", "TZA" = "Tanzania", "IDN" = "Indonesia", "KEN" = "Kenya",
                       "MEX" = "Mexico", "ZAF" = "South Africa", "IRN" = "Iran", "TCD" = "Chad", "MLI" = "Mali",
                       "SOM" = "Somalia", "COL" = "Colombia", "TUR" = "Turkey", "FRA" = "France", "UGA" = "Uganda",
                       "MDG" = "Madagascar", "THA" = "Thailand", "MMR" = "Myanmar", "VNM" = "Vietnam", "DEU" = "Germany",
                       "NZL" = "New Zealand", "KAZ" = "Kazakhstan", "NPL" = "Nepal", "BFA" = "Burkina Faso", "NER" = "Niger",
                       "COD" = "Congo,DR", "ESP" = "Spain", "AFG" = "Afghanistan", "UKR" = "Ukraine", "DZA" = "Algeria",
                       "PHL" = "Philippines", "VEN" = "Venezuela", "PER" = "Peru", "CMR" = "Cameroon", "EGY" = "Egypt",
                       "ZWE" = "Zimbabwe", "GBR" = "United Kingdom", "POL" = "Poland", "ITA" = "Italy", "BOL" = "Bolivia"
  ))

df_red_R50_sum <- df_red_R50 %>%
  group_by(REMF,YEMF) %>%
  summarize(
    IAMC_templatePlus = sum(IAMC_templatePlus)
  )

world_set <- ne_countries(scale = "medium", returnclass = "sf")
world <- world_set %>%
  filter(name != "Antarctica", name != "Greenland")
world_data_2100 <- world %>%
  left_join(df_red_R50_sum, by = c("iso_a3_eh" = "REMF"))
world_data_pop <- world_data_2100[!is.na(world_data_2100$pop_est), ]
df_redcap_R50<- world_data_pop %>% 
  filter(pop_est != 0) %>% 
  filter(!is.na(IAMC_templatePlus))%>%
  group_by(iso_a3_eh) %>%
  summarize(Value = sum((IAMC_templatePlus)*1000000)/sum((pop_est)))

g3 <- df_red_R50_rename %>%
  mutate(sourse = factor(sourse, levels = c("Agriculture(other)","LULUCF(other)","CDR"))) %>%
  mutate(REMF = factor(REMF, levels = c("Bolivia","Italy","Poland","United Kingdom","Zimbabwe",
                                        "Egypt","Cameroon","Peru","Venezuela","Philippines",
                                        "Algeria","Ukraine","Afghanistan","Spain","Congo,DR",
                                        "Niger","Burkina Faso","Nepal","Kazakhstan","New Zealand",
                                        "Germany","Vietnam","Myanmar","Thailand","Madagascar",
                                        "Uganda","France","Turkey","Colombia","Somalia",
                                        "Mali","Chad","Iran","South Africa","Mexico",
                                        "Kenya","Indonesia","Tanzania","Argentina","Bangladesh",
                                        "Ethiopia","Australia","Nigeria","Russia","Canada",
                                        "Pakistan","China","Brazil","United States","India"))) %>%
  ggplot() +
  geom_bar(aes(x=REMF,y=IAMC_templatePlus,fill=sourse),stat = "identity",width = 0.8,position = position_stack(reverse = TRUE))+
  coord_flip() +
  labs(title = "", x="", y = expression(paste('Mitigation potential (Mt',{CO[2]},'eq/yr)',seq="")))+
  theme_bw()+
  scale_fill_manual(values = color_bar5)+
  scale_x_discrete(labels = function(x) str_wrap(x, width = 18.5)) +
  theme(plot.title = element_blank(),plot.tag=element_blank(),
        axis.text.x = element_text(size = 16, color = "black"),
        axis.text.y = element_text(size = 16, color = "black",hjust = 0.5,margin = margin(r = 10)),
        axis.title.x =element_text(size=20),axis.title.y = element_blank(),
        strip.text.x = element_text(size = 17.5),strip.text.y = element_text(size = 20),
        legend.text = element_text(size =17.5),legend.position = c(0.75, 0.075),legend.title = element_blank(),
        panel.grid.minor = element_line(color = NA), 
        axis.line = element_line(colour="black"),axis.ticks.y = element_blank() ,
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),
        strip.background = element_rect(fill="white", colour="white"),plot.margin = margin(0, 0, 0, 0))
plot(g3)

g4 <- df_redcap_R50 %>%
  mutate(iso_a3_eh = factor(iso_a3_eh, levels = c("BOL","ITA","POL","GBR","ZWE","EGY","CMR","PER","VEN","PHL",
                                                  "DZA","UKR","AFG","ESP","COD","NER","BFA","NPL","KAZ","NZL",
                                                  "DEU","VNM","MMR","THA","MDG","UGA","FRA","TUR","COL","SOM",
                                                  "MLI","TCD","IRN","ZAF","MEX","KEN","IDN","TZA","ARG","BGD",
                                                  "ETH","AUS","NGA","RUS","CAN","PAK","CHN","BRA","USA","IND"))) %>%
  ggplot(aes(y = iso_a3_eh, x = Value, fill = iso_a3_eh)) +
  geom_bar(stat = "identity", position = "stack", width = 0.8,fill="grey50") +
  labs(title = "", x=expression(paste('Mitigation intensity (t',{CO[2]},'eq/cap/yr)',seq="")), y = "")+
  theme_bw()+
  scale_x_continuous(labels = function(x) scales::comma(abs(x)))+
  scale_x_reverse()+
  theme(plot.title = element_blank(),plot.tag=element_blank(),
        axis.text.x = element_text(size = 16, color = "black"),
        axis.text.y = element_blank(),
        axis.title.x = element_text(size=20), axis.title.y = element_blank(),axis.ticks.y =element_blank(),
        strip.text.x = element_text(size = 17.5),strip.text.y = element_text(size = 20),
        legend.text =element_blank(),legend.position = "none",legend.title = element_blank(),
        panel.grid.minor = element_line(color = NA), 
        axis.line = element_line(colour="black"),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),
        strip.background = element_rect(fill="white", colour="white"),plot.margin = margin(0, 0, 0, 0))+
  guides(fill= guide_legend(nrow = 2))
plot(g4)

p2 <- (g4 |plot_spacer() |  g3)+ plot_layout(widths = c(1,  0.00001, 1))
plot(p2)
ggsave(file = "../../output/Paper/County50.png", plot=p2,width = 15.50, height = 11.50)

df_red_R50_ch <- df_set_red_re %>%
  filter(REMF %in% df_TOP_R50) %>% 
  group_by(REMF,YEMF,main) %>%
  summarize(
    IAMC_templatePlus = sum(IAMC_templatePlus)
  )
df_red_R50_ch_rename <- df_red_R50_ch %>%
  mutate(REMF = recode(REMF,
                       "IND" = "India", "USA" = "United States", "BRA" = "Brazil", "CHN" = "China", "PAK" = "Pakistan",
                       "CAN" = "Canada", "RUS" = "Russia", "NGA" = "Nigeria", "AUS" = "Australia", "ETH" = "Ethiopia",
                       "BGD" = "Bangladesh", "ARG" = "Argentina", "TZA" = "Tanzania", "IDN" = "Indonesia", "KEN" = "Kenya",
                       "MEX" = "Mexico", "ZAF" = "South Africa", "IRN" = "Iran", "TCD" = "Chad", "MLI" = "Mali",
                       "SOM" = "Somalia", "COL" = "Colombia", "TUR" = "Turkey", "FRA" = "France", "UGA" = "Uganda",
                       "MDG" = "Madagascar", "THA" = "Thailand", "MMR" = "Myanmar", "VNM" = "Vietnam", "DEU" = "Germany",
                       "NZL" = "New Zealand", "KAZ" = "Kazakhstan", "NPL" = "Nepal", "BFA" = "Burkina Faso", "NER" = "Niger",
                       "COD" = "Congo,DR", "ESP" = "Spain", "AFG" = "Afghanistan", "UKR" = "Ukraine", "DZA" = "Algeria",
                       "PHL" = "Philippines", "VEN" = "Venezuela", "PER" = "Peru", "CMR" = "Cameroon", "EGY" = "Egypt",
                       "ZWE" = "Zimbabwe", "GBR" = "United Kingdom", "POL" = "Poland", "ITA" = "Italy", "BOL" = "Bolivia"
  ))

g5 <- df_red_R50_ch_rename %>%
  mutate(REMF = factor(REMF, levels = c("India","United States","Brazil","China","Pakistan",
                                          "Canada","Russia","Nigeria","Australia","Ethiopia",
                                          "Bangladesh","Argentina","Tanzania","Indonesia","Kenya",
                                          "Mexico","South Africa","Iran","Chad","Mali",
                                          "Somalia","Colombia","Turkey","France","Uganda",
                                          "Madagascar","Thailand","Myanmar","Vietnam","Germany",
                                          "New Zealand","Kazakhstan","Nepal","Burkina Faso","Niger",
                                          "Congo,DR","Spain","Afghanistan","Ukraine","Algeria",
                                          "Philippines","Venezuela","Peru","Cameroon","Egypt",
                                          "Zimbabwe","United Kingdom","Poland","Italy","Bolivia"))) %>%
  mutate(main = factor(main, levels = c("Enteric fermentation mitigation", "Manure management mitigation", "Rice cultivation mitigation","Soil-based mitigation","LULUCF(other)","CDR"))) %>%
  ggplot() +
  geom_bar(aes(x=YEMF,y=IAMC_templatePlus,fill=main),stat = "identity",color="black",size = 0.15,position = position_stack(reverse = TRUE))+
  labs(title = "",x="Year", y = expression(paste('Reduction potential (Mt',{CO[2]},'eq/yr)',seq="")))+
  facet_wrap(~REMF, ncol = 5, scales = "free_y")+
  theme_bw()+
  scale_fill_manual(values = color_bar1)+
  theme(plot.title = element_blank(),
        axis.text.x = element_text(size = 16,color="black",angle = 45, hjust = 1), axis.text.y = element_text(size = 16,color="black"), 
        axis.title.x = element_text(size=20), axis.title.y = element_text(size=20),
        strip.text.x = element_text(size = 17),strip.text.y = element_text(size = 17),legend.text = element_text(size =22),
        legend.position = "bottom",legend.title = element_blank(),
        panel.grid.minor = element_line(color = NA), 
        axis.line = element_line(colour="black"),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),
        strip.background = element_rect(fill="white", colour="white"))+
  guides(fill = guide_legend(nrow = 2))+
  xlab(NULL)
plot(g5)

ggsave(file = "../../output/Paper/CountryChange_50.png", plot=g5, width = 16, height = 17)

#------CDR-----------------------------------------------------------------------------------------------
df_afr<- df_set_red_re %>%
  filter(VEMF %in% c("Afforestation")) %>%
  filter(YEMF %in% c("2100"))
df_agf <- df_set_red_re %>%
  filter(VEMF %in% c("Agroforestry")) %>%
  filter(YEMF %in% c("2100"))
df_bch <- df_set_red_re %>%
  filter(VEMF %in% c("Biochar")) %>%
  filter(YEMF %in% c("2100"))
df_soc<- df_set_red_re %>%
  filter(VEMF %in% c("Soil carbon sequestration")) %>%
  filter(YEMF %in% c("2100"))

world_data_agf <- world %>%
  left_join(df_agf, by = c("iso_a3_eh" = "REMF"))
world_data_bch <- world %>%
  left_join(df_bch, by = c("iso_a3_eh" = "REMF"))
world_data_soc <- world %>%
  left_join(df_soc, by = c("iso_a3_eh" = "REMF"))
world_data_afr <- world %>%
  left_join(df_afr, by = c("iso_a3_eh" = "REMF"))

world_agf_na <- world_data_agf %>% 
  filter(is.na(IAMC_templatePlus))
world_agf_with_data <- world_data_agf %>% 
  filter(!is.na(IAMC_templatePlus))

world_bch_na <- world_data_bch %>% 
  filter(is.na(IAMC_templatePlus))
world_bch_with_data <- world_data_bch %>% 
  filter(!is.na(IAMC_templatePlus))

world_soc_na <- world_data_soc %>% 
  filter(is.na(IAMC_templatePlus))
world_soc_with_data <- world_data_soc %>% 
  filter(!is.na(IAMC_templatePlus))

world_afr_na <- world_data_afr %>% 
  filter(is.na(IAMC_templatePlus))
world_afr_with_data <- world_data_afr %>% 
  filter(!is.na(IAMC_templatePlus))

g6<-
  ggplot() +
  geom_sf(data = world_afr_with_data, aes(fill = IAMC_templatePlus), color = "black") +
  geom_sf(data = world_afr_na, fill = "white", color = "black", size = 0.4) +
  scale_fill_gradient(name = expression(paste('Potential (Mt',{CO[2]},'eq/yr)',seq="")),low = "#f7fcf5", high = "#4c762e") +
  coord_sf(expand = FALSE) +
  theme_bw()+
  labs(tag = "(a)")+
  guides(fill = guide_colorbar(barwidth = 1.1, barheight = 5.1))+
  theme(plot.title = element_blank(), 
        axis.text.x =  element_blank(), axis.text.y = element_blank(), 
        axis.title.x = element_blank(), element_blank(),
        strip.text.x = element_text(size = 10),legend.text = element_text(size =10.5),
        legend.position = c(0.08, 0.275),legend.title = element_text(size =11,margin = margin(b = 10)),
        panel.grid.minor = element_line(color = NA), 
        #axis.line = element_line(colour="black"),
        #panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),plot.background = element_rect(color = "black", size = 1),
        strip.background = element_rect(fill="white", colour="white"),axis.ticks = element_blank(),
        panel.border = element_blank())
plot(g6)

g7<-
  ggplot() +
  geom_sf(data = world_agf_with_data, aes(fill = IAMC_templatePlus), color = "black") +
  geom_sf(data = world_agf_na, fill = "white", color = "black", size = 0.4) +
  scale_fill_gradient(name = expression(paste('Potential (Mt',{CO[2]},'eq/yr)',seq="")),low = "#FFF1D6", high = "#B76516") +
  coord_sf(expand = FALSE) +
  theme_bw()+
  labs(tag = "(b)")+
  guides(fill = guide_colorbar(barwidth = 1.1, barheight = 5.1))+
  theme(plot.title = element_blank(), 
        axis.text.x =  element_blank(), axis.text.y = element_blank(), 
        axis.title.x = element_blank(), element_blank(),
        strip.text.x = element_text(size = 10),legend.text = element_text(size =10.5),
        legend.position = c(0.08, 0.275),legend.title = element_text(size =11,margin = margin(b = 10)),
        panel.grid.minor = element_line(color = NA), 
        #axis.line = element_line(colour="black"),
        #panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),plot.background = element_rect(color = "black", size = 1),
        strip.background = element_rect(fill="white", colour="white"),axis.ticks = element_blank(),
        panel.border = element_blank())
plot(g7)

g8<-
  ggplot() +
  geom_sf(data = world_bch_with_data, aes(fill = IAMC_templatePlus), color = "black") +
  geom_sf(data = world_bch_na, fill = "white", color = "black", size = 0.4) +
  scale_fill_gradient(name = expression(paste('Potential (Mt',{CO[2]},'eq/yr)',seq="")),low = "#f0f0f0", high = "#4d4d4d") +
  coord_sf(expand = FALSE) +
  theme_bw()+
  labs(tag = "(c)")+
  guides(fill = guide_colorbar(barwidth = 1.1, barheight = 5.1))+
  theme(plot.title = element_blank(), 
        axis.text.x =  element_blank(), axis.text.y = element_blank(), 
        axis.title.x = element_blank(), element_blank(),
        strip.text.x = element_text(size = 10),legend.text = element_text(size =10.5),
        legend.position = c(0.08, 0.275),legend.title = element_text(size =11,margin = margin(b = 10)),
        panel.grid.minor = element_line(color = NA), 
        #axis.line = element_line(colour="black"),
        #panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),plot.background = element_rect(color = "black", size = 1),
        strip.background = element_rect(fill="white", colour="white"),axis.ticks = element_blank(),
        panel.border = element_blank())
plot(g8)

g9<-
  ggplot() +
  geom_sf(data = world_soc_with_data, aes(fill = IAMC_templatePlus), color = "black") +
  #geom_sf(data = world_soc_na, fill = "white", color = "black", size = 0.4) +
  geom_sf_pattern(data = world_soc_na,
    fill = "white", color = "grey40", size = 0.4, pattern = "stripe",pattern_angle = 45,
    pattern_density = 0.1,pattern_spacing = 0.01)+
  scale_fill_gradient(name = expression(paste('Potential (Mt',{CO[2]},'eq/yr)',seq="")),low = "#FBF8F1", high = "#6E5A2E") +
  coord_sf(expand = FALSE) +
  theme_bw()+
  labs(tag = "(d)")+
  guides(fill = guide_colorbar(barwidth = 1.1, barheight = 5.1))+
  theme(plot.title = element_blank(), 
        axis.text.x =  element_blank(), axis.text.y = element_blank(), 
        axis.title.x = element_blank(), element_blank(),
        strip.text.x = element_text(size = 10),legend.text = element_text(size =10.5),
        legend.position = c(0.08, 0.275),legend.title = element_text(size =11,margin = margin(b = 10)),
        panel.grid.minor = element_line(color = NA), 
        #axis.line = element_line(colour="black"),
        #panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),plot.background = element_rect(color = "black", size = 1),
        strip.background = element_rect(fill="white", colour="white"),axis.ticks = element_blank(),
        panel.border = element_blank())
plot(g9)

p3 <- ((g6|g7)/(g8|g9)) + plot_layout(widths = c(1, 1), heights = c(1, 1))
plot(p3)
ggsave(file = "../../output/paper/CDR.png", plot=p3,width = 14.5, height = 6.65)

df_CDR_cum <- df_set_red %>%
  filter(VEMF %in% c("Afforestation", "Agroforestry","Biochar","Soil carbon sequestration"))%>%
  filter(REMF %in% c("R5REF","R5LAM","R5ASIA","R5OECD90+EU","R5MAF")) %>% 
  mutate(YEMF = as.numeric(as.character(YEMF))) %>% 
  mutate(REMF=recode(REMF,R5REF="CIS",R5LAM="Latin America",R5ASIA="Asia",R5MAF="Africa/Middle East","R5OECD90+EU"="OECD/EU"))

years  <-
  seq(min(df_CDR_cum$YEMF), max(df_CDR_cum$YEMF), by = 1)

df_full <- df_CDR_cum %>%
  group_by(VEMF,REMF,Scenario) %>%
  complete(YEMF = years) %>%
  arrange(VEMF,REMF,YEMF)

# ③ 線形補完
df_CDR_cum2 <- df_full %>%
  group_by(VEMF,REMF,Scenario) %>%
  mutate(IAMC_templatePlus = zoo::na.approx(IAMC_templatePlus, YEMF, na.rm = FALSE)) %>%
  mutate(IAMC_templatePlus = if_else(is.na(IAMC_templatePlus), 0, IAMC_templatePlus)) %>% 
  ungroup() %>% 
  group_by(VEMF,REMF,Scenario) %>%
  summarise(IAMC_templatePlus = sum(IAMC_templatePlus))

df_CDR_cum2_sum <- df_CDR_cum2 %>%
  #filter(VEMF %in% c("植林")) %>% 
  group_by(Scenario,REMF) %>% 
  summarise(IAMC_templatePlus = sum(IAMC_templatePlus))

g10 <- df_CDR_cum2 %>%
  mutate(REMF = factor(REMF, levels = c("OECD/EU","Asia","Africa/Middle East","Latin America","CIS"))) %>%
  mutate(VEMF = factor(VEMF, levels = c("Afforestation", "Agroforestry","Biochar","Soil carbon sequestration"))) %>%
  ggplot() +
  geom_bar(aes(x=REMF,y=IAMC_templatePlus/1000,fill=VEMF),stat = "identity",position=position_stack(reverse = TRUE),width = 0.8,color="black",size = 0.15)+
  labs(title = "",tag = "", x="", y = expression(paste('2030-2100 Reduction potential (Gt',{CO[2]},'eq)',seq="")))+
  theme_bw()+
  scale_fill_manual(values = color_bar6) +
  theme(plot.title = element_blank(), 
        axis.text.x = element_text(size = 16,color="black"), axis.text.y = element_text(size = 16,color="black"), 
        axis.title.x = element_blank(), axis.title.y = element_text(size=18),
        strip.text.x = element_text(size = 14.5),legend.text = element_text(size =16.75),
        legend.position = "right",legend.title = element_blank(),
        panel.grid.minor = element_line(color = NA), 
        axis.line = element_line(colour="black"),plot.tag =element_blank(),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),
        strip.background = element_rect(fill="white", colour="white"))
plot(g10)

ggsave(file = "../../output/Paper/CDR_cum_R5.png", plot=g10, width = 12.75, height = 5.85)

df_CDR <- df_set_red_re %>%
  filter(VEMF %in% c("Afforestation", "Agroforestry","Biochar","Soil carbon sequestration")) %>%
  group_by(Scenario,REMF,YEMF) %>%
  summarise(
    IAMC_templatePlus = sum(IAMC_templatePlus, na.rm = TRUE)
  ) %>%
  mutate(VEMF = "CDR")

df_CDR_top50 <- df_CDR %>%
  filter((YEMF %in% c("2100"))) %>% 
  #filter(!(REMF %in% c("XE25","XER","XOC","XSA","XSE","XLM","XNF","XAF","CIS","XME","R5REF","R5LAM","R5ASIA","R5OECD90+EU","R5MAF","World"))) %>% 
  group_by(Scenario,VEMF,YEMF) %>%
  arrange(desc(IAMC_templatePlus)) %>%
  head(50)%>% 
  pull(REMF)

df_CDR_top50_2 <- df_set_red_re %>%
  filter(REMF %in% df_CDR_top50) %>% 
  filter(VEMF %in% c("Afforestation", "Agroforestry","Biochar","Soil carbon sequestration")) %>%
  filter(YEMF %in% c("2100"))%>%
  mutate(REMF = recode(REMF,
                       "USA" = "United States",
                       "CHN" = "China",
                       "RUS" = "Russia",
                       "CAN" = "Canada",
                       "BRA" = "Brazil",
                       "IND" = "India",
                       "AUS" = "Australia",
                       "ARG" = "Argentina",
                       "KAZ" = "Kazakhstan",
                       "MEX" = "Mexico",
                       "COD" = "Congo, DR",
                       "DZA" = "Algeria",
                       "IDN" = "Indonesia",
                       "IRN" = "Iran",
                       "UKR" = "Ukraine",
                       "TCD" = "Chad",
                       "TUR" = "Turkey",
                       "FRA" = "France",
                       "ETH" = "Ethiopia",
                       "MNG" = "Mongolia",
                       "PER" = "Peru",
                       "COL" = "Colombia",
                       "BOL" = "Bolivia",
                       "LBY" = "Libya",
                       "DEU" = "Germany",
                       "PAK" = "Pakistan",
                       "VEN" = "Venezuela",
                       "AFG" = "Afghanistan",
                       "ESP" = "Spain",
                       "POL" = "Poland",
                       "ITA" = "Italy",
                       "CAF" = "CAR",
                       "NAM" = "Namibia",
                       "KEN" = "Kenya",
                       "MMR" = "Myanmar",
                       "MAR" = "Morocco",
                       "SAU" = "Saudi Arabia",
                       "THA" = "Thailand",
                       "CIV" = "Côte d'Ivoire",
                       "CMR" = "Cameroon",
                       "ZAF" = "South Africa",
                       "IRQ" = "Iraq",
                       "PHL" = "Philippines",
                       "UZB" = "Uzbekistan",
                       "ZWE" = "Zimbabwe",
                       "MDG" = "Madagascar",
                       "BGD" = "Bangladesh",
                       "GIN" = "Guinea",
                       "BLR" = "Belarus",
                       "VNM" = "Vietnam"
  ))

total2100 <- df_CDR_top50_2 %>%
  group_by(REMF) %>%
  summarise(total_value = sum(IAMC_templatePlus))
total2100 <- total2100 %>%
  mutate(x = 0, y = 0) %>% 
  mutate(REMF = factor(REMF, levels = c("United States","China","Russia","Canada","Brazil","India","Australia",
                                        "Argentina","Kazakhstan","Mexico","Congo, DR","Algeria","Indonesia",
                                        "Iran","Ukraine","Chad","Turkey","France","Ethiopia","Mongolia",
                                        "Peru","Colombia","Bolivia","Libya","Germany","Pakistan","Venezuela",
                                        "Afghanistan","Spain","Poland","Italy","CAR",
                                        "Namibia","Kenya","Myanmar","Morocco","Saudi Arabia","Thailand",
                                        "Côte d'Ivoire","Cameroon","South Africa","Iraq","Philippines",
                                        "Uzbekistan","Zimbabwe","Madagascar","Bangladesh","Guinea",
                                        "Belarus","Vietnam")))

g11 <- df_CDR_top50_2 %>%
  mutate(VEMF = factor(VEMF, levels = c("Afforestation", "Agroforestry","Biochar","Soil carbon sequestration"))) %>%
  mutate(REMF = factor(REMF, levels = c("United States","China","Russia","Canada","Brazil","India","Australia",
                                        "Argentina","Kazakhstan","Mexico","Congo, DR","Algeria","Indonesia",
                                        "Iran","Ukraine","Chad","Turkey","France","Ethiopia","Mongolia",
                                        "Peru","Colombia","Bolivia","Libya","Germany","Pakistan","Venezuela",
                                        "Afghanistan","Spain","Poland","Italy","CAR",
                                        "Namibia","Kenya","Myanmar","Morocco","Saudi Arabia","Thailand",
                                        "Côte d'Ivoire","Cameroon","South Africa","Iraq","Philippines",
                                        "Uzbekistan","Zimbabwe","Madagascar","Bangladesh","Guinea",
                                        "Belarus","Vietnam"))) %>%
  ggplot() +
  geom_bar(aes(x="",y=-IAMC_templatePlus,fill=VEMF),stat = "identity",color="black",linewidth = 0.15)+
  geom_text(data = total2100,
            aes(x = x, y = y, label = paste0(round(total_value, 1))),
            inherit.aes = FALSE,
            size = 5.00)+
  labs(title = "",x="", y = expression(paste('Reduction potential (Mt',{CO[2]},'eq/yr)',seq="")))+
  facet_wrap(~REMF, ncol  = 10, scales = "free_y")+
  coord_polar("y") +                        # 極座標で変換（y軸を使う）
  theme_bw()+
  scale_fill_manual(values = color_bar6)+
  theme(plot.title = element_blank(),
        axis.text.x = element_blank(), axis.text.y = element_text(size = 20.75,color="black"), 
        axis.title.x = element_text(size = 20.75,color="black"), axis.title.y = element_text(size=22.5),
        strip.text.x = element_text(size = 15.00),strip.text.y = element_text(size = 15.00),legend.text = element_text(size =20.75),
        legend.position = "bottom",legend.title = element_blank(),
        panel.grid.minor = element_line(color = NA), 
        axis.line = element_blank(),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),axis.ticks = element_blank(),
        strip.background = element_rect(fill="white", colour="white"))+
  #guides(fill = guide_legend(nrow = 1))+
  xlab(NULL)
plot(g11)

ggsave(file = "../../output/Paper/CDR削減内訳_2100.png", plot=g11, width = 15.85, height = 10.25, units="in", dpi=300)

#-----mac---------------------------------------------------------------------------------------------
df_mac <- full_join(df_set_red_mac, df_set_cost, by = c("REMF","YEMF","VEMF","main","Scenario"))
df_mac_R178 <- df_mac %>%
  filter(!REMF %in% c("XE25","XER","XOC","XSA","XSE","XLM","XNF","XAF","CIS","XME","R5REF","R5LAM","R5ASIA","R5OECD90+EU","R5MAF","World","BHR","BDI","GMB","PSE")) %>%
  filter(!is.na(RED))%>%
  mutate(
    Cost = as.numeric(Cost),
    RED = as.numeric(RED)
  )%>%
  group_by(REMF,VEMF,main) %>%
  mutate(unitcost = ((sum(Cost))/sum(RED)))
df_mac_R178_y <- df_mac_R178 %>%
  ungroup() %>% 
  filter(YEMF %in% c("2100","2050")) %>% 
  group_by(YEMF) %>%
  arrange(unitcost) %>% 
  mutate(
    cum_potential = cumsum(RED)
  ) %>% 
  mutate(red_rate=cum_potential/15868.1482955627)


color_set7 <- c(
  "CH4-Enteric fermentation" = "#1f77b4",       # 青
  "CH4-Manure management" = "#ff7f0e",       # オレンジ
  "CH4-Rice cultivation" = "#2ca02c",       # 緑
  "N2O-Soil management" = "#d62728",       # 赤
  "CO2-LULUCF" = "#8c564b"       # 紫
)

g12 <- df_mac_R178_y %>%
  #mutate(main = factor(main, levels = c("CH4-Enteric Fermentation","CH4-Manure Management","CH4-Rice Cultivation","N2O-Soil Management","CO2-LULUCF"))) %>%
  ggplot() +
  geom_point(aes(x=red_rate,y=unitcost/1000,color=main,shape = YEMF), size = 2.5)+
  #facet_wrap(~YEMF, nrow = 1, scales = "free")+
  scale_color_manual(
    values = color_set7,
    labels = c(
      expression(paste(CH[4], "-Enteric fermentation")),
      expression(paste(CH[4], "-Manure management")),
      expression(paste(CH[4], "-Rice cultivation")),
      expression(paste(N[2], O, "-Soil management")),
      expression(paste(CO[2], "-LULUCF"))
    )
  )+
  scale_shape_manual(                 # ← 追加
    values = c("2050" = 17,  # ▲
               "2100" = 16)  # ●
  ) +
  scale_x_continuous( limits = c(0, 1),
                      labels = percent_format(accuracy = 1)) +
  labs(tag = "(a)", x="Reduction (%)", y =expression(paste('Cost (1000$/t',{CO[2]},'eq)',seq="")),color = "Emission source",   # ← 追加
       shape = "Year")+
  theme_bw()+
  theme(plot.title = element_blank(), plot.tag=element_text(size = 18),
        axis.text.x = element_text(size = 16,color="black"), axis.text.y = element_text(size = 16,color="black"), 
        axis.title.x = element_text(size=21.5), axis.title.y = element_text(size=21.5),
        strip.text.x = element_text(size = 21.5),legend.text = element_text(size =18),
        legend.position = "bottom",legend.title = element_blank(),
        panel.grid.minor = element_line(color = NA), 
        axis.line = element_line(colour="black"),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),
        strip.background = element_rect(fill="white", colour="white"))+
  guides(color = guide_legend(nrow = 2),shape = guide_legend(nrow = 2))
plot(g12)

ggsave(file = "../../output/Paper/mac.png", plot=g12, width = 12.5, height = 7.5)

df_emi_R178 <- df_set_emi2 %>%
  filter(Scenario %in% c("AFOLUB"))  %>%
  filter(!REMF %in% c("XE25","XER","XOC","XSA","XSE","XLM","XNF","XAF","CIS","XME","R5REF","R5LAM","R5ASIA","R5OECD90+EU","R5MAF","World","BHR","BDI","GMB","PSE")) %>% 
  filter(!YEMF %in% c("2005","2010","2020"))  %>% 
  rename(Emi=IAMC_templatePlus)%>%
  mutate(Scenario = recode(Scenario,"AFOLUB" = "SSP2_CM_NoCC")) %>% 
  mutate(
    Emi = as.numeric(Emi)
  ) %>%
  group_by(Scenario,YEMF,main) %>%
  summarise(Emi = sum(Emi, na.rm = TRUE))

df_mac2_R178 <- left_join(df_mac_R178, df_emi_R178, by = c("YEMF","main","Scenario"))

df_mac_R178_tech_2100 <- df_mac2_R178 %>%
  filter(!main %in% c("CO2-LULUCF"))  %>% 
  filter(YEMF %in% c("2100","2050")) %>% 
  ungroup() %>% 
  group_by(main,YEMF) %>%
  arrange(unitcost) %>% 
  mutate(
    cum_potential = cumsum(RED)
  ) %>% 
  mutate(red_rate=cum_potential/Emi)

g13 <- df_mac_R178_tech_2100 %>%
  mutate(
    main = factor(main, levels = c(
      "CH4-Enteric fermentation",
      "CH4-Manure management",
      "CH4-Rice cultivation",
      "N2O-Soil management"
    )),
    YEMF = factor(YEMF, levels = c("2050", "2100"))
  ) %>%
  ggplot() +
  geom_line(aes(x = red_rate,
                y = unitcost/1000,
                color = main,
                linetype = YEMF),
            linewidth = 0.9) +
  scale_linetype_manual(
    values = c("solid", "dashed"),
    labels = c("2050", "2100")
  ) +
  scale_x_continuous(
    limits = c(0, 1),
    labels = percent_format(accuracy = 1)
  ) +
  labs(
    tag = "(b)",
    x = expression(paste('Non-', CO[2], ' Reduction (%)')),
    y = expression(paste('Cost (1000$/t', CO[2], 'eq)'))
  ) +
  scale_color_manual(
    values = color_set7,
    labels = c(
      expression(paste(CH[4], "-Enteric fermentation")),
      expression(paste(CH[4], "-Manure management")),
      expression(paste(CH[4], "-Rice cultivation")),
      expression(paste(N[2], O, "-Soil management"))
    )
  ) +
  theme_bw() +
  theme(
    plot.tag = element_text(size = 18),
    axis.text = element_text(size = 16, color = "black"),
    axis.title = element_text(size = 21.5),
    legend.text = element_text(size = 18),
    legend.position = "bottom",
    legend.title = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line = element_line(colour = "black")
  )+
  guides(color = guide_legend(nrow = 2,keywidth = 1.75), linetype = guide_legend(nrow = 2,keywidth = 1.75))
plot(g13)

ggsave(file = "../../output/paper/mac_tech.png", plot=g13, width = 12.5, height = 7.5)

df_mac_R178_tech_agr_2100 <- df_mac2_R178 %>%
  filter(!main %in% c("CO2-LULUCF"))  %>% 
  filter(YEMF %in% c("2100","2050")) %>% 
  ungroup() %>% 
  group_by(main,YEMF) %>%
  arrange(unitcost) %>% 
  mutate(
    cum_potential = cumsum(RED)
  ) 

g13_a <- df_mac_R178_tech_agr_2100 %>%
  mutate(
    main = factor(main, levels = c(
      "CH4-Enteric fermentation",
      "CH4-Manure management",
      "CH4-Rice cultivation",
      "N2O-Soil management"
    )),
    YEMF = factor(YEMF, levels = c("2050", "2100"))
  ) %>%
  ggplot() +
  geom_line(aes(x = cum_potential/1000,
                y = unitcost/1000,
                color = main,
                linetype = YEMF),
            linewidth = 0.9) +
  scale_linetype_manual(
    values = c("solid", "dashed"),
    labels = c("2050", "2100")
  ) +
  #scale_x_continuous(limits = c(0, 1),labels = percent_format(accuracy = 1)) 
  labs(
    tag = "(c)",
    x = expression(paste('Non-',{CO[2]},' Reduction potential (Gt',{CO[2]},'eq/yr)',seq="")),
    y = expression(paste('Cost (1000$/t', CO[2], 'eq)'))
  ) +
  scale_color_manual(
    values = color_set7,
    labels = c(
      expression(paste(CH[4], "-Enteric fermentation")),
      expression(paste(CH[4], "-Manure management")),
      expression(paste(CH[4], "-Rice cultivation")),
      expression(paste(N[2], O, "-Soil management"))
    )
  ) +
  theme_bw() +
  theme(
    plot.tag = element_text(size = 18),
    axis.text = element_text(size = 16, color = "black"),
    axis.title = element_text(size = 21.5),
    legend.text = element_text(size = 18),
    legend.position = "bottom",
    legend.title = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line = element_line(colour = "black")
  )+
  guides(color = guide_legend(nrow = 2,keywidth = 1.75), linetype = guide_legend(nrow = 2,keywidth = 1.75))
plot(g13_a)

ggsave(file = "../../output/paper/mac_tech_agr.png", plot=g13_a, width = 12.5, height = 7.5)

df_mac_R178_tech_LU_2100 <- df_mac2_R178 %>%
  filter(main %in% c("CO2-LULUCF"))  %>% 
  filter(YEMF %in% c("2100","2050")) %>% 
  mutate(main_LU = case_when(
    VEMF == "Afforestation" ~ "Forest Restore",
    VEMF == "Forest protection" ~ "Protect",
    VEMF == "Reduced impact logging" ~ "Protect",
    VEMF == "Enhanced natural regeneration" ~ "Manage",
    VEMF == "Prevention of forest fire" ~ "Manage",
    VEMF == "Agroforestry" ~ "Agr. Restore",
    VEMF == "Biochar" ~ "Agr. Restore",
    VEMF == "Soil carbon sequestration" ~ "Agr. Restore")) %>% 
  ungroup() %>% 
  group_by(YEMF,main_LU) %>%
  arrange(unitcost) %>% 
  mutate(
    cum_potential = cumsum(RED)
  )  

color_bar_c <- c(
  "Forest Restore" = "#66c2a5",           # ラベンダーブルー
  "Protect" = "#a65628",        # 濃緑
  "Manage" = "salmon2",      # 明るい緑              # 中間グレー（炭）
  "Agr. Restore" = "#a6d854"          # 黄緑（自然的）
)


g14 <- df_mac_R178_tech_LU_2100 %>%
  mutate(main_LU = factor(main_LU, levels = c("Forest Restore", "Protect", "Manage", "Agr. Restore")),
         YEMF = factor(YEMF, levels = c("2050", "2100"))) %>%
  #mutate(cate = factor(cate, levels = c("反芻対策","糞尿対策","稲作対策","土壌対策","森林再生", "保護", "管理", "農地再生"))) %>%
  ggplot() +
  #geom_point(aes(x=cum_potential/1000,y=unitcost/1000,color=main_LU), size = 1.5)+
  geom_line(aes(x = cum_potential/1000, y = unitcost/1000,color = main_LU,
                linetype = YEMF),linewidth = 0.9) +
  scale_linetype_manual(
    values = c("solid", "dashed"),
    labels = c("2050", "2100")
  ) +
  #facet_wrap(~YEMF, nrow = 1, scales = "free_y")+
  #scale_x_continuous( limits = c(0, 1),
  #                    labels = percent_format(accuracy = 1)) +
  labs(tag = "(d)", x=expression(paste('',{CO[2]},' Reduction potential (Gt',{CO[2]},'eq/yr)',seq="")), y =expression(paste('Cost (1000$/t',{CO[2]},'eq)',seq="")))+
  theme_bw()+
  #geom_text(aes(label = REMF), vjust = -1, hjust = 0.5, size = 4) +
  scale_color_manual(
    values = color_bar_c
  ) +
  theme(
    plot.tag = element_text(size = 18),
    axis.text = element_text(size = 16, color = "black"),
    axis.title = element_text(size = 21.5),
    legend.text = element_text(size = 18),
    legend.position = "bottom",
    legend.title = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line = element_line(colour = "black")
  )+
  guides(color = guide_legend(nrow = 2,keywidth = 1.75), linetype = guide_legend(nrow = 2,keywidth = 1.75))
plot(g14)

ggsave(file = "../../output/Paper/mac_tech_LU.png", plot=g14,  width = 12.5, height = 7.5)

p4 <- ((g12/g13_a) |(g13/g14)) + plot_layout(widths = c(1,1), heights = c(1, 1))
plot(p4)

ggsave(file = "../../output/Paper/mac_agg3.png", plot=p4, width = 21.5, height = 12.25)

#Emission-----------------------------------------------------------------------------------------------
#LULUCF
df_LULUCF <- df_set_emi2 %>%
  filter(sourse %in% c("LULUCF"))%>%
  filter(REMF %in% c("World"))%>%
  filter(YEMF %in% c("2005"))

color_bar1 <- c("Biomass carbon sequestration"="forestgreen","Forest fire"="#d94801","Land use change"="#FFE082")

g15 <- df_LULUCF %>%
  mutate(VEMF = factor(VEMF, levels = c("Land use change","Forest fire","Biomass carbon sequestration"))) %>%
  ggplot() +
  geom_bar(aes(x=Scenario,y=IAMC_templatePlus/1000, fill = VEMF),stat = "identity",position = position_stack(reverse = TRUE))+
  geom_hline(yintercept = 0, color = "black", linetype = "solid", size = 0.25, alpha = 0.75) +
  labs(tag="(b)",title = "Emissions from Land use change\n土地利用変化由来の排出量",x="Scenario", y = expression(paste('Emissions (Gt',{CO[2]},'eq/yr)',seq="")))+
  #facet_wrap(~REMF, nrow = 5, scales = "free_y")+
  theme_bw()+
  scale_fill_manual(values = color_bar1)+
  theme(plot.title = element_blank(), 
        axis.text.x = element_text(size = 16,color="black"), axis.text.y = element_text(size = 16,color="black"), 
        axis.title.x = element_blank(), axis.title.y = element_text(size=18.5),
        strip.text.x = element_text(size = 10),legend.text = element_text(size =16),
        legend.position = "bottom",legend.title = element_blank(),
        panel.grid.minor = element_line(color = NA), plot.tag = element_text(size = 16),
        axis.line = element_line(colour="black"),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),
        strip.background = element_rect(fill="white", colour="white"))+
  guides(fill = guide_legend(nrow = 2))
plot(g15)

ggsave(file = "../../output/Paper/付録/LULUCF.png", plot=g15, width = 8.5, height = 5.5)

#AGRICULTURE
df_Agr <- df_set_emi2 %>%
  filter(sourse %in% c("Agriculture"))%>%
  filter(REMF %in% c("World"))%>%
  filter(YEMF %in% c("2005"))

color_bar2 <- c("Enteric fermentation"="lightsalmon","Manure management"="darkolivegreen3","Rice cultivation"="peru","Soil management"="lightskyblue3")

g16 <- df_Agr %>%
  mutate(VEMF = factor(VEMF, levels = c("Enteric fermentation","Manure management","Rice cultivation","Soil management"))) %>%
  ggplot() +
  geom_bar(aes(x=Scenario,y=IAMC_templatePlus/1000, fill = VEMF),stat = "identity",position = position_stack(reverse = TRUE))+
  geom_hline(yintercept = 0, color = "black", linetype = "solid", size = 0.25, alpha = 0.75) +
  labs(tag="(a)",title = "Emissions from Land use change\n土地利用変化由来の排出量",x="Scenario", y = expression(paste('Emissions (Gt',{CO[2]},'eq/yr)',seq="")))+
  #facet_wrap(~REMF, nrow = 5, scales = "free_y")+
  theme_bw()+
  scale_fill_manual(values = color_bar2)+
  theme(plot.title = element_blank(), 
        axis.text.x = element_text(size = 16,color="black"), axis.text.y = element_text(size = 16,color="black"), 
        axis.title.x = element_blank(), axis.title.y = element_text(size=18.5),
        strip.text.x = element_text(size = 10),legend.text = element_text(size =16),
        legend.position = "bottom",legend.title = element_blank(),
        panel.grid.minor = element_line(color = NA), plot.tag = element_text(size = 16),
        axis.line = element_line(colour="black"),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),
        strip.background = element_rect(fill="white", colour="white"))+
  guides(fill = guide_legend(nrow = 2))
plot(g16)

ggsave(file = "../../output/Paper/付録/AGRICULTURE.png", plot=g16, width = 8.5, height = 5.5)

p5 <-(g16 | g15) + plot_layout(widths = c(1, 1), heights = c(1, 1))
plot(p5)
ggsave(file = "../../output/Paper/付録/Compare.png", plot=p5, width = 12.85, height = 6.75)
