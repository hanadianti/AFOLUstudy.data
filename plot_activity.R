library(readxl)
library(readr)
library(gdxrrw)
library(ggplot2)
library(tidyverse)
library(RColorBrewer)
library(dplyr)
library(ggrepel)
library(scales)
library(patchwork)
library(ggdraw)
library(cowplot)

#LIVESTOCK------------------------------------------------------------------------------------------
df_live <- rgdx.param("../../data/interim_report/IAMC_templatePlus_nolimit.gdx", "IAMC_templatePlus")
df_live <- df_live %>%
  filter(VEMF %in% c("Agr_Pro_Liv_Rum","Agr_Pro_Liv_NonRum")) %>%
  filter(Scenario %in% c("SSP2_CM_NoCC")) %>%
  mutate(VEMF=recode(VEMF,Agr_Pro_Liv_Rum="Ruminant",Agr_Pro_Liv_NonRum="Non-Ruminant")) %>%
  filter(REMF %in% c("R5REF","R5LAM","R5ASIA","R5OECD90+EU","R5MAF"))%>%
  mutate(REMF=recode(REMF,R5REF="CIS",R5LAM="Latin America",R5ASIA="Asia",R5MAF="Africa/Middle East","R5OECD90+EU"="OECD/EU"))
df_live2 <- df_live %>%
  group_by(YEMF,REMF,VEMF) %>%
  summarize(IAMC_templatePlus =sum(IAMC_templatePlus)/100000000)
df_live2$YEMF <- as.numeric(as.character(df_live2$YEMF))

color_bar <- c("OECD/EU"="lightsalmon","Africa/Middle East"="lightskyblue3","Asia"="peru","Latin America"="darkolivegreen2","CIS"="grey50")

g1 <- df_live2 %>%
  mutate(VEMF = factor(VEMF, levels = c("Ruminant","Non-Ruminant"))) %>%
  mutate(REMF = factor(REMF, levels = c("OECD/EU","Asia","Africa/Middle East","Latin America","CIS"))) %>%
  ggplot() +
  geom_area(aes(x=YEMF,y=IAMC_templatePlus,fill=REMF),position = position_stack(reverse = TRUE))+
  #geom_point(aes(x=Y_all,y=Lnad,group=c,color=c), size = 3)+  
  facet_wrap(~VEMF, nrow = 1, scales = "free_y")+
  labs(tag="(b)",title = "(a) AIM-Hub", x="", y = "Livestock (billion head/yr)")+
  theme_bw()+
  scale_x_continuous(
    breaks = c(2005, 2050, 2100),  # X軸のメモリを開始年と終了年のみに設定
    labels = c("2005", "2050","2100")   # メモリのラベルを開始年と終了年に設定
  ) +
  scale_y_continuous(labels = label_number(accuracy = 1))+
  scale_fill_manual(values = color_bar)+
  theme(plot.title = element_blank(), 
        axis.text.x = element_text(size = 18.5,color="black"), axis.text.y = element_text(size = 18,color="black"), 
        axis.title.x =  element_blank(), axis.title.y = element_text(size=23.25),
        strip.text.x = element_text(size = 22.5),legend.text = element_text(size =22.5),
        legend.position = "none",legend.title = element_blank(),
        panel.grid.minor = element_line(color = NA), plot.tag = element_text(size = 22),
        axis.line = element_line(colour="black"),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),
        strip.background = element_rect(fill="white", colour="white"))+
  guides(color = guide_legend(ncol = 6))  
plot(g1)

ggsave(file = "../../output/Paper/活動量/Livestock.png", plot=g1, width = 14.25, height = 6)

#CROP------------------------------------------------------------------------------------------------
map_data_r17 <- read.table("../../data/Analysis_lu/region_iso_17.map", header = TRUE, sep = "\t", stringsAsFactors = FALSE)
df_prod <- rgdx.param("../../data/AgLU_CGE/SSP2_CM_NoCC.gdx", "D0")
df_prod2 <- left_join(map_data_r17, df_prod, by = c("X.ISO" = "i"))
df_prod3 <- df_prod2 %>%
  subset(select = -X) %>%
  subset(select = -X.asterisks.for.map)%>%
  filter(!k %in% c("1990","2000","2110","2120","2130","2140","2150"))%>%
  mutate(agg = case_when(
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
    AIM17 == "XOC" ~ "R5OECD90+EU")) %>%
  filter(j %in% c("pdr","dpdr","wht","gro","osd","v_f","c_b","ocr"))
df_prod3 <- df_prod3[!is.na(df_prod3$value), ]

df_prod4 <- df_prod3 %>%
  filter(j %in% c("pdr", "dpdr")) %>%
  group_by(k,AIM17,X.ISO,agg) %>%
  summarize(value = sum(value),
            VEMF = "Rice",
            .groups = 'drop')
df_prod5 <- df_prod3 %>%
  filter(j %in% c("wht","gro","osd","v_f","c_b","ocr")) %>%
  group_by(k,AIM17,X.ISO,agg) %>%
  summarize(value = sum(value),
            VEMF = "Other crops",
            .groups = 'drop')
df_crop <- bind_rows(
  df_prod4,
  df_prod5)
df_crop <- df_crop %>% 
  mutate(agg=recode(agg,R5REF="CIS",R5LAM="Latin America",R5ASIA="Asia",R5MAF="Africa/Middle East","R5OECD90+EU"="OECD/EU"))
df_crop$k <- as.numeric(as.character(df_crop$k))
df_crop2 <- df_crop %>%
  group_by(k,agg,VEMF) %>%
  summarize(value =sum(value)/1000000)

g2 <- df_crop2 %>%
  mutate(VEMF = factor(VEMF, levels = c("Rice","Other crops"))) %>%
  mutate(agg = factor(agg, levels = c("OECD/EU","Asia","Africa/Middle East","Latin America","CIS"))) %>%
  ggplot() +
  geom_area(aes(x=k,y=value/1000,fill=agg),position = position_stack(reverse = TRUE))+
  #geom_point(aes(x=Y_all,y=Lnad,group=c,color=c), size = 3)+  
  facet_wrap(~VEMF, nrow = 1, scales = "free_y")+
  labs(title = "(a) AIM-Hub", x="", y = "Production (Gt/yr)")+
  theme_bw()+
  scale_x_continuous(
    breaks = c(2005, 2050, 2100),  # X軸のメモリを開始年と終了年のみに設定
    labels = c("2005", "2050","2100")   # メモリのラベルを開始年と終了年に設定
  ) +
  scale_y_continuous(labels = comma)+
  scale_fill_manual(values = color_bar)+
  theme(plot.title = element_blank(), 
        axis.text.x = element_text(size = 18.5,color="black"), axis.text.y = element_text(size = 18,color="black"), 
        axis.title.x =  element_blank(), axis.title.y = element_text(size=23.25),
        strip.text.x = element_text(size = 22.5),legend.text = element_text(size =21.5),
        legend.position = "bottom",legend.title = element_blank(),
        panel.grid.minor = element_line(color = NA), 
        axis.line = element_line(colour="black"),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),
        strip.background = element_rect(fill="white", colour="white"))+
  guides(color = guide_legend(ncol = 6))  
plot(g2)

ggsave(file = "../../output/Paper/活動量/crop.png", plot=g2, width = 11.5, height = 5.5)

g_act <- (g1 / g2) +
  plot_layout(heights = c(1, 1))
#plot_annotation(labs(tag="(b)"),theme(plot.tag = element_text(size = 20)))

plot(g_act)
ggsave(file = "../../output/Paper/活動量/avtivity.png", plot=g_act, width = 12.75, height = 8.5)

#LANDUSE-------------------------------------------------------------------------------------------
df_area<- rgdx.param("../../data/Analysis_lu/Mergedcomparison.gdx", "Area")
df_area2 <- df_area %>%
  filter(i2 %in% c("R5REF","R5LAM","R5ASIA","R5OECD90+EU","R5MAF")) %>%
  filter(i1 %in% c("SSP2_BaU_NoCC")) %>%
  filter(i5 %in% c("LUM")) %>%
  filter(i4 %in% c("CL","MNGFRS","UMNFRS","PAS")) %>%
  mutate(i2=recode(i2,R5REF="CIS",R5LAM="Latin America",R5ASIA="Asia",R5MAF="Africa/Middle East","R5OECD90+EU"="OECD/EU")) %>% 
  mutate(i4=recode(i4,CL="Cropland",MNGFRS="Managed forest",UMNFRS="Unmanaged forest",PAS="Glassland"))
df_area2$i3 <- as.numeric(as.character(df_area2$i3))

map_data_r17 <- read.table("../../data/Analysis_lu/region_iso_17.map", header = TRUE, sep = "\t", stringsAsFactors = FALSE)

color_bar1 <- c("Managed forest"="darkolivegreen2","Unmanaged forest"="seagreen","Cropland"="#a65628","Glassland"="#ffd92f")

g3 <- df_area2 %>%
  mutate(i4 = factor(i4, levels = c("Managed forest","Unmanaged forest","Cropland","Glassland"))) %>%
  mutate(i2 = factor(i2, levels = c("OECD/EU","Asia","Africa/Middle East","Latin America","CIS"))) %>%
  ggplot() +
  geom_area(aes(x=i3,y=value/1000000,fill=i4),position = position_stack(reverse = TRUE))+
  #geom_point(aes(x=i3,y=value,group=i2,color=i2), size = 3)+  
  facet_wrap(~i2, nrow = 2)+
  #coord_cartesian(ylim = c(0, 2.250))+
  #scale_x_continuous(n.breaks = 2)+
  labs(tag="(c)",title = "(a) AIM-PLUM", x="", y = "Land area (billion ha)")+
  theme_bw()+
  scale_x_continuous(
    breaks = c(2005, 2050, 2100),  # X軸のメモリを開始年と終了年のみに設定
    labels = c("2005", "2050","2100")   # メモリのラベルを開始年と終了年に設定
  ) +
  scale_fill_manual(values = color_bar1)+
  theme(plot.title = element_blank(), 
        axis.text.x = element_text(size = 18.15,color="black"), axis.text.y = element_text(size = 22.75,color="black"), 
        axis.title.x = element_blank(), axis.title.y = element_text(size=25.5),
        strip.text.x = element_text(size = 24.5),legend.text = element_text(size =25.0),
        legend.position = "bottom",legend.title = element_blank(),
        panel.grid.minor = element_line(color = NA), plot.tag = element_text(size = 22),
        axis.line = element_line(colour="black"),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),
        strip.background = element_rect(fill="white", colour="white"),
        panel.border = element_rect(color = "black"))
plot(g3)

ggsave(file = "../../output/Paper/活動量/AIM-PLUM土地利用.png", plot=g3, width = 17.75, height = 11.5)

#CARBON TAX-------------------------------------------------------------------------------------------
df_car <- read_excel("../../data/carbontax.xlsx")
df_car2 <- df_car %>%
  pivot_longer(cols=c("2025","2030","2035","2040","2045","2050","2055","2060","2065","2070","2075","2080","2085","2090","2100"),names_to="year",values_to="Value")
df_car2$year <- as.numeric(as.character(df_car2$year))

g4 <- df_car2 %>%
  #mutate(crop = factor(排出源, levels = c("米","小麦","その他穀物","野菜, 果物, ナッツ","油糧作物","砂糖作物","その他の作物"))) %>%
  ggplot() +
  geom_line(aes(x=year,y=Value, group = world, color = world),linewidth = 1,color="black")+
  labs(tag="(a)",title = "炭素価格",x="year", y = expression(paste('Carbon tax (USD/t-',{CO[2]},'eq)',seq="")))+
  theme_bw()+
  scale_x_continuous(
    breaks = c(2030,2040,2050,2060,2070,2080,2090,2100),  # X軸のメモリを開始年と終了年のみに設定
    labels = c("2030","2040","2050","2060","2070","2080","2090","2100")   # メモリのラベルを開始年と終了年に設定
  ) +
  theme(plot.title = element_blank(),
        axis.text.x = element_text(size = 18.5,color="black",angle = 45, hjust = 1), axis.text.y = element_text(size = 20,color="black"), 
        axis.title.x = element_text(size=8.75), axis.title.y = element_text(size=22.5),
        strip.text.x = element_text(size = 10),legend.text = element_text(size =22.5),
        legend.position = "bottom",legend.title = element_blank(),
        panel.grid.minor = element_line(color = NA), plot.tag = element_text(size = 22),
        axis.line = element_line(colour="black"),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_blank(),
        strip.background = element_rect(fill="white", colour="white"))+
  ylim(0, NA) + 
  #guides(color = guide_legend(nrow = 1))+
  xlab(NULL) 
plot(g4)

ggsave(file = "../../output/Paper/活動量/carbon_tax.png", plot=g4, width = 8.75, height = 3.5)


g_act2 <-(g4 | plot_spacer() | g_act) + plot_layout(widths = c(1.275,  0.01, 4), heights = c(1, 1))
g_act3 <-(g_act2/ g3) + plot_layout(widths = c(1, 1), heights = c(1, 1))
plot(g_act3)
ggsave(file = "../../output/Paper/活動量/all.png", plot=g_act3, width = 17.75, height = 15.75)

