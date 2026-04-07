################################################

# Project:  Describe COVID-19 disease burden in Norway
# Title:    Analyses classifications
# Author:   Ilse Westerhof
# Version:  2; March 20, 2025

################################################

rm(list=ls())

### 1. Load packages
library(haven); library(dplyr); library(readxl); library("RColorBrewer"); library(readr); library(stringr); library(tidyr); library(data.table); library(ggplot2); library(caret); library("gridExtra"); library(UpSetR); library(grid)

### 2. Set work directory
setwd("N:/durable/Ilse/2023")

### 3. load data
load("1. Data_Classifications/BaselineOverview2020.RData")  
load("N:/durable/Ilse/2023/1. Data_Classifications/Inf_hosp_mortDiseases2020.RData") # n = 2512 hosp/deceased


### 4. prep data
age_group_levels <- c("0-9", "10-19", "20-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80+")
age_groups <- c(-1, 10, 20,30,40,50,60,70,80, Inf)
assign_age_group <- function(age) {
  group_labels <- c("0-9", "10-19", "20-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80+")
  group <- findInterval(age, age_groups);  group_labels[group]}
desired_order_Agegroups <- c("0-9", "10-19", "20-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80+"); desired_order_Risk <- c("LR", "MR", "HR")

BaselineOverview <- BaselineOverviewDiseases  %>% 
  mutate(AgeGroup = assign_age_group(Age)) %>% 
  mutate(AgeGroup = factor(AgeGroup, levels = desired_order_Agegroups)) %>% arrange(AgeGroup) %>%
  select(id, Age, AgeGroup, Gender, contains("Morbidity"))

Inf_hosp_mort <- Inf_hosp_mort  %>% 
  mutate(AgeGroup = assign_age_group(Age)) %>% 
  mutate(AgeGroup = factor(AgeGroup, levels = desired_order_Agegroups))

group.colors <- c("Moderate/high risk" = "grey","High risk" = "#EA6A47", "Moderate risk" = "#194180", "Low risk" = "#D6E6D6")
disease_names <- function(upset_data, mutation) { upset_data %>%
    mutate(name = ifelse(name == "Morbidity_FHI_ChronicPulmonaryDiseases_MR", "Lung disease (MR)", 
                         ifelse(name == "Morbidity_ECDC_LungDisease_Mandatory", "Lung disease (HR)", 
                                ifelse(name == "Morbidity_ECDC_Dementia_Optional", "Dementia (MR)",  
                                       ifelse(name == "Morbidity_FHI_NeurologicalMusculoskeletalDisorders_HR", "Neurological/-muscular disorder (HR)",   
                                              ifelse(name == "Morbidity_FHI_Organtranspl_HR", "Organ transplant (HR)",
                                                     ifelse(name == "Morbidity_ECDC_Immunodeficiency_Mandatory", "Immunodeficiency (HR)",
                                                            ifelse(name == "Morbidity_FHI_Diabetes_MR", "Diabetes mellitus (MR)",
                                                                   ifelse(name == "Morbidity_ECDC_Diabetes_Mandatory", "Diabetes mellitus (HR)",
                                                                          ifelse(name == "Morbidity_FHI_CardiovascularDiseases_MR", "Cardiovascular disease (MR)",
                                                                                 ifelse(name == "Morbidity_FHI_Stroke_MR", "Stroke (MR)",
                                                                                        ifelse(name == "Morbidity_ECDC_CardiovascularDiseases_Mandatory", "Cardiovascular disease (HR)",
                                                                                               ifelse(name == "Morbidity_FHI_Immunodeficiency_HR", "Immunodeficiency (HR)",
                                                                                                      ifelse(name == "Morbidity_FHI_OtherCancer" | name == "Morbidity_FHI_HeamatologicalCancer", "Cancer (HR)",
                                                                                                             ifelse(name == "Morbidity_ECDC_Cancer_Mandatory", "Cancer (HR)", 
                                                                                                                    ifelse(name == "Morbidity_ECDC_Renal_Optional", "Kidney disease (MR)",
                                                                                                                           ifelse(name == "Morbidity_FHI_ChronicLiverDisease_HR", "Liver disease (HR)",
                                                                                                                                  ifelse(name == "Morbidity_FHI_ChronicKidneyLiverDisease_HR", "Kidney disease (HR)",
                                                                                                                                  ifelse(name == "Morbidity_ECDC_ChronicLiver_Optional", "Liver disease (MR)",
                                                                                                                                         ifelse(name == "Morbidity_ECDC_Hypertension_Mandatory", "Hypertension (HR)",
                                                                                                                                                ifelse(name == "Morbidity_FHI_Obesity_MR", "Overweight and obesity (MR)", 
                                                                                                                                                       ifelse(name == "Morbidity_ECDC_Anaemia_Optional", "Anemia (MR)",       
                                                                                                                                                              ifelse(name == "Morbidity_FHI_CompromisedImmuneFunction_MR", "Reduced immunity (MR)",  
                                                                                                                                                                     ifelse(name == "Morbidity_ECDC_Rheumatologic_Optional", "Rheumatologic disease (MR)",  
                                                                                                                                                                            ifelse(name == "Morbidity_ECDC_Stroke_Optional", "Stroke (MR)", 
                                                                                                                                                                                   ifelse(name == "Morbidity_FHI_Dementia_MR", "Dementia (MR)",  
                                                                                                                                                                                          ifelse(name == "Morbidity_ECDC_Obesity_Mandatory", "Overweight and obesity (HR)", 
                                                                                                                                                                                                 ifelse(name == "Morbidity_ECDC_Neuromuscular_Mandatory", "Neurological disorder (MR)", 
                                                                                                                                                                                                        ifelse(name == "Morbidity_ECDC_Tuberculosis_Optional", "Tuberculosis (MR)", 
                                                                                                                                                                                                        ifelse(name == "Morbidity_FHI_ICD10_DownSyndrome_HR", "Down syndrome (HR)", 
                                                                                                                                                                                                        name))))))))))))))))))))))))))))))}

######### Analyses ######### 

#### Fig 1. Upset plots general population ####
popsize = BaselineOverview %>% summarise(n=n())
upset_data = BaselineOverviewDiseases %>% filter(!(Morbidity_FHI_COVIDcat =="Low risk" & Morbidity_ECDC_COVIDcat=="Low risk")) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat"))%>%  pivot_longer(-id) %>% filter(value==1)
upset_data = upset_data %>% filter(grepl("FHI", name)) %>%  disease_names();gc()
upset_data %>% group_by(name) %>% summarise(n=formatC(n(), format = "f", digits = 0), prop = round(n()/popsize$n*100, digits=3)) %>% arrange(desc(prop)) %>% flextable::flextable() 
upset_data = upset_data %>% pivot_wider(names_from = name, values_from = value, values_fill = 0, values_fn = sum) %>%    select(-id); gc()
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F, order.by = "freq",set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
               nintersects = 10, mb.ratio = c(0.3, 0.7))
plot +  grid.text(label = "Norway, National classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_FHI = grid.grab()

upset_data = BaselineOverviewDiseases %>% filter(!(Morbidity_FHI_COVIDcat =="Low risk" & Morbidity_ECDC_COVIDcat=="Low risk")) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat"))%>%  pivot_longer(-id) %>% filter(value==1)
upset_data = upset_data %>% filter(grepl("ECDC", name)) %>%  disease_names();gc()
upset_data %>% group_by(name) %>% summarise(n(), prop = round(n()/popsize$n*100, digits=3)) %>% arrange(desc(prop)) %>% flextable::flextable() 
upset_data = upset_data %>% pivot_wider(names_from = name, values_from = value, values_fill = 0, values_fn = sum) %>%    select(-id); gc()
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F, order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
              nintersects = 13, mb.ratio = c(0.3, 0.7))
plot +  grid.text(label = "Norway, European classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_ECDC = grid.grab()

UPSETNO = cowplot::plot_grid(UpsetNO_FHI, UpsetNO_ECDC, ncol=1, align = "v", labels=c("B", "D"));UPSETNO
ggsave("3. Output/Fig 1. Upsetplots.pdf", UPSETNO, width = 18, height = 20, units = "cm", dpi=320, limitsize = FALSE)

#### Fig 2. Histograms general population ####
# A) Histograms Population the Netherlands by national classification stratified by age
# B) Histograms Population Norway by national classification stratified by age
# C) Histograms Population the Netherlands by European classification stratified by age
# D) Histograms Population Norway by European classification stratified by age

# A) Histograms Population the Netherlands by national classification stratified by age
data <- read.table(text = "High Moderate Low
                           1288	7028	1748116
1748	5374	1991640
2917	9301	2219150
5978	12965	2129667
10476	21525	2170668
23781	49730	2461034
37004	81191	1998848
42721	107826	1431226
20343	91237	719497", header = TRUE, stringsAsFactors = FALSE)
data$AgeGroup = c("0-9", "10-19", "20-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80+")
data_long <- data %>%  gather(key = "Morbidity_GR_COVIDcat", value = "Aantal", -AgeGroup) %>%
  mutate(Morbidity_GR_COVIDcat = paste(Morbidity_GR_COVIDcat, "risk", sep=" "))%>%
  mutate(Morbidity_GR_COVIDcat = factor(Morbidity_GR_COVIDcat, levels = c("High risk", 'Moderate risk', 'Low risk'))) %>% arrange(Morbidity_GR_COVIDcat) 

BaselineGRNL1 <- data_long %>%ggplot(aes(AgeGroup, fill=Morbidity_GR_COVIDcat)) + geom_col(aes(y=Aantal)) + 
  scale_y_continuous(breaks = seq(from = 600000, to = 3900000, by = 600000), labels = scales::comma, limits=c(0,2600000), expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + labs(y="\nPopulation\n", title = "The Netherlands, National classification")
BaselineGRNL2 <- data_long  %>%  ggplot(aes(AgeGroup, fill=Morbidity_GR_COVIDcat)) + geom_col(aes(y=Aantal),position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) +  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), expand= c(0.005,0)) + labs(y="\n", fill="Risk", x="Age\n")

# B) Histograms Population Norway by national classification stratified by age
BaselineOverview %>%  filter(!is.na(AgeGroup)) %>% group_by(AgeGroup, Morbidity_FHI_COVIDcat) %>%  summarise(n(), prop = round(n()/popsize$n*100, digits=3)) %>%      flextable::flextable() 
BaselineFHI1 <- BaselineOverview %>%  filter(!is.na(AgeGroup)) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_FHI_COVIDcat)) + geom_bar() + 
  scale_y_continuous(breaks = seq(from = 200000, to = 3900000, by = 200000), labels = scales::comma, limits=c(0,850000), expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + labs(y="\nPopulation\n", title = "Norway, National classification")
BaselineFHI2 <- BaselineOverview  %>% filter(!is.na(AgeGroup)) %>% #filter(Year=="2020-01-01") %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_FHI_COVIDcat)) + geom_bar(stat="count", position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) +  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), expand= c(0.005,0)) + labs(y="\n", fill="Risk", x="Age\n")

# C) Histograms Population the Netherlands by European classification stratified by age
data <- read.table(text = "High Moderate Low
                           5915	2351	1748166
5308	1775	1991679
8212	3885	2219271
13142	5508	2129960
25425	6148	2171096
64542	8385	2461618
107856	9979	1999208
137879	12462	1431432
98563	12940	719574", header = TRUE, stringsAsFactors = FALSE)
data$AgeGroup = c("0-9", "10-19", "20-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80+")
data_long <- data %>%  gather(key = "Morbidity_ECDC_COVIDcat", value = "Aantal", -AgeGroup) %>%
  mutate(Morbidity_ECDC_COVIDcat = paste(Morbidity_ECDC_COVIDcat, "risk", sep=" "))%>%
  mutate(Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat, levels = c("High risk", 'Moderate risk', 'Low risk'))) %>% arrange(Morbidity_ECDC_COVIDcat) 
BaselineECDCNL1 <- data_long %>%   ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_col(aes(y=Aantal)) + 
  scale_y_continuous(breaks = seq(from = 600000, to = 3900000, by = 600000), labels = scales::comma, limits=c(0,2600000), expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + labs(y="\nPopulation\n", title = "The Netherlands, European classification")
BaselineECDCNL2 <- data_long  %>%  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_col(aes(y=Aantal),position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) +  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), expand= c(0.005,0)) + labs(y="\n", fill="Risk", x="Age\n")

# D) Histograms Population Norway by European classification stratified by age
BaselineOverview %>%  filter(!is.na(AgeGroup)) %>% group_by(AgeGroup, Morbidity_ECDC_COVIDcat) %>%  summarise(n(), prop = round(n()/popsize$n*100, digits=3)) %>%    flextable::flextable() 
BaselineECDC1 <- BaselineOverview %>%    filter(!is.na(AgeGroup)) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_bar() + 
  scale_y_continuous(breaks = seq(from = 200000, to = 3900000, by = 200000), labels = scales::comma, limits=c(0,850000), expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + labs(y="\nPopulation", title = "Norway, European classification")
BaselineECDC2 <- BaselineOverview %>%  filter(!is.na(AgeGroup)) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_bar(stat="count", position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors, labels=c('High', 'Moderate', 'Low')) +  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), expand= c(0.005,0)) + labs(y="\n", fill="Risk", x="Age\n")+ guides(fill = guide_legend(nrow = 1, byrow = TRUE))

BARPLOTS  = cowplot::plot_grid(BaselineGRNL1 + theme(axis.text.x = element_blank(),axis.ticks.x = element_blank(),axis.title.x = element_blank()), 
                               BaselineFHI1 + theme(axis.text.x = element_blank(),axis.ticks.x = element_blank(),axis.title.x = element_blank()), 
                               BaselineGRNL2 + theme(legend.position="none"), 
                               BaselineFHI2 + theme(legend.position="none"), 
                               BaselineECDCNL1 + theme(axis.text.x = element_blank(),axis.ticks.x = element_blank()),
                               BaselineECDC1 + theme(axis.text.x = element_blank(),axis.ticks.x = element_blank()),
                               BaselineECDCNL2 + theme(legend.position="none"), 
                               BaselineECDC2 + theme(legend.position="none"),
                               align = "v",                                ncol=2,rel_heights = c(1,1.3, 1,1.3),
                               labels=c("A", "B", "", "", "C", "D", "", "")) 
legend <- cowplot::get_legend(BaselineGRNL1 + theme(legend.position="bottom", legend.title = element_text(size = 14), legend.text = element_text(size = 14))+ 
                                scale_fill_manual(values=group.colors, labels=c('High', 'Moderate', 'Low'))  + labs(fill="Risk due to chronic medical conditions"))
cowplot::plot_grid(legend, BARPLOTS, ncol=1, nrow = 2, rel_heights = c(0.045, 1))    
ggsave("3. Output/Fig 2. Barplots baseline by age and national and ECDC classification for NL and Norway.pdf", width = 24.5, height = 20, units = "cm", dpi=320, limitsize = FALSE)


#### Fig 3. Discordance general, hospitalized and deceased population ####
# A) Discordance Population the Netherlands
# B) Discordance Population Norway
# C) Discordance Hospitalized Population the Netherlands 
# D) Discordance Hospitalized Population the Norway 
# E) Discordance Deceased Population the Netherlands 
# F) Discordance Deceased Population the Norway 

# A) Discordance Population the Netherlands
{data <- read.table(text = "RIVM ECDC n
hoog	hoog	143058
hoog	medium	2217
hoog	laag	981
medium	hoog	323722
medium	medium	61216
medium	laag	1239
laag	hoog	62
laag	medium	<10
laag	laag	16869784", header = TRUE, stringsAsFactors = FALSE)
long_format <- data.frame(ECDC = rep(data$ECDC, data$n), RIVM = rep(data$RIVM, data$n))
long_format$ECDC <- factor(long_format$ECDC, levels = c("hoog", "medium", "laag"))
long_format$RIVM <- factor(long_format$RIVM, levels = c("hoog", "medium", "laag"))
summary = caret::confusionMatrix(data = long_format$ECDC, reference = long_format$RIVM)
Total = sum(data$n)
NL_EU_Baseline_RIVM = data  %>%  group_by(RIVM) %>% summarise(n = sum(n), ECDC = "Total")
NL_EU_Baseline_ECDC = data  %>%  group_by(ECDC) %>% summarise(n = sum(n), RIVM = "Total")
NL_EU_Baseline = bind_rows(data, NL_EU_Baseline_RIVM, NL_EU_Baseline_ECDC) %>% add_row(ECDC = "Total", RIVM = "Total", n = Total)
NL_EU_Baseline = NL_EU_Baseline %>% 
  mutate(prop=n/Total, RIVM = factor(RIVM, levels = c("hoog", 'medium', 'laag', 'Total')), ECDC = factor(ECDC, levels = c("Total", 'laag', 'medium', "hoog"))) %>%
  ggplot(aes(x=RIVM, y=ECDC, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(ECDC == RIVM, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(ECDC != RIVM, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", y="European\nclassification", title="The Netherlands; General population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 1.9% (95%CI 1.9-1.9%)
Concordance = 98.1% (95%CI 98.1-98.1%)") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 

# B) Discordance Population Norway
NO_EU_Baseline=BaselineOverview 
NO_EU_Baseline  %>% group_by(Morbidity_FHI_COVIDcat,Morbidity_ECDC_COVIDcat) %>%  summarise(n=formatC(n(), format = "f", digits = 0), prop = round(n()/nrow(NO_EU_Baseline)*100, digits=3))  %>% flextable::flextable() 
NO_EU_Baseline$Morbidity_ECDC_COVIDcat <- factor(NO_EU_Baseline$Morbidity_ECDC_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
NO_EU_Baseline$Morbidity_FHI_COVIDcat <- factor(NO_EU_Baseline$Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
summary = caret::confusionMatrix(data = NO_EU_Baseline$Morbidity_ECDC_COVIDcat, reference = NO_EU_Baseline$Morbidity_FHI_COVIDcat)
Total = NO_EU_Baseline %>% summarise(n=n())
NO_EU_Baseline = NO_EU_Baseline %>%   mutate(N=n()) %>% group_by(Morbidity_FHI_COVIDcat, Morbidity_ECDC_COVIDcat) %>% summarise(n=n())
NO_EU_Baseline_FHI = NO_EU_Baseline  %>%  group_by(Morbidity_FHI_COVIDcat) %>% summarise(n = sum(n), Morbidity_ECDC_COVIDcat = "Total")
NO_EU_Baseline_ECDC = NO_EU_Baseline  %>%  group_by(Morbidity_ECDC_COVIDcat) %>% summarise(n = sum(n), Morbidity_FHI_COVIDcat = "Total")
NO_EU_Baseline = bind_rows(NO_EU_Baseline, NO_EU_Baseline_FHI, NO_EU_Baseline_ECDC)%>% ungroup() %>% add_row(Morbidity_ECDC_COVIDcat = "Total", Morbidity_FHI_COVIDcat = "Total", n = as.numeric(Total$n)) %>% ungroup()
NO_EU_Baseline = NO_EU_Baseline %>%   mutate(prop = as.numeric(n/Total$n))  %>% 
  mutate(Morbidity_FHI_COVIDcat = factor(Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk", 'Total')), Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat, levels = c("Total", "Low risk", "Moderate risk", "High risk"))) %>%
  ggplot(aes(x=Morbidity_FHI_COVIDcat, y=Morbidity_ECDC_COVIDcat, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat == Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat != Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", y="European\nclassification", title="Norway; General population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 13.8% (95%CI 13.8-13.9%)
Concordance = 86.2% (95%CI 86.1-86.2%)") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 

# C) Discordance Hosp Population the Netherlands
data <- read.table(text = "RIVM ECDC n
hoog	hoog	2618
hoog	medium	45
hoog	laag	186
medium	hoog	4755
medium	medium	424
medium	laag	580
laag	hoog	203
laag	medium	24
laag	laag	30228", header = TRUE, stringsAsFactors = FALSE)
long_format <- data.frame(ECDC = rep(data$ECDC, data$n), RIVM = rep(data$RIVM, data$n))
long_format$ECDC <- factor(long_format$ECDC, levels = c("hoog", "medium", "laag"))
long_format$RIVM <- factor(long_format$RIVM, levels = c("hoog", "medium", "laag"))
#caret::confusionMatrix(data = long_format$ECDC, reference = long_format$RIVM)
Total = sum(data$n)
NL_EU_Hosp_RIVM = data  %>%  group_by(RIVM) %>% summarise(n = sum(n), ECDC = "Total")
NL_EU_Hosp_ECDC = data  %>%  group_by(ECDC) %>% summarise(n = sum(n), RIVM = "Total")
NL_EU_Hosp = bind_rows(data, NL_EU_Hosp_RIVM, NL_EU_Hosp_ECDC) %>% add_row(ECDC = "Total", RIVM = "Total", n = Total)
NL_EU_Hosp = NL_EU_Hosp %>% 
  mutate(prop=n/Total, RIVM = factor(RIVM, levels = c("hoog", 'medium', 'laag', 'Total')), ECDC = factor(ECDC, levels = c("Total", 'laag', 'medium', "hoog"))) %>%
  ggplot(aes(x=RIVM, y=ECDC, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(ECDC == RIVM, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(ECDC != RIVM, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", y="European\nclassification", title="The Netherlands; Hospitalized population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 14.8% (95%CI 14.5-15.2%)
Concordance = 85.2% (95%CI 84.8-85.5%)") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 

# D) Discordance Hosp Population Norway
NO_EU_Hosp= Inf_hosp_mort %>% filter(!(is.na(AgeGroup) |is.na(Morbidity_FHI_COVIDcat)))   %>% filter(!is.na(Hospitalization_start))  
NO_EU_Hosp  %>% group_by(Morbidity_FHI_COVIDcat,Morbidity_ECDC_COVIDcat) %>%  summarise(n=formatC(n(), format = "f", digits = 0), prop = round(n()/nrow(NO_EU_Hosp)*100, digits=3))  %>% flextable::flextable() 
NO_EU_Hosp$Morbidity_ECDC_COVIDcat <- factor(NO_EU_Hosp$Morbidity_ECDC_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
NO_EU_Hosp$Morbidity_FHI_COVIDcat <- factor(NO_EU_Hosp$Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
caret::confusionMatrix(data = NO_EU_Hosp$Morbidity_ECDC_COVIDcat, reference = NO_EU_Hosp$Morbidity_FHI_COVIDcat)
Total = NO_EU_Hosp %>% summarise(n=n())
NO_EU_Hosp = NO_EU_Hosp %>%   mutate(N=n()) %>% group_by(Morbidity_FHI_COVIDcat, Morbidity_ECDC_COVIDcat) %>% summarise(n=n())
NO_EU_Hosp_FHI = NO_EU_Hosp  %>%  group_by(Morbidity_FHI_COVIDcat) %>% summarise(n = sum(n), Morbidity_ECDC_COVIDcat = "Total")
NO_EU_Hosp_ECDC = NO_EU_Hosp  %>%  group_by(Morbidity_ECDC_COVIDcat) %>% summarise(n = sum(n), Morbidity_FHI_COVIDcat = "Total")
NO_EU_Hosp = bind_rows(NO_EU_Hosp, NO_EU_Hosp_FHI, NO_EU_Hosp_ECDC)%>% ungroup() %>% add_row(Morbidity_ECDC_COVIDcat = "Total", Morbidity_FHI_COVIDcat = "Total", n = as.numeric(Total$n)) %>% ungroup()
NO_EU_Hosp = NO_EU_Hosp %>%   mutate(prop = as.numeric(n/Total$n))  %>% 
  mutate(Morbidity_FHI_COVIDcat = factor(Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk", 'Total')), Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat, levels = c("Total", "Low risk", "Moderate risk", "High risk"))) %>%
  ggplot(aes(x=Morbidity_FHI_COVIDcat, y=Morbidity_ECDC_COVIDcat, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat == Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat != Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", y="European\nclassification", title="Norway; Hospitalized population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 38.3% (95%CI 36.3-40.3%)
Concordance = 61.7% (95%CI 59.7-63.7%)") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 


# E) Discordance Mort Population the Netherlands
data <- read.table(text = "RIVM ECDC n
hoog	hoog	783
hoog	medium	<10
hoog	laag	48
medium	hoog	1393
medium	medium	109
medium	laag	84
laag	hoog	45
laag	medium	<10
laag	laag	4791", header = TRUE, stringsAsFactors = FALSE)
long_format <- data.frame(ECDC = rep(data$ECDC, data$n), RIVM = rep(data$RIVM, data$n))
long_format$ECDC <- factor(long_format$ECDC, levels = c("hoog", "medium", "laag"))
long_format$RIVM <- factor(long_format$RIVM, levels = c("hoog", "medium", "laag"))
caret::confusionMatrix(data = long_format$ECDC, reference = long_format$RIVM)
Total = sum(data$n)
NL_EU_Mort_RIVM = data  %>%  group_by(RIVM) %>% summarise(n = sum(n), ECDC = "Total")
NL_EU_Mort_ECDC = data  %>%  group_by(ECDC) %>% summarise(n = sum(n), RIVM = "Total")
NL_EU_Mort = bind_rows(data, NL_EU_Mort_RIVM, NL_EU_Mort_ECDC) %>% add_row(ECDC = "Total", RIVM = "Total", n = Total)
NL_EU_Mort = NL_EU_Mort %>% 
  mutate(prop=n/Total, RIVM = factor(RIVM, levels = c("hoog", 'medium', 'laag', 'Total')), ECDC = factor(ECDC, levels = c("Total", 'laag', 'medium', "hoog"))) %>%
  ggplot(aes(x=RIVM, y=ECDC, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(ECDC == RIVM, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(ECDC != RIVM, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", y="European\nclassification", title="The Netherlands; Deceased population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 21.8% (95%CI 20.9-22.8%)
Concordance = 78.2% (95%CI 77.2-79.1%)") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 

# F) Discordance Mort Population Norway
NO_EU_Mort= Inf_hosp_mort %>% filter(!(is.na(AgeGroup) |is.na(Morbidity_FHI_COVIDcat)))   %>% filter(!is.na(Mortality_Date))  
NO_EU_Mort  %>% group_by(Morbidity_FHI_COVIDcat,Morbidity_ECDC_COVIDcat) %>%  summarise(n=formatC(n(), format = "f", digits = 0), prop = round(n()/nrow(NO_EU_Mort)*100, digits=3))  %>% flextable::flextable() 
NO_EU_Mort$Morbidity_ECDC_COVIDcat <- factor(NO_EU_Mort$Morbidity_ECDC_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
NO_EU_Mort$Morbidity_FHI_COVIDcat <- factor(NO_EU_Mort$Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
caret::confusionMatrix(data = NO_EU_Mort$Morbidity_ECDC_COVIDcat, reference = NO_EU_Mort$Morbidity_FHI_COVIDcat)
Total = NO_EU_Mort %>% summarise(n=n())
NO_EU_Mort = NO_EU_Mort %>%   mutate(N=n()) %>% group_by(Morbidity_FHI_COVIDcat, Morbidity_ECDC_COVIDcat) %>% summarise(n=n())
NO_EU_Mort_FHI = NO_EU_Mort  %>%  group_by(Morbidity_FHI_COVIDcat) %>% summarise(n = sum(n), Morbidity_ECDC_COVIDcat = "Total")
NO_EU_Mort_ECDC = NO_EU_Mort  %>%  group_by(Morbidity_ECDC_COVIDcat) %>% summarise(n = sum(n), Morbidity_FHI_COVIDcat = "Total")
NO_EU_Mort = bind_rows(NO_EU_Mort, NO_EU_Mort_FHI, NO_EU_Mort_ECDC)%>% ungroup() %>% add_row(Morbidity_ECDC_COVIDcat = "Total", Morbidity_FHI_COVIDcat = "Total", n = as.numeric(Total$n)) %>% ungroup()
NO_EU_Mort = NO_EU_Mort %>%   mutate(prop = as.numeric(n/Total$n))  %>% 
  mutate(Morbidity_FHI_COVIDcat = factor(Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk", 'Total')), Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat, levels = c("Total", "Low risk", "Moderate risk", "High risk"))) %>%
  ggplot(aes(x=Morbidity_FHI_COVIDcat, y=Morbidity_ECDC_COVIDcat, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat == Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat != Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", y="European\nclassification", title="Norway; Deceased population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 45.3% (95%CI 41.0-49.7%)
Concordance = 54.7% (95%CI 50.3-59.0%)") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 

# Save as figure
cowplot::plot_grid(NL_EU_Baseline, NO_EU_Baseline, NL_EU_Hosp, NO_EU_Hosp, NL_EU_Mort, NO_EU_Mort, 
                               align = "v", ncol=2, labels=c("A", "B","C", "D", "E", "F"), rel_heights = c(1, 1, 0.9)) 
ggsave("3. Output/Fig. 3 Discordance general, hosp, and deceased population national and ECDC classification for NL and Norway.pdf",
       width = 24.5, height = 26, units = "cm", dpi=320, limitsize = FALSE)
}

#### Fig 4. Upset plots discordant general population ####
popsize = BaselineOverview  %>% filter(Morbidity_FHI_COVIDcat != Morbidity_ECDC_COVIDcat)%>% summarise(n=n())
upset_data = BaselineOverviewDiseases %>% filter(Morbidity_FHI_COVIDcat != Morbidity_ECDC_COVIDcat) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) 
upset_data = upset_data %>%  pivot_longer(-id) %>% filter(value==1)%>% filter(grepl("FHI", name)) %>%  disease_names();gc()
upset_data %>% group_by(name) %>% summarise(n=formatC(n(), format = "f", digits = 0), prop = round(n()/nrow(upset_data)*100, digits=3)) %>% arrange(desc(prop))  %>% flextable::flextable()
upset_data = upset_data %>% pivot_wider(names_from = name, values_from = value, values_fill = 0, values_fn = sum) %>%    select(-id); gc()
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F, order.by = "freq",set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
              nintersects = 10, mb.ratio = c(0.3, 0.7))
plot +  grid.text(label = "Norway, National classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_FHI = grid.grab()

upset_data = BaselineOverviewDiseases %>% filter(Morbidity_FHI_COVIDcat != Morbidity_ECDC_COVIDcat) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat"))%>%  pivot_longer(-id) %>% filter(value==1)
upset_data = upset_data %>% filter(grepl("ECDC", name)) %>%  disease_names();gc()
upset_data %>% group_by(name) %>% summarise(n=formatC(n(), format = "f", digits = 0), prop = round(n()/nrow(upset_data)*100, digits=3)) %>% arrange(desc(prop))  %>% flextable::flextable()
upset_data = upset_data %>% pivot_wider(names_from = name, values_from = value, values_fill = 0, values_fn = sum) %>%    select(-id); gc()
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F, order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
              nintersects = 12, mb.ratio = c(0.3, 0.7))
plot +  grid.text(label = "Norway, European classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_ECDC = grid.grab()

UPSETNO = cowplot::plot_grid(UpsetNO_FHI, UpsetNO_ECDC, ncol=1, align = "v", labels=c("B", "D"))
ggsave("3. Output/Fig 4. Upsetplots Discordant.pdf", UPSETNO, width = 18, height = 20, units = "cm", dpi=320, limitsize = FALSE)


#### SFig 1: Upset Hosp & Mort ####
popsize = Inf_hosp_mort %>% filter(!is.na(Hospitalization_start)) %>%   summarise(n=n())

upset_data = Inf_hosp_mort %>% filter(!is.na(Hospitalization_start)) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) %>%  pivot_longer(-id) %>% filter(value==1) 
upset_data = upset_data %>% filter(grepl("FHI", name)) %>%  disease_names();gc()
upset_data %>% group_by(name) %>% summarise(n=formatC(n(), format = "f", digits = 0), prop = round(n()/nrow(upset_data)*100, digits=3)) %>% arrange(desc(prop))  %>% flextable::flextable()
upset_data = upset_data %>% pivot_wider(names_from = name, values_from = value, values_fill = 0, values_fn = sum) %>%    select(-id); gc()
upset_data[upset_data == 2] <- 1
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F,  order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
              nintersects = 9,  
              mb.ratio = c(0.3, 0.7))
plot +  grid.text(label = "Norway, National classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_FHI = grid.grab()

upset_data = Inf_hosp_mort %>% filter(!is.na(Hospitalization_start)) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) %>%  pivot_longer(-id) %>% filter(value==1) 
upset_data = upset_data  %>% filter(grepl("ECDC", name)) %>%  disease_names() %>% 
  filter(!grepl("Neurological disorder", name));gc()
upset_data %>% group_by(name) %>% summarise(n(), n()/popsize$n*100) %>% arrange(desc(`n()`))
upset_data = upset_data %>% pivot_wider(names_from = name, values_from = value, values_fill = 0, values_fn = sum) %>%    select(-id); gc()
upset_data[upset_data == 2] <- 1
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F,  order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
              nintersects = 9,  
              mb.ratio = c(0.3, 0.7))
plot +  grid.text(label = "Norway, European classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_ECDC = grid.grab()


UPSETNO = cowplot::plot_grid(UpsetNO_FHI, UpsetNO_ECDC, ncol=1, align = "v", labels=c("B", "D"));UPSETNO
ggsave("3. Output/Suppl Fig 1. Upsetplots Hosp.pdf", UPSETNO, width = 18, height = 20, units = "cm", dpi=320, limitsize = FALSE)


popsize = Inf_hosp_mort %>% filter(!(is.na(Mortality_Date))) %>%  summarise(n=n())

# Deceased population FHI
upset_data = Inf_hosp_mort %>% filter(!(is.na(Mortality_Date))) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) %>%  pivot_longer(-id) %>% filter(value==1) 
upset_data = upset_data  %>% filter(grepl("FHI", name)) %>%  disease_names();gc()
upset_data %>% group_by(name) %>% summarise(n(), n()/popsize$n*100) %>% arrange(desc(`n()`))
upset_data = upset_data %>%   filter(!grepl("Immuno|obesity", name));gc() # because <5 people
upset_data = upset_data %>% pivot_wider(names_from = name, values_from = value, values_fill = 0, values_fn = sum) %>%    select(-id); gc()
upset_data[upset_data == 2] <- 1
upset_data = as.data.frame(upset_data)
upset(upset_data,   sets = colnames(upset_data), 
      keep.order = F,  order.by = "freq", set_size.show = T,
      mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
      nintersects = 15,   mb.ratio = c(0.3, 0.7)) 
plot +  grid.text(label = "Norway, National classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_FHI = grid.grab()


# Deceased population ECDC
upset_data = Inf_hosp_mort %>% filter(!(is.na(Mortality_Date))) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) %>%  pivot_longer(-id) %>% filter(value==1) 
upset_data = upset_data  %>% filter(grepl("ECDC", name)) %>%  disease_names();gc()
upset_data %>% group_by(name) %>% summarise(n(), n()/popsize$n*100) %>% arrange(desc(`n()`))
upset_data = upset_data %>%   filter(!grepl("Stroke|Live|Neurological", name));gc() # because <5 people
upset_data = upset_data %>% pivot_wider(names_from = name, values_from = value, values_fill = 0, values_fn = sum) %>%    select(-id); gc()
upset_data = as.data.frame(upset_data)
upset(upset_data,   sets = colnames(upset_data), 
      keep.order = F,  order.by = "freq", set_size.show = T,
      mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
      nintersects = 15,   mb.ratio = c(0.3, 0.7)) 
plot +  grid.text(label = "Norway, European classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_ECDC = grid.grab()

UPSETNO = cowplot::plot_grid(UpsetNO_FHI, UpsetNO_ECDC, ncol=1, align = "v", labels=c("B", "D"));UPSETNO
ggsave("3. Output/Suppl Fig 1. Upsetplots Deceased.pdf", UPSETNO, width = 18, height = 20, units = "cm", dpi=320, limitsize = FALSE)

#### SFig 2: Histograms Hosp ####
## Hospitalizations 2020 NL - Dutch classification
data <- read.table(text = "High Moderate Low
                           1 of 2 <10	1 of 2 <10	257
11	10	115
22	40	434
48	72	1011
117	147	2388
350	450	5505
709	1011	6797
1040	2027	7877
545	1978	6071", header = TRUE, stringsAsFactors = FALSE)
data$AgeGroup = c("0-9", "10-19", "20-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80+")
data_long <- data %>%  gather(key = "Morbidity_GR_COVIDcat", value = "Aantal", -AgeGroup) %>%
  mutate(Morbidity_GR_COVIDcat = paste(Morbidity_GR_COVIDcat, "risk", sep=" "))%>%
  mutate(Morbidity_GR_COVIDcat = factor(Morbidity_GR_COVIDcat, levels = c("High risk", 'Moderate risk', 'Low risk'))) %>% arrange(Morbidity_GR_COVIDcat) 
HOSPGRNL1 <- data_long %>%  ggplot(aes(AgeGroup, fill=Morbidity_GR_COVIDcat)) + geom_col(aes(y=Aantal)) + 
  scale_y_continuous(breaks = seq(from = 6000, to = 3900000, by = 6000), labels = scales::comma, limits=c(0,25000), expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + labs(y="\nHospitalizations", title = "The Netherlands, National classification")
HOSPGRNL2 <- data_long  %>%  ggplot(aes(AgeGroup, fill=Morbidity_GR_COVIDcat)) + geom_col(aes(y=Aantal),position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) +  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), expand= c(0.005,0)) + labs(y="\n", fill="Risk", x="Age\n")

## Hospitalizations 2020 NL - EU classification
data <- read.table(text = "High Moderate Low
                        17	0	271
1 of 2 <10	1 of 2 <10	117
1 of 2 <10	1 of 2 <10	448
74	24	1033
186	30	2436
626	53	5626
1531	72	6914
2800	140	8004
2290	159	6145", header = TRUE, stringsAsFactors = FALSE)
data$AgeGroup = c("0-9", "10-19", "20-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80+")
data_long <- data %>%  gather(key = "Morbidity_ECDC_COVIDcat", value = "Aantal", -AgeGroup) %>%
  mutate(Morbidity_ECDC_COVIDcat = paste(Morbidity_ECDC_COVIDcat, "risk", sep=" "))%>%
  mutate(Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat, levels = c("High risk", 'Moderate risk', 'Low risk'))) %>% arrange(Morbidity_ECDC_COVIDcat) 
HOSPECDCNL1 <- data_long %>%   ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_col(aes(y=Aantal)) + 
  scale_y_continuous(breaks = seq(from = 6000, to = 3900000, by = 6000),  labels = scales::comma, limits=c(0,25000), expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + labs(y="\nHospitalizations", title = "The Netherlands, European classification")
HOSPECDCNL2 <- data_long  %>%  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_col(aes(y=Aantal),position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) +  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), expand= c(0.005,0)) + labs(y="\n", fill="Risk", x="Age\n")


## Hospitalizations 2020 NO - FHI classification
HOSPFHI1 <- Inf_hosp_mort %>% filter(!(is.na(AgeGroup) |is.na(Morbidity_FHI_COVIDcat)))   %>% filter(!is.na(Hospitalization_start)) %>% as.data.frame()
HOSPFHI1 %>%  filter(!is.na(AgeGroup)) %>% group_by(AgeGroup, Morbidity_FHI_COVIDcat) %>%  summarise(n(), prop = round(n()/popsize$n*100, digits=3)) %>%      flextable::flextable() 
HOSPFHI1$Morbidity_FHI_COVIDcat <- factor(HOSPFHI1$Morbidity_FHI_COVIDcat, levels = c("Moderate/high risk", "High risk", "Moderate risk", "Low risk"))
HOSPFHI1$Morbidity_FHI_COVIDcat[(HOSPFHI1$AgeGroup=="10-19"|HOSPFHI1$AgeGroup=="20-29") & (HOSPFHI1$Morbidity_FHI_COVIDcat== "High risk" | HOSPFHI1$Morbidity_FHI_COVIDcat== "Moderate risk")] <- "Moderate/high risk"
HOSPFHI1 %>% group_by(AgeGroup, Morbidity_FHI_COVIDcat) %>% summarise(n=n()) %>% print(n=100)

HOSPFHI1 = HOSPFHI1 %>% filter(!AgeGroup=="0-9") %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_FHI_COVIDcat)) + geom_bar() + 
  scale_y_continuous(breaks = seq(from = 100, to = 80000, by = 100), limits = c(0, 500), expand= c(0.005,0), labels = scales::comma) +
  theme_bw() + scale_fill_manual(values=group.colors) +  theme(legend.position="none", axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(), 
                                                               plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) +  labs(y="Hospitalizations", title = "Norway, National classification")

HOSPFHI2 <- Inf_hosp_mort  %>% filter(!(is.na(AgeGroup) |is.na(Morbidity_FHI_COVIDcat))) %>% filter(!is.na(Hospitalization_start)) 
HOSPFHI2$Morbidity_FHI_COVIDcat <- factor(HOSPFHI2$Morbidity_FHI_COVIDcat, levels = c("Moderate/high risk", "High risk", "Moderate risk", "Low risk"))
HOSPFHI2$Morbidity_FHI_COVIDcat[(HOSPFHI2$AgeGroup=="10-19"|HOSPFHI2$AgeGroup=="20-29") & (HOSPFHI2$Morbidity_FHI_COVIDcat== "High risk" | HOSPFHI2$Morbidity_FHI_COVIDcat== "Moderate risk")] <- "Moderate/high risk"
HOSPFHI2 %>% group_by(AgeGroup, Morbidity_FHI_COVIDcat) %>% summarise(n=n())
HOSPFHI2 = HOSPFHI2 %>% filter(!AgeGroup=="0-9") %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_FHI_COVIDcat)) + geom_bar(stat="count", position = "fill") + 
  theme_bw() + scale_fill_manual(values=group.colors) +  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1),legend.position="none", plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), expand= c(0.005,0)) + labs(y="\n\n", x="Age\n")

## Hospitalizations 2020 NO - EU classification
HOSPECDC1 <- Inf_hosp_mort %>% filter(!is.na(AgeGroup))  %>% filter(!(is.na(AgeGroup) |is.na(Morbidity_ECDC_COVIDcat))) %>%   filter(!is.na(Hospitalization_start)) 
HOSPECDC1 %>%  filter(!is.na(AgeGroup)) %>% group_by(AgeGroup, Morbidity_ECDC_COVIDcat) %>%  summarise(n(), prop = round(n()/popsize$n*100, digits=3)) %>%      flextable::flextable() 
HOSPECDC1$Morbidity_ECDC_COVIDcat <- factor(HOSPECDC1$Morbidity_ECDC_COVIDcat, levels = c("Moderate/high risk", "High risk", "Moderate risk", "Low risk"))
HOSPECDC1$Morbidity_ECDC_COVIDcat[(HOSPECDC1$AgeGroup=="10-19"|HOSPECDC1$AgeGroup=="20-29"|HOSPECDC1$AgeGroup=="30-39") & (HOSPECDC1$Morbidity_ECDC_COVIDcat== "High risk" | HOSPECDC1$Morbidity_ECDC_COVIDcat== "Moderate risk")] <- "Moderate/high risk"
HOSPECDC1 %>% group_by(AgeGroup, Morbidity_ECDC_COVIDcat) %>% summarise(n=n()) %>% print(n=100)
HOSPECDC1 = HOSPECDC1 %>% filter(!AgeGroup=="0-9") %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_bar() + 
  scale_y_continuous(breaks = seq(from = 100, to = 80000, by = 100), limits = c(0, 500), expand= c(0.005,0), labels = scales::comma) +
  theme_bw() + scale_fill_manual(values=group.colors) +  theme(legend.position="none", axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(), plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + labs(y="Hospitalizations", title = "Norway, European classification")
HOSPECDC2 <- Inf_hosp_mort   %>% filter(!(is.na(AgeGroup) |is.na(Morbidity_ECDC_COVIDcat))) %>% filter(!is.na(Hospitalization_start)) 
HOSPECDC2$Morbidity_ECDC_COVIDcat <- factor(HOSPECDC2$Morbidity_ECDC_COVIDcat, levels = c("Moderate/high risk", "High risk", "Moderate risk", "Low risk"))
HOSPECDC2$Morbidity_ECDC_COVIDcat[(HOSPECDC2$AgeGroup=="10-19"|HOSPECDC2$AgeGroup=="20-29"|HOSPECDC2$AgeGroup=="30-39") & (HOSPECDC2$Morbidity_ECDC_COVIDcat== "High risk" | HOSPECDC2$Morbidity_ECDC_COVIDcat== "Moderate risk")] <- "Moderate/high risk"
HOSPECDC2 %>% group_by(AgeGroup, Morbidity_ECDC_COVIDcat) %>% summarise(n=n()) %>% print(n=100)
HOSPECDC2 = HOSPECDC2 %>%  filter(!AgeGroup=="0-9") %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_bar(stat="count", position = "fill") + 
  theme_bw() + scale_fill_manual(values=group.colors, labels=c('High', 'Moderate', 'Low')) +  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1), plot.margin = unit(c(0, 0.2, 0.2, 0,2), "cm"))  + scale_y_continuous(labels = function(x) paste0(x*100, "%"), expand= c(0.005,0)) + labs(y="\n\n", x="Age\n")

BARPLOTS  = cowplot::plot_grid(HOSPGRNL1 + theme(axis.text.x = element_blank(),axis.ticks.x = element_blank(),axis.title.x = element_blank()), 
                               HOSPFHI1 + theme(axis.text.x = element_blank(),axis.ticks.x = element_blank(),axis.title.x = element_blank()), 
                               HOSPGRNL2 + theme(legend.position="none"), 
                               HOSPFHI2 + theme(legend.position="none"), 
                               HOSPECDCNL1 + theme(axis.text.x = element_blank(),axis.ticks.x = element_blank(),axis.title.x = element_blank()), 
                               HOSPECDC1 + theme(axis.text.x = element_blank(),axis.ticks.x = element_blank(),axis.title.x = element_blank()), 
                               HOSPECDCNL2 + theme(legend.position="none"), 
                               HOSPECDC2 + theme(legend.position="none"),
                               align = "v", ncol=2, rel_heights = c(1,1.3, 1,1.3),
                               labels=c("A", "B", "", "", "C", "D", "", ""))      
legend <- cowplot::get_legend(HOSPGRNL1+  theme(legend.position="bottom", legend.title = element_text(size = 14), legend.text = element_text(size = 14))+ 
                                scale_fill_manual(values=group.colors, labels=c('High', 'Moderate', 'Low')) + labs(fill="Risk due to chronic medical conditions")) 
cowplot::plot_grid(legend, BARPLOTS, ncol=1, nrow = 2, rel_heights = c(0.045, 1))    
#ggsave("3. Output/Suppl Fig 2. Barplots Hospitalizations by age and national and ECDC classification for NL and Norway.pdf", width = 24.5, height = 20, units = "cm", dpi=320, limitsize = FALSE)

## Deaths 2020 NL - NL classification
data <- read.table(text = "High Moderate Low
                         one of 2 <10	one of 2 <10	52
one of 2 <10	one of 2 <10	206
176	173	661
348	611	1679
234	767	2224", header = TRUE, stringsAsFactors = FALSE)
data$AgeGroup = c("40-49", "50-59", "60-69", "70-79", "80+")
data_long <- data %>%  gather(key = "Morbidity_GR_COVIDcat", value = "Aantal", -AgeGroup) %>%
  mutate(Morbidity_GR_COVIDcat = paste(Morbidity_GR_COVIDcat, "risk", sep=" "))%>%
  mutate(Morbidity_GR_COVIDcat = factor(Morbidity_GR_COVIDcat, levels = c("High risk", 'Moderate risk', 'Low risk'))) %>% arrange(Morbidity_GR_COVIDcat) 
MORTGRNL1 <- data_long %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_GR_COVIDcat)) + geom_col(aes(y=Aantal)) + 
  scale_y_continuous(breaks = seq(from = 500, to = 3900000, by = 500), labels = scales::comma, limits=c(0,3000), expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + labs(y="\nDeaths\n", title = "The Netherlands, National classification")
MORTGRNL2 <- data_long  %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_GR_COVIDcat)) + geom_col(aes(y=Aantal),position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) +  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), expand= c(0.005,0)) + labs(y="\n", fill="Risk", x="Age\n")

## Deaths 2020 NL - EU classification
data <- read.table(text = "Moderate/high  High Moderate Low
                      one of 2 <10	one of 2 <10	54
one of 2 <10	one of 2 <10	213
317	15	678
889	38	1711
914	68	2243", header = TRUE, stringsAsFactors = FALSE)
data$AgeGroup = c("40-49", "50-59", "60-69", "70-79", "80+")
data_long <- data %>%  gather(key = "Morbidity_ECDC_COVIDcat", value = "Aantal", -AgeGroup) %>%
  mutate(Morbidity_ECDC_COVIDcat = paste(Morbidity_ECDC_COVIDcat, "risk", sep=" "))%>%
  mutate(Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat, levels = c("Moderate.high risk", "High risk", 'Moderate risk', 'Low risk'))) %>% arrange(Morbidity_ECDC_COVIDcat) 
MORTECDCNL1 <- data_long %>% filter(AgeGroup %in% c("40-49", "50-59", "60-69", "70-79", "80+")) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_col(aes(y=Aantal)) + 
  scale_y_continuous(breaks = seq(from = 500, to = 3900000, by = 500), labels = scales::comma, limits=c(0,3000), expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + labs(y="\nDeaths\n", title = "The Netherlands, European classification")
MORTECDCNL2 <- data_long  %>% filter(AgeGroup %in% c("40-49", "50-59", "60-69", "70-79", "80+")) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_col(aes(y=Aantal),position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) +  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), expand= c(0.005,0)) + labs(y="\n", fill="Risk", x="Age\n")


## Deaths 2020 NO - FHI classification
MORTFHI1 <- Inf_hosp_mort %>% filter(!(is.na(AgeGroup)|is.na(Morbidity_FHI_COVIDcat)))    %>% filter(!is.na(Mortality_Date)) %>%   
  filter(AgeGroup %in% c("40-49", "50-59", "60-69", "70-79", "80+")) %>%
  ggplot(aes(AgeGroup, fill=Morbidity_FHI_COVIDcat)) + geom_bar() + 
  scale_y_continuous(breaks = seq(from = 50, to = 80000, by = 50), limits = c(0, 350), expand= c(0.005,0), labels = scales::comma) +
  theme_bw() + scale_fill_manual(values=group.colors) +  theme(legend.position="none", axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(), 
                                                               plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + labs(y="Deaths\n", title = "Norway, National classification")
MORTFHI2 <- Inf_hosp_mort  %>% filter(!(is.na(AgeGroup)|is.na(Morbidity_FHI_COVIDcat))) %>% filter(!is.na(Mortality_Date)) %>%   
  filter(AgeGroup %in% c("40-49", "50-59", "60-69", "70-79", "80+")) %>%  ggplot(aes(AgeGroup, fill=Morbidity_FHI_COVIDcat)) + geom_bar(stat="count", position = "fill") + 
  theme_bw() + scale_fill_manual(values=group.colors) +  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1),legend.position="none", plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), expand= c(0.005,0)) + labs(y="\n\n", x="Age\n")


## Deaths 2020 NO - EU classification
MORTECDC1 <- Inf_hosp_mort %>% filter(!(is.na(AgeGroup)|is.na(Morbidity_ECDC_COVIDcat)))   %>% filter(!is.na(Mortality_Date)) %>%    
  filter(AgeGroup %in% c("40-49", "50-59", "60-69", "70-79", "80+")) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_bar() + 
  scale_y_continuous(breaks = seq(from = 50, to = 80000, by = 50), limits = c(0, 350), expand= c(0.005,0), labels = scales::comma) +
  theme_bw() + scale_fill_manual(values=group.colors) +  theme(legend.position="none", axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(), plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + labs(y="Deaths\n", title = "Norway, European classification")
MORTECDC2 <- Inf_hosp_mort  %>% filter(!(is.na(AgeGroup)|is.na(Morbidity_ECDC_COVIDcat))) %>% filter(!is.na(Mortality_Date)) %>%  
  filter(AgeGroup %in% c("40-49", "50-59", "60-69", "70-79", "80+")) %>%  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_bar(stat="count", position = "fill") + 
  theme_bw() + scale_fill_manual(values=group.colors) +  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1),legend.position="none", plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), expand= c(0.005,0)) + labs(y="\n\n", x="Age\n")



BARPLOTS  = cowplot::plot_grid(MORTGRNL1 + theme(axis.text.x = element_blank(),axis.ticks.x = element_blank(),axis.title.x = element_blank()), 
                               MORTFHI1 + theme(axis.text.x = element_blank(),axis.ticks.x = element_blank(),axis.title.x = element_blank()), 
                               MORTGRNL2 + theme(legend.position="none"), 
                               MORTFHI2 + theme(legend.position="none"), 
                               MORTECDCNL1 + theme(axis.text.x = element_blank(),axis.ticks.x = element_blank(),axis.title.x = element_blank()),
                               MORTECDC1 + theme(axis.text.x = element_blank(),axis.ticks.x = element_blank(),axis.title.x = element_blank()),
                               MORTECDCNL2 + theme(legend.position="none"),
                               MORTECDC2 + theme(legend.position="none"),
                               align = "v", ncol=2, rel_heights = c(1,1.3, 1,1.3, 2),
                               labels=c("A", "B", "", "", "C", "D", "", "", "E", "F"))
legend <- cowplot::get_legend(MORTGRNL1+  theme(legend.position="bottom", legend.title = element_text(size = 14), legend.text = element_text(size = 14))+ 
                                scale_fill_manual(values=group.colors, labels=c('High', 'Moderate', 'Low')) + labs(fill="Risk due to chronic medical conditions")) 

cowplot::plot_grid(legend, BARPLOTS, ncol=1, nrow = 2, rel_heights = c(0.045, 1))    
ggsave("3. Output/Suppl Fig 2. Barplots Mortality national and ECDC classification for NL and Norway.pdf", width = 24.5, height = 20, units = "cm", dpi=320, limitsize = FALSE)






#### SFig 3 Upset Discordant Hosp & Mort ####
popsize = Inf_hosp_mort %>% filter(!(is.na(Hospitalization_start) | (Morbidity_FHI_COVIDcat == Morbidity_ECDC_COVIDcat))) %>%   summarise(n=n())

upset_data = Inf_hosp_mort %>% filter(!(is.na(Hospitalization_start) | (Morbidity_FHI_COVIDcat == Morbidity_ECDC_COVIDcat))) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) %>%  pivot_longer(-id) %>% filter(value==1) 
upset_data = upset_data %>% filter(grepl("FHI", name)) %>%  disease_names();gc()
upset_data %>% group_by(name) %>% summarise(n=formatC(n(), format = "f", digits = 0), prop = round(n()/nrow(upset_data)*100, digits=3)) %>% arrange(desc(prop))  %>% flextable::flextable()
upset_data = upset_data %>% pivot_wider(names_from = name, values_from = value, values_fill = 0, values_fn = sum) %>%    select(-id); gc()
upset_data[upset_data == 2] <- 1
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F,  order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
              nintersects = 14,  
              mb.ratio = c(0.3, 0.7))
plot +  grid.text(label = "Norway, National classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_FHI = grid.grab()

upset_data = Inf_hosp_mort %>% filter(!(is.na(Hospitalization_start) | (Morbidity_FHI_COVIDcat == Morbidity_ECDC_COVIDcat))) %>% 
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) %>%  pivot_longer(-id) %>% filter(value==1) 
upset_data = upset_data  %>% filter(grepl("ECDC", name)) %>%  disease_names() %>% 
  filter(!grepl("Neurological disorder|Immunodeficiency|Anemia|Liver disease", name));gc()
upset_data %>% group_by(name) %>% summarise(n=formatC(n(), format = "f", digits = 0), prop = round(n()/nrow(upset_data)*100, digits=3)) %>% arrange(desc(prop))  %>% flextable::flextable()
upset_data = upset_data %>% pivot_wider(names_from = name, values_from = value, values_fill = 0, values_fn = sum) %>%    select(-id); gc()
upset_data[upset_data == 2] <- 1
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F,  order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
              nintersects = 9,  
              mb.ratio = c(0.3, 0.7))
plot +  grid.text(label = "Norway, European classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_ECDC = grid.grab()


UPSETNO = cowplot::plot_grid(UpsetNO_FHI, UpsetNO_ECDC, ncol=1, align = "v", labels=c("B", "D"));UPSETNO
ggsave("3. Output/SFig 1a. Upsetplots Discordant Hosp.pdf", UPSETNO, width = 18, height = 20, units = "cm", dpi=320, limitsize = FALSE)


popsize = Inf_hosp_mort %>% filter(!is.na(Mortality_Date)) %>%  summarise(n=n())

# Deceased population FHI
upset_data = Inf_hosp_mort %>% filter(!(is.na(Mortality_Date) | (Morbidity_FHI_COVIDcat == Morbidity_ECDC_COVIDcat))) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) %>%  pivot_longer(-id) %>% filter(value==1) 
upset_data = upset_data  %>% filter(grepl("FHI", name)) %>%  disease_names() %>% 
  filter(!grepl("obesity|Kidney", name));gc()
upset_data %>% group_by(name) %>% summarise(n=formatC(n(), format = "f", digits = 0), prop = round(n()/nrow(upset_data)*100, digits=3)) %>% arrange(desc(prop))  %>% flextable::flextable()
upset_data = upset_data %>% pivot_wider(names_from = name, values_from = value, values_fill = 0, values_fn = sum) %>%    select(-id); gc()
upset_data = as.data.frame(upset_data)
upset(upset_data,   sets = colnames(upset_data), 
      keep.order = F,  order.by = "freq", set_size.show = T,
      mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
      nsets = 4, nintersects = 10,   mb.ratio = c(0.3, 0.7)) 
plot +  grid.text(label = "Norway, National classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_FHI = grid.grab()


# Deceased population ECDC
upset_data = Inf_hosp_mort %>% filter(!(is.na(Mortality_Date) | (Morbidity_FHI_COVIDcat == Morbidity_ECDC_COVIDcat))) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) %>%  pivot_longer(-id) %>% filter(value==1) 
upset_data = upset_data  %>% filter(grepl("ECDC", name)) %>%  disease_names();gc()
upset_data %>% group_by(name) %>% summarise(n=formatC(n(), format = "f", digits = 0), prop = round(n()/nrow(upset_data)*100, digits=3)) %>% arrange(desc(prop))  %>% flextable::flextable()
upset_data = upset_data %>%   filter(!grepl("Stroke|Live|Anemia", name));gc() # because <5 people
upset_data = upset_data %>% pivot_wider(names_from = name, values_from = value, values_fill = 0, values_fn = sum) %>%    select(-id); gc()
upset_data = as.data.frame(upset_data)
upset(upset_data,   sets = colnames(upset_data), 
      keep.order = F,  order.by = "freq", set_size.show = T,
      mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
      nintersects = 9,   mb.ratio = c(0.3, 0.7)) 
plot +  grid.text(label = "Norway, European classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_ECDC = grid.grab()

UPSETNO = cowplot::plot_grid(UpsetNO_FHI, UpsetNO_ECDC, ncol=1, align = "v", labels=c("B", "D"));UPSETNO
ggsave("3. Output/SFig 3 Upsetplots Discordant_Deceased.pdf", UPSETNO, width = 18, height = 20, units = "cm", dpi=320, limitsize = FALSE)


###

popsize = Inf_hosp_mort %>% filter(!(is.na(Hospitalization_start) | (Morbidity_FHI_COVIDcat == Morbidity_RIVM_COVIDcat))) %>%   summarise(n=n())

upset_data = Inf_hosp_mort %>% filter(!(is.na(Hospitalization_start) | (Morbidity_FHI_COVIDcat == Morbidity_RIVM_COVIDcat))) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) %>%  pivot_longer(-id) %>% filter(value==1) 
upset_data = upset_data %>% filter(grepl("FHI", name)) %>%  disease_names()%>% 
  filter(!grepl("Immunodeficiency|obesity", name));gc();gc()
upset_data %>% group_by(name) %>% summarise(n(), n()/popsize$n*100) %>% arrange(desc(`n()`))
upset_data = upset_data %>% pivot_wider(names_from = name, values_from = value, values_fill = 0, values_fn = sum) %>%    select(-id); gc()
upset_data[upset_data == 2] <- 1
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F,  order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
              nintersects = 10,  
              mb.ratio = c(0.3, 0.7))
plot +  grid.text(label = "Hospitalized Norwegian population, National classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_FHI_hosp = grid.grab()


popsize = Inf_hosp_mort %>% filter(!(is.na(Mortality_Date)| (Morbidity_FHI_COVIDcat == Morbidity_RIVM_COVIDcat))) %>%  summarise(n=n())

# Deceased population FHI
upset_data = Inf_hosp_mort %>% filter(!(is.na(Mortality_Date) | (Morbidity_FHI_COVIDcat == Morbidity_RIVM_COVIDcat))) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) %>%  pivot_longer(-id) %>% filter(value==1) 
upset_data = upset_data  %>% filter(grepl("FHI", name)) %>%  disease_names() %>% 
  filter(!grepl("Reduced|Immunodeficiency|Cancer|Stroke", name));gc()
upset_data %>% group_by(name) %>% summarise(n(), n()/popsize$n*100) %>% arrange(desc(`n()`))
upset_data = upset_data %>% pivot_wider(names_from = name, values_from = value, values_fill = 0, values_fn = sum) %>%    select(-id); gc()
upset_data = as.data.frame(upset_data)
upset(upset_data,   sets = colnames(upset_data), 
      keep.order = F,  order.by = "freq", set_size.show = T,
      mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
      nsets = 4, nintersects = 3,   mb.ratio = c(0.3, 0.7)) 
plot +  grid.text(label = "Deceased Norwegian population, National classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_FHI_mort = grid.grab()


UPSETNO = cowplot::plot_grid(UpsetNO_FHI_hosp, UpsetNO_FHI_mort, ncol=1, align = "v", labels=c("B", "D"));UPSETNO
ggsave("3. Output/Suppl. Fig 3. Upsetplots Discordant NO NL Hosp and mort.pdf", UPSETNO, width = 18, height = 20, units = "cm", dpi=320, limitsize = FALSE)




#### SFig 4. Discordance general, hospitalized and deceased population national classifications ####
# A) Discordance Population the Netherlands
# B) Discordance Population Norway
# C) Discordance Hospitalized Population the Netherlands 
# D) Discordance Hospitalized Population the Norway 
# E) Discordance Deceased Population the Netherlands 
# F) Discordance Deceased Population the Norway 

# A) Discordance Population the Netherlands
{data <- read.table(text = "RIVM	FHI	n
hoog        	hoog        	123175
hoog        	laag        	1383
hoog        	medium      	21698
laag        	hoog        	29645
laag        	laag        	16789678
laag        	medium      	50523
medium      	hoog        	21111
medium      	laag        	59694
medium      	medium      	305372", header = TRUE, stringsAsFactors = FALSE)
long_format <- data.frame(FHI = rep(data$FHI, data$n), RIVM = rep(data$RIVM, data$n))
long_format$FHI <- factor(long_format$FHI, levels = c("hoog", "medium", "laag"))
long_format$RIVM <- factor(long_format$RIVM, levels = c("hoog", "medium", "laag"))
summary = caret::confusionMatrix(data = long_format$FHI, reference = long_format$RIVM)
Total = sum(data$n)
NL_NO_Baseline_RIVM = data  %>%  group_by(RIVM) %>% summarise(n = sum(n), FHI = "Total")
FHI = data  %>%  group_by(FHI) %>% summarise(n = sum(n), RIVM = "Total")
NL_NO_Baseline = bind_rows(data, NL_NO_Baseline_RIVM, NL_NO_Baseline_FHI) %>% add_row(FHI = "Total", RIVM = "Total", n = Total)
NL_NO_Baseline = NL_NO_Baseline %>% 
  mutate(prop=n/Total, RIVM = factor(RIVM, levels = c("hoog", 'medium', 'laag', 'Total')), FHI = factor(FHI, levels = c("Total", 'laag', 'medium', "hoog"))) %>%
  ggplot(aes(x=RIVM, y=FHI, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(FHI == RIVM, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(FHI != RIVM, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="Dutch classification", y="Norwegian\nclassification", title="The Netherlands; General population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 1.1% (95%CI 1.1−1.1%)
Concordance = 98.9% (95%CI 98.9−98.9%)") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 

# B) Discordance Population Norway
NO_NL_Baseline=BaselineOverview 
NO_NL_Baseline  %>% group_by(Morbidity_FHI_COVIDcat,Morbidity_RIVM_COVIDcat) %>%  summarise(n=formatC(n(), format = "f", digits = 0), prop = round(n()/nrow(NO_NL_Baseline)*100, digits=3))  %>% flextable::flextable() 
NO_NL_Baseline$Morbidity_RIVM_COVIDcat <- factor(NO_NL_Baseline$Morbidity_RIVM_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
NO_NL_Baseline$Morbidity_FHI_COVIDcat <- factor(NO_NL_Baseline$Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
summary = caret::confusionMatrix(data = NO_NL_Baseline$Morbidity_RIVM_COVIDcat, reference = NO_NL_Baseline$Morbidity_FHI_COVIDcat)
Total = NO_NL_Baseline %>% summarise(n=n())
NO_NL_Baseline = NO_NL_Baseline %>%   mutate(N=n()) %>% group_by(Morbidity_FHI_COVIDcat, Morbidity_RIVM_COVIDcat) %>% summarise(n=n())
NO_NL_Baseline_FHI = NO_NL_Baseline  %>%  group_by(Morbidity_FHI_COVIDcat) %>% summarise(n = sum(n), Morbidity_RIVM_COVIDcat = "Total")
NO_NL_Baseline_RIVM = NO_NL_Baseline  %>%  group_by(Morbidity_RIVM_COVIDcat) %>% summarise(n = sum(n), Morbidity_FHI_COVIDcat = "Total")
NO_NL_Baseline = bind_rows(NO_NL_Baseline, NO_NL_Baseline_FHI, NO_NL_Baseline_RIVM)%>% ungroup() %>% add_row(Morbidity_RIVM_COVIDcat = "Total", Morbidity_FHI_COVIDcat = "Total", n = as.numeric(Total$n)) %>% ungroup()
NO_NL_Baseline = NO_NL_Baseline %>%   mutate(prop = as.numeric(n/Total$n))  %>% 
  mutate(Morbidity_FHI_COVIDcat = factor(Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk", 'Total')), Morbidity_RIVM_COVIDcat = factor(Morbidity_RIVM_COVIDcat, levels = c("Total", "Low risk", "Moderate risk", "High risk"))) %>%
  ggplot(aes(x=Morbidity_FHI_COVIDcat, y=Morbidity_RIVM_COVIDcat, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(Morbidity_RIVM_COVIDcat == Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(Morbidity_RIVM_COVIDcat != Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="Norwegian classification", y="Dutch\nclassification", title="Norway; General population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 11.7% (95%CI 11.7−11.8%)
Concordance = 88.3% (95%CI 88.3−88.3%)") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 

# C) Discordance Hosp Population the Netherlands
data <- read.table(text = "RIVM ECDC n
hoog	hoog	2384
hoog	medium	450
hoog	laag	15
medium	hoog	576
medium	medium	4188
medium	laag	995
laag	hoog	42
laag	medium	28
laag	laag	30385", header = TRUE, stringsAsFactors = FALSE)
long_format <- data.frame(ECDC = rep(data$ECDC, data$n), RIVM = rep(data$RIVM, data$n))
long_format$ECDC <- factor(long_format$ECDC, levels = c("hoog", "medium", "laag"))
long_format$RIVM <- factor(long_format$RIVM, levels = c("hoog", "medium", "laag"))
#caret::confusionMatrix(data = long_format$ECDC, reference = long_format$RIVM)
Total = sum(data$n)
NL_NO_Hosp_RIVM = data  %>%  group_by(RIVM) %>% summarise(n = sum(n), ECDC = "Total")
NL_NO_Hosp_ECDC = data  %>%  group_by(ECDC) %>% summarise(n = sum(n), RIVM = "Total")
NL_NO_Hosp = bind_rows(data, NL_NO_Hosp_RIVM, NL_NO_Hosp_ECDC) %>% add_row(ECDC = "Total", RIVM = "Total", n = Total)
NL_NO_Hosp = NL_NO_Hosp %>% 
  mutate(prop=n/Total, RIVM = factor(RIVM, levels = c("hoog", 'medium', 'laag', 'Total')), ECDC = factor(ECDC, levels = c("Total", 'laag', 'medium', "hoog"))) %>%
  ggplot(aes(x=RIVM, y=ECDC, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(ECDC == RIVM, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(ECDC != RIVM, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="Dutch classification", y="Norwegian\nclassification", title="The Netherlands; Hospitalized population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 5.4% (95%CI 5.2−5.6%)
Concordance = 94.6% (95%CI 94.4−94.8%)") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 

# D) Discordance Hosp Population Norway
NO_NL_Hosp= Inf_hosp_mort %>% filter(!(is.na(AgeGroup) |is.na(Morbidity_FHI_COVIDcat)))   %>% filter(!is.na(Hospitalization_start))  
NO_NL_Hosp  %>% group_by(Morbidity_FHI_COVIDcat,Morbidity_RIVM_COVIDcat) %>%  summarise(n=formatC(n(), format = "f", digits = 0), prop = round(n()/nrow(NO_NL_Hosp)*100, digits=3))  %>% flextable::flextable() 
NO_NL_Hosp$Morbidity_RIVM_COVIDcat <- factor(NO_NL_Hosp$Morbidity_RIVM_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
NO_NL_Hosp$Morbidity_FHI_COVIDcat <- factor(NO_NL_Hosp$Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
caret::confusionMatrix(data = NO_NL_Hosp$Morbidity_RIVM_COVIDcat, reference = NO_NL_Hosp$Morbidity_FHI_COVIDcat)
Total = NO_NL_Hosp %>% summarise(n=n())
NO_NL_Hosp = NO_NL_Hosp %>%   mutate(N=n()) %>% group_by(Morbidity_FHI_COVIDcat, Morbidity_RIVM_COVIDcat) %>% summarise(n=n())
NO_NL_Hosp_FHI = NO_NL_Hosp  %>%  group_by(Morbidity_FHI_COVIDcat) %>% summarise(n = sum(n), Morbidity_RIVM_COVIDcat = "Total")
NO_NL_Hosp_RIVM = NO_NL_Hosp  %>%  group_by(Morbidity_RIVM_COVIDcat) %>% summarise(n = sum(n), Morbidity_FHI_COVIDcat = "Total")
NO_NL_Hosp = bind_rows(NO_NL_Hosp, NO_NL_Hosp_FHI, NO_NL_Hosp_RIVM)%>% ungroup() %>% add_row(Morbidity_RIVM_COVIDcat = "Total", Morbidity_FHI_COVIDcat = "Total", n = as.numeric(Total$n)) %>% ungroup()
NO_NL_Hosp = NO_NL_Hosp %>%   mutate(prop = as.numeric(n/Total$n))  %>% 
  mutate(Morbidity_FHI_COVIDcat = factor(Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk", 'Total')), Morbidity_RIVM_COVIDcat = factor(Morbidity_RIVM_COVIDcat, levels = c("Total", "Low risk", "Moderate risk", "High risk"))) %>%
  ggplot(aes(x=Morbidity_FHI_COVIDcat, y=Morbidity_RIVM_COVIDcat, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(Morbidity_RIVM_COVIDcat == Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(Morbidity_RIVM_COVIDcat != Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="Norwegian classification", y="Dutch\nclassification", title="Norway; Hospitalized population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 20.9% (95%CI 19.2−22.6%)
Concordance = 79.1% (95%CI 77.4−80.8%)") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 


# E) Discordance Mort Population the Netherlands
data <- read.table(text = "RIVM ECDC n
hoog	hoog	732
hoog	medium	104
hoog	laag	<10
medium	hoog	218
medium	medium	1180
medium	laag	188
laag	hoog	12
laag	medium	<10
laag	laag	4824", header = TRUE, stringsAsFactors = FALSE)
long_format <- data.frame(ECDC = rep(data$ECDC, data$n), RIVM = rep(data$RIVM, data$n))
long_format$ECDC <- factor(long_format$ECDC, levels = c("hoog", "medium", "laag"))
long_format$RIVM <- factor(long_format$RIVM, levels = c("hoog", "medium", "laag"))
caret::confusionMatrix(data = long_format$ECDC, reference = long_format$RIVM)
Total = sum(data$n)
NL_NO_Mort_RIVM = data  %>%  group_by(RIVM) %>% summarise(n = sum(n), ECDC = "Total")
NL_NO_Mort_ECDC = data  %>%  group_by(ECDC) %>% summarise(n = sum(n), RIVM = "Total")
NL_NO_Mort = bind_rows(data, NL_NO_Mort_RIVM, NL_NO_Mort_ECDC) %>% add_row(ECDC = "Total", RIVM = "Total", n = Total)
NL_NO_Mort = NL_NO_Mort %>% 
  mutate(prop=n/Total, RIVM = factor(RIVM, levels = c("hoog", 'medium', 'laag', 'Total')), ECDC = factor(ECDC, levels = c("Total", 'laag', 'medium', "hoog"))) %>%
  ggplot(aes(x=RIVM, y=ECDC, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(ECDC == RIVM, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(ECDC != RIVM, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="Dutch classification", y="Norwegian\nclassification", title="The Netherlands; Deceased population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 7.3% (95%CI 6.7-7.9%)
Concordance = 92.7% (95%CI 92.1-93.3%)") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 

# F) Discordance Mort Population Norway
NO_NL_Mort= Inf_hosp_mort %>% filter(!(is.na(AgeGroup) |is.na(Morbidity_FHI_COVIDcat)))   %>% filter(!is.na(Mortality_Date))  
NO_NL_Mort  %>% group_by(Morbidity_FHI_COVIDcat,Morbidity_RIVM_COVIDcat) %>%  summarise(n=formatC(n(), format = "f", digits = 0), prop = round(n()/nrow(NO_NL_Mort)*100, digits=3))  %>% flextable::flextable() 
NO_NL_Mort$Morbidity_RIVM_COVIDcat <- factor(NO_NL_Mort$Morbidity_RIVM_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
NO_NL_Mort$Morbidity_FHI_COVIDcat <- factor(NO_NL_Mort$Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
caret::confusionMatrix(data = NO_NL_Mort$Morbidity_RIVM_COVIDcat, reference = NO_NL_Mort$Morbidity_FHI_COVIDcat)
Total = NO_NL_Mort %>% summarise(n=n())
NO_NL_Mort = NO_NL_Mort %>%   mutate(N=n()) %>% group_by(Morbidity_FHI_COVIDcat, Morbidity_RIVM_COVIDcat) %>% summarise(n=n())
NO_NL_Mort_FHI = NO_NL_Mort  %>%  group_by(Morbidity_FHI_COVIDcat) %>% summarise(n = sum(n), Morbidity_RIVM_COVIDcat = "Total")
NO_NL_Mort_RIVM = NO_NL_Mort  %>%  group_by(Morbidity_RIVM_COVIDcat) %>% summarise(n = sum(n), Morbidity_FHI_COVIDcat = "Total")
NO_NL_Mort = bind_rows(NO_NL_Mort, NO_NL_Mort_FHI, NO_NL_Mort_RIVM)%>% ungroup() %>% add_row(Morbidity_RIVM_COVIDcat = "Total", Morbidity_FHI_COVIDcat = "Total", n = as.numeric(Total$n)) %>% ungroup()
NO_NL_Mort = NO_NL_Mort %>%   mutate(prop = as.numeric(n/Total$n))  %>% 
  mutate(Morbidity_FHI_COVIDcat = factor(Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk", 'Total')), Morbidity_RIVM_COVIDcat = factor(Morbidity_RIVM_COVIDcat, levels = c("Total", "Low risk", "Moderate risk", "High risk"))) %>%
  ggplot(aes(x=Morbidity_FHI_COVIDcat, y=Morbidity_RIVM_COVIDcat, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(Morbidity_RIVM_COVIDcat == Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(Morbidity_RIVM_COVIDcat != Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="Norwegian classification", y="Dutch\nclassification", title="Norway; Deceased population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 18.5% (95%CI 15.2−22.1%)
Concordance = 81.5% (95%CI 77.9−84.8%))") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 

# Save as figure
cowplot::plot_grid(NL_NO_Baseline, NO_NL_Baseline, NL_NO_Hosp, NO_NL_Hosp, NL_NO_Mort, NO_NL_Mort, 
                   align = "v", ncol=2, labels=c("A", "B","C", "D", "E", "F"), rel_heights = c(1, 1, 0.9)) 
ggsave("3. Output/SFig. 4 Discordance general, hosp, and deceased population national classifications for NL and Norway.pdf",
       width = 24.5, height = 26, units = "cm", dpi=320, limitsize = FALSE)
}

#### Compare performance classifications in predicting severe COVID-19 - Hospitalizations ####
Hosp = Inf_hosp_mort %>% filter(!is.na(Hospitalization_start)) %>% arrange(Hospitalization_start) %>% distinct(id, .keep_all = T) %>% select(id, Hospitalization_start)
BaselineHosp = merge(BaselineOverview, Hosp, by="id", all.x=T) %>%   
  mutate(Hosp = ifelse(is.na(Hospitalization_start), 0, 1),
         Morbidity_FHI_COVIDcat = factor(as.character(Morbidity_FHI_COVIDcat), levels = c("Low risk", "Moderate risk", "High risk")),
         Morbidity_ECDC_COVIDcat = factor(as.character(Morbidity_ECDC_COVIDcat), levels = c("Low risk", "Moderate risk", "High risk"))) %>% 
  select(id, Hosp, contains("COVIDcat"))

## pred functie by glm
model1 <- glm(Hosp ~ Morbidity_FHI_COVIDcat, data = BaselineHosp)
model2 <- glm(Hosp ~ Morbidity_ECDC_COVIDcat, data = BaselineHosp)

predmodel1 <- predict(model1, type="response", newdata=BaselineHosp)
predmodel2 <- predict(model2, type="response", newdata=BaselineHosp)
predmodels = cbind(BaselineHosp, predmodel1, predmodel2)
print(head(predmodels, 2))

predmodels = predmodels %>%
  mutate(Hosp = as.numeric(Hosp), 
         se1 = (predmodel1 - Hosp)^2,
         se2 = (predmodel2 - Hosp)^2)

cat("MSE National classification:", mean((predmodels$predmodel1 - predmodels$Hosp)^2),  "; SD:", sd((predmodels$predmodel1 - predmodels$Hosp)^2), "\n")
cat("MSE European classificaiton:", mean((predmodels$predmodel2 - predmodels$Hosp)^2),  "; SD:", sd((predmodels$predmodel2 - predmodels$Hosp)^2), "\n")

# check normality
e1071::skewness(mse_diff); e1071::kurtosis(mse_diff)

# Paired t-test on mse classifications
t.test(predmodels$se1, predmodels$se2, paired = TRUE)

# If data is not normally distributed or you prefer non-parametric test
wilcox.test(predmodels$se1, predmodels$se2, paired = TRUE)


#ROC Curve and AUC
library(pROC)
roc_n <- pROC::roc(BaselineHosp$Hosp, predict(model1, type = "response"))
roc_eu <- pROC::roc(BaselineHosp$Hosp, predict(model2, type = "response"))
roc.test(roc_n, roc_eu, method = "delong")


# sensitivity, specificity, PPV, and NPV
crosstableclass = BaselineHosp %>% 
  mutate(Morbidity_FHI_COVIDcat_HM = as.factor(ifelse(Morbidity_FHI_COVIDcat =="High risk" | Morbidity_FHI_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Morbidity_ECDC_COVIDcat_HM = as.factor(ifelse(Morbidity_ECDC_COVIDcat =="High risk" | Morbidity_ECDC_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Hosp_PN = as.factor(ifelse(Hosp==1, "Positive", "Negative")))
confusionMatrix(data = crosstableclass$Morbidity_FHI_COVIDcat_HM, reference = crosstableclass$Hosp_PN, positive = "Positive")
confusionMatrix(data = crosstableclass$Morbidity_ECDC_COVIDcat_HM, reference = crosstableclass$Hosp_PN, positive = "Positive")





#### Compare classifications in predicting severe COVID-19 - Mortality ####
Mort = Inf_hosp_mort %>% filter(!is.na(Mortality_Date)) %>% arrange(Mortality_Date) %>% distinct(id, .keep_all = T) %>% select(id, Mortality_Date)
BaselineMort = merge(BaselineOverview, Mort, by="id", all.x=T) %>%   
  mutate(Mort = ifelse(is.na(Mortality_Date), 0, 1)) %>% select(id, Gender, Age, Mort, contains("COVIDcat")) %>%
  mutate(Morbidity_FHI_COVIDcat = factor(as.character(Morbidity_FHI_COVIDcat), levels = c("Low risk", "Moderate risk", "High risk")),
         Morbidity_ECDC_COVIDcat = factor(as.character(Morbidity_ECDC_COVIDcat), levels = c("Low risk", "Moderate risk", "High risk")))

## pred functie by glm
model1 <- glm(Mort ~ Morbidity_FHI_COVIDcat, data = BaselineMort)
model2 <- glm(Mort ~ Morbidity_ECDC_COVIDcat, data = BaselineMort)

predmodel1 <- predict(model1, type="response", newdata=BaselineMort)
predmodel2 <- predict(model2, type="response", newdata=BaselineMort)
predmodels = cbind(BaselineMort, predmodel1, predmodel2)
print(head(predmodels, 2))

predmodels = predmodels %>%
  mutate(Mort = as.numeric(Mort), 
         se1 = (predmodel1 - Mort)^2,
         se2 = (predmodel2 - Mort)^2,
         ae1 = abs(Mort - predmodel1),
         ae2 = abs(Mort - predmodel2))


cat("MAE National classification:", mean(predmodels$ae1),  "; SD:", sd(predmodels$ae2), "\n")
cat("MAE European classification:", mean(predmodels$ae2),  "; SD:", sd(predmodels$ae2), "\n")

cat("MSE National classification:", mean((predmodels$predmodel1 - predmodels$Mort)^2),  "; SD:", sd((predmodels$predmodel1 - predmodels$Mort)^2), "\n")
cat("MSE European classificaiton:", mean((predmodels$predmodel2 - predmodels$Mort)^2),  "; SD:", sd((predmodels$predmodel2 - predmodels$Mort)^2), "\n")

# check normality
e1071::skewness(mse_diff); e1071::kurtosis(mse_diff)

# Paired t-test on mse classifications
t.test(predmodels$se1, predmodels$se2, paired = TRUE)

# If data is not normally distributed or you prefer non-parametric test
wilcox.test(predmodels$se1, predmodels$se2, paired = TRUE)
wilcox.test(predmodels$ae1, predmodels$ae2, paired = TRUE)

# AUC
roc_n <- pROC::roc(BaselineMort$Mort, predict(model1, type = "response"))
roc_eu <- pROC::roc(BaselineMort$Mort, predict(model2, type = "response"))

auc(roc_n)
auc(roc_eu)
roc.test(roc_n, roc_eu, method = "delong")


# sensitivity, specificity, PPV, and NPV
crosstableclass = BaselineMort %>% 
  mutate(Morbidity_FHI_COVIDcat_HM = as.factor(ifelse(Morbidity_FHI_COVIDcat =="High risk" | Morbidity_FHI_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Morbidity_ECDC_COVIDcat_HM = as.factor(ifelse(Morbidity_ECDC_COVIDcat =="High risk" | Morbidity_ECDC_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Mort_PN = as.factor(ifelse(Mort==1, "Positive", "Negative")))
confusionMatrix(data = crosstableclass$Morbidity_FHI_COVIDcat_HM, reference = crosstableclass$Mort_PN, positive = "Positive")
confusionMatrix(data = crosstableclass$Morbidity_ECDC_COVIDcat_HM, reference = crosstableclass$Mort_PN, positive = "Positive")



#### Compare classifications in predicting severe COVID-19 - Death upon hospitalization ####
Mort = Inf_hosp_mort %>% filter(!is.na(Hospitalization_start)) %>% arrange(Mortality_Date) %>% distinct(id, .keep_all = T) %>% select(id, Mortality_Date)
BaselineMort = merge(BaselineOverview, Mort, by="id", all.y=T) %>%   
  mutate(Mort = ifelse(is.na(Mortality_Date), 0, 1)) %>% select(id, Gender, Age, Mort, contains("COVIDcat")) %>%
  mutate(Morbidity_FHI_COVIDcat = factor(as.character(Morbidity_FHI_COVIDcat), levels = c("Low risk", "Moderate risk", "High risk")),
         Morbidity_ECDC_COVIDcat = factor(as.character(Morbidity_ECDC_COVIDcat), levels = c("Low risk", "Moderate risk", "High risk")))%>% 
  filter(!is.na(Morbidity_FHI_COVIDcat))

## pred functie by glm
model1 <- glm(Mort ~ Morbidity_FHI_COVIDcat, data = BaselineMort)
model2 <- glm(Mort ~ Morbidity_ECDC_COVIDcat, data = BaselineMort)

predmodel1 <- predict(model1, type="response", newdata=BaselineMort)
predmodel2 <- predict(model2, type="response", newdata=BaselineMort)
predmodels = cbind(BaselineMort, predmodel1, predmodel2)
print(head(predmodels, 2))

predmodels = predmodels %>%
  mutate(Mort = as.numeric(Mort), 
         se1 = (predmodel1 - Mort)^2,
         se2 = (predmodel2 - Mort)^2) 

cat("MSE National classification:", mean(predmodels$se1),  "; SD:", sd(predmodels$se1), "\n")
cat("MSE European classificaiton:", mean(predmodels$se2),  "; SD:", sd(predmodels$se2), "\n")

# check normality
mse_diff <- mean(predmodels$se1) - mean(predmodels$se2)
e1071::skewness(mse_diff); e1071::kurtosis(mse_diff)

# Paired t-test on mse classifications
t.test(predmodels$se1, predmodels$se2, paired = TRUE)

# If data is not normally distributed or you prefer non-parametric test
wilcox.test(predmodels$se1, predmodels$se2, paired = TRUE)

# AUC
roc_n <- pROC::roc(BaselineMort$Mort, predict(model1, type = "response"))
roc_eu <- pROC::roc(BaselineMort$Mort, predict(model2, type = "response"))

auc(roc_n)
auc(roc_eu)
roc.test(roc_n, roc_eu, method = "delong")

# sensitivity, specificity, PPV, and NPV
crosstableclass = BaselineMort %>% 
  mutate(Morbidity_FHI_COVIDcat_HM = as.factor(ifelse(Morbidity_FHI_COVIDcat =="High risk" | Morbidity_FHI_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Morbidity_ECDC_COVIDcat_HM = as.factor(ifelse(Morbidity_ECDC_COVIDcat =="High risk" | Morbidity_ECDC_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Mort_PN = as.factor(ifelse(Mort==1, "Positive", "Negative")))
caret::confusionMatrix(data = crosstableclass$Morbidity_FHI_COVIDcat_HM, reference = crosstableclass$Mort_PN, positive = "Positive")
caret::confusionMatrix(data = crosstableclass$Morbidity_ECDC_COVIDcat_HM, reference = crosstableclass$Mort_PN, positive = "Positive")


######  Sensitivity analyses - 5 year lookback period #### 

# 3. load data
load("1. Data_Classifications/BaselineOverview2020_5YP.RData")  
load("N:/durable/Ilse/2023/1. Data_Classifications/Inf_hosp_mortDiseases2020_sens5yp.RData") # n = 2512 hosp/deceased

### 4. prep data
age_group_levels <- c("0-9", "10-19", "20-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80+")
age_groups <- c(-1, 10, 20,30,40,50,60,70,80, Inf)
assign_age_group <- function(age) {
  group_labels <- c("0-9", "10-19", "20-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80+")
  group <- findInterval(age, age_groups);  group_labels[group]}
desired_order_Agegroups <- c("0-9", "10-19", "20-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80+"); desired_order_Risk <- c("LR", "MR", "HR")

BaselineOverview <- BaselineOverviewDiseases  %>% 
  mutate(AgeGroup = assign_age_group(Age)) %>% 
  mutate(AgeGroup = factor(AgeGroup, levels = desired_order_Agegroups)) %>% arrange(AgeGroup) %>%
  select(id, Age, AgeGroup, Gender, contains("Morbidity"))

Inf_hosp_mort <- Inf_hosp_mort  %>% 
  mutate(AgeGroup = assign_age_group(Age)) %>% 
  mutate(AgeGroup = factor(AgeGroup, levels = desired_order_Agegroups))

group.colors <- c("Moderate/high risk" = "grey","High risk" = "#EA6A47", "Moderate risk" = "#194180", "Low risk" = "#D6E6D6")
disease_names <- function(upset_data, mutation) { upset_data %>%
    mutate(name = ifelse(name == "Morbidity_FHI_ChronicPulmonaryDiseases_MR", "Lung disease (MR)", 
                         ifelse(name == "Morbidity_ECDC_LungDisease_Mandatory", "Lung disease (HR)", 
                                ifelse(name == "Morbidity_ECDC_Dementia_Optional", "Dementia (MR)",  
                                       ifelse(name == "Morbidity_FHI_NeurologicalMusculoskeletalDisorders_HR", "Neurological/-muscular disorder (HR)",   
                                              ifelse(name == "Morbidity_FHI_Organtranspl_HR", "Organ transplant (HR)",
                                                     ifelse(name == "Morbidity_ECDC_Immunodeficiency_Mandatory", "Immunodeficiency (HR)",
                                                            ifelse(name == "Morbidity_FHI_Diabetes_MR", "Diabetes mellitus (MR)",
                                                                   ifelse(name == "Morbidity_ECDC_Diabetes_Mandatory", "Diabetes mellitus (HR)",
                                                                          ifelse(name == "Morbidity_FHI_CardiovascularDiseases_MR", "Cardiovascular disease (MR)",
                                                                                 ifelse(name == "Morbidity_FHI_Stroke_MR", "Stroke (MR)",
                                                                                        ifelse(name == "Morbidity_ECDC_CardiovascularDiseases_Mandatory", "Cardiovascular disease (HR)",
                                                                                               ifelse(name == "Morbidity_FHI_Immunodeficiency_HR", "Immunodeficiency (HR)",
                                                                                                      ifelse(name == "Morbidity_FHI_OtherCancer" | name == "Morbidity_FHI_HeamatologicalCancer", "Cancer (HR)",
                                                                                                             ifelse(name == "Morbidity_ECDC_Cancer_Mandatory", "Cancer (HR)", 
                                                                                                                    ifelse(name == "Morbidity_ECDC_Renal_Optional", "Kidney disease (MR)",
                                                                                                                           ifelse(name == "Morbidity_FHI_ChronicLiverDisease_HR", "Liver disease (HR)",
                                                                                                                                  ifelse(name == "Morbidity_FHI_ChronicKidneyLiverDisease_HR", "Kidney disease (HR)",
                                                                                                                                         ifelse(name == "Morbidity_ECDC_ChronicLiver_Optional", "Liver disease (MR)",
                                                                                                                                                ifelse(name == "Morbidity_ECDC_Hypertension_Mandatory", "Hypertension (HR)",
                                                                                                                                                       ifelse(name == "Morbidity_FHI_Obesity_MR", "Overweight and obesity (MR)", 
                                                                                                                                                              ifelse(name == "Morbidity_ECDC_Anaemia_Optional", "Anemia (MR)",       
                                                                                                                                                                     ifelse(name == "Morbidity_FHI_CompromisedImmuneFunction_MR", "Reduced immunity (MR)",  
                                                                                                                                                                            ifelse(name == "Morbidity_ECDC_Rheumatologic_Optional", "Rheumatologic disease (MR)",  
                                                                                                                                                                                   ifelse(name == "Morbidity_ECDC_Stroke_Optional", "Stroke (MR)", 
                                                                                                                                                                                          ifelse(name == "Morbidity_FHI_Dementia_MR", "Dementia (MR)",  
                                                                                                                                                                                                 ifelse(name == "Morbidity_ECDC_Obesity_Mandatory", "Overweight and obesity (HR)", 
                                                                                                                                                                                                        ifelse(name == "Morbidity_ECDC_Neuromuscular_Mandatory", "Neurological disorder (MR)", 
                                                                                                                                                                                                               ifelse(name == "Morbidity_ECDC_Tuberculosis_Optional", "Tuberculosis (MR)", 
                                                                                                                                                                                                                      ifelse(name == "Morbidity_FHI_ICD10_DownSyndrome_HR", "Down syndrome (HR)", 
                                                                                                                                                                                                                             name))))))))))))))))))))))))))))))}


#### SFig 5. Histograms general population ####
# A) Histograms Population the Netherlands by national classification stratified by age
# B) Histograms Population Norway by national classification stratified by age
# C) Histograms Population the Netherlands by European classification stratified by age
# D) Histograms Population Norway by European classification stratified by age

# A) Histograms Population the Netherlands by national classification stratified by age
data <- read.table(text = "High Moderate Low
                           3640	188863	1563929
                           6068	70189	1922505
                           11390	105070	2114908
                           21422	121515	2005673
                           30490	155190	2016989
                           50194	266511	2217840
                           55560	349318	1712165
                           53538	400220	1128015
                           25335	316546	489196", header = TRUE, stringsAsFactors = FALSE)
data$AgeGroup = c("0-9", "10-19", "20-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80+")
data_long <- data %>%  gather(key = "Morbidity_GR_COVIDcat", value = "Aantal", -AgeGroup) %>%
  mutate(Morbidity_GR_COVIDcat = paste(Morbidity_GR_COVIDcat, "risk", sep=" "))%>%
  mutate(Morbidity_GR_COVIDcat = factor(Morbidity_GR_COVIDcat, levels = c("High risk", 'Moderate risk', 'Low risk'))) %>% arrange(Morbidity_GR_COVIDcat) 

BaselineGRNL1 <- data_long %>%ggplot(aes(AgeGroup, fill=Morbidity_GR_COVIDcat)) + geom_col(aes(y=Aantal)) + 
  scale_y_continuous(breaks = seq(from = 600000, to = 3900000, by = 600000), labels = scales::comma, limits=c(0,2600000), expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + labs(y="\nPopulation\n", title = "The Netherlands, National classification")
BaselineGRNL2 <- data_long  %>%  ggplot(aes(AgeGroup, fill=Morbidity_GR_COVIDcat)) + geom_col(aes(y=Aantal),position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) +  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), expand= c(0.005,0)) + labs(y="\n", fill="Risk", x="Age\n")

# B) Histograms Population Norway by national classification stratified by age
BaselineOverview %>%  filter(!is.na(AgeGroup)) %>% group_by(AgeGroup, Morbidity_FHI_COVIDcat) %>%  summarise(n(), prop = round(n()/popsize$n*100, digits=3)) %>%      flextable::flextable() 
BaselineFHI1 <- BaselineOverview %>%  filter(!is.na(AgeGroup)) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_FHI_COVIDcat)) + geom_bar() + 
  scale_y_continuous(breaks = seq(from = 200000, to = 3900000, by = 200000), labels = scales::comma, limits=c(0,850000), expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + labs(y="\nPopulation\n", title = "Norway, National classification")
BaselineFHI2 <- BaselineOverview  %>% filter(!is.na(AgeGroup)) %>% #filter(Year=="2020-01-01") %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_FHI_COVIDcat)) + geom_bar(stat="count", position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) +  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), expand= c(0.005,0)) + labs(y="\n", fill="Risk", x="Age\n")

# C) Histograms Population the Netherlands by European classification stratified by age
data <- read.table(text = "High Moderate Low
                           23617	8227	1724588
                           19873	5246	1973643
                           30553	12915	2187900
                           49175	19360	2080075
                           94484	19750	2088435
                           231073	24340	2279132
                           359469	23274	1734300
                           437509	24818	1119446
                           319909	27395	483773", header = TRUE, stringsAsFactors = FALSE)
data$AgeGroup = c("0-9", "10-19", "20-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80+")
data_long <- data %>%  gather(key = "Morbidity_ECDC_COVIDcat", value = "Aantal", -AgeGroup) %>%
  mutate(Morbidity_ECDC_COVIDcat = paste(Morbidity_ECDC_COVIDcat, "risk", sep=" "))%>%
  mutate(Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat, levels = c("High risk", 'Moderate risk', 'Low risk'))) %>% arrange(Morbidity_ECDC_COVIDcat) 
BaselineECDCNL1 <- data_long %>%   ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_col(aes(y=Aantal)) + 
  scale_y_continuous(breaks = seq(from = 600000, to = 3900000, by = 600000), labels = scales::comma, limits=c(0,2600000), expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + labs(y="\nPopulation\n", title = "The Netherlands, European classification")
BaselineECDCNL2 <- data_long  %>%  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_col(aes(y=Aantal),position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) +  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), expand= c(0.005,0)) + labs(y="\n", fill="Risk", x="Age\n")

# D) Histograms Population Norway by European classification stratified by age
BaselineOverview %>%  filter(!is.na(AgeGroup)) %>% group_by(AgeGroup, Morbidity_ECDC_COVIDcat) %>%  summarise(n(), prop = round(n()/popsize$n*100, digits=3)) %>%    flextable::flextable() 
BaselineECDC1 <- BaselineOverview %>%    filter(!is.na(AgeGroup)) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_bar() + 
  scale_y_continuous(breaks = seq(from = 200000, to = 3900000, by = 200000), labels = scales::comma, limits=c(0,850000), expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + labs(y="\nPopulation", title = "Norway, European classification")
BaselineECDC2 <- BaselineOverview %>%  filter(!is.na(AgeGroup)) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_bar(stat="count", position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors, labels=c('High', 'Moderate', 'Low')) +  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), expand= c(0.005,0)) + labs(y="\n", fill="Risk", x="Age\n")+ guides(fill = guide_legend(nrow = 1, byrow = TRUE))

BARPLOTS  = cowplot::plot_grid(BaselineGRNL1 + theme(axis.text.x = element_blank(),axis.ticks.x = element_blank(),axis.title.x = element_blank()), 
                               BaselineFHI1 + theme(axis.text.x = element_blank(),axis.ticks.x = element_blank(),axis.title.x = element_blank()), 
                               BaselineGRNL2 + theme(legend.position="none"), 
                               BaselineFHI2 + theme(legend.position="none"), 
                               BaselineECDCNL1 + theme(axis.text.x = element_blank(),axis.ticks.x = element_blank()),
                               BaselineECDC1 + theme(axis.text.x = element_blank(),axis.ticks.x = element_blank()),
                               BaselineECDCNL2 + theme(legend.position="none"), 
                               BaselineECDC2 + theme(legend.position="none"),
                               align = "v",                                ncol=2,rel_heights = c(1,1.3, 1,1.3),
                               labels=c("A", "B", "", "", "C", "D", "", "")) 
legend <- cowplot::get_legend(BaselineGRNL1 + theme(legend.position="bottom", legend.title = element_text(size = 14), legend.text = element_text(size = 14))+ 
                                scale_fill_manual(values=group.colors, labels=c('High', 'Moderate', 'Low'))  + labs(fill="Risk due to chronic medical conditions"))
cowplot::plot_grid(legend, BARPLOTS, ncol=1, nrow = 2, rel_heights = c(0.045, 1))    
ggsave("3. Output/SFig 5. Barplots baseline by age and national and ECDC classification for NL and Norway_SENS.pdf", width = 24.5, height = 20, units = "cm", dpi=320, limitsize = FALSE)


#### SFig 6. Discordance general, hospitalized and deceased population ####
# A) Discordance Population the Netherlands
# B) Discordance Population Norway
# C) Discordance Hospitalized Population the Netherlands 
# D) Discordance Hospitalized Population the Norway 
# E) Discordance Deceased Population the Netherlands 
# F) Discordance Deceased Population the Norway 

# A) Discordance Population the Netherlands
{data <- read.table(text = "RIVM ECDC n
                           hoog	hoog	219646
                           hoog	medium	3932
                           hoog	laag	34059
                           medium	hoog	1112505
                           medium	medium	154776
                           medium	laag	706141
                           laag	hoog	233511
                           laag	medium	6617
                           laag	laag	14931092", header = TRUE, stringsAsFactors = FALSE)
long_format <- data.frame(ECDC = rep(data$ECDC, data$n), RIVM = rep(data$RIVM, data$n))
long_format$ECDC <- factor(long_format$ECDC, levels = c("hoog", "medium", "laag"))
long_format$RIVM <- factor(long_format$RIVM, levels = c("hoog", "medium", "laag"))
summary = caret::confusionMatrix(data = long_format$ECDC, reference = long_format$RIVM)
Total = sum(data$n)
NL_EU_Baseline_RIVM = data  %>%  group_by(RIVM) %>% summarise(n = sum(n), ECDC = "Total")
NL_EU_Baseline_ECDC = data  %>%  group_by(ECDC) %>% summarise(n = sum(n), RIVM = "Total")
NL_EU_Baseline = bind_rows(data, NL_EU_Baseline_RIVM, NL_EU_Baseline_ECDC) %>% add_row(ECDC = "Total", RIVM = "Total", n = Total)
NL_EU_Baseline = NL_EU_Baseline %>% 
  mutate(prop=n/Total, RIVM = factor(RIVM, levels = c("hoog", 'medium', 'laag', 'Total')), ECDC = factor(ECDC, levels = c("Total", 'laag', 'medium', "hoog"))) %>%
  ggplot(aes(x=RIVM, y=ECDC, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(ECDC == RIVM, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(ECDC != RIVM, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", y="European\nclassification", title="The Netherlands; General population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 12.0% (95%CI 12.0-12.1%)
Concordance = 88.0% (95%CI 87.9-88.0%)") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 

# B) Discordance Population Norway
NO_EU_Baseline=BaselineOverview 
NO_EU_Baseline  %>% group_by(Morbidity_FHI_COVIDcat,Morbidity_ECDC_COVIDcat) %>%  summarise(n=formatC(n(), format = "f", digits = 0), prop = round(n()/nrow(NO_EU_Baseline)*100, digits=3))  %>% flextable::flextable() 
NO_EU_Baseline$Morbidity_ECDC_COVIDcat <- factor(NO_EU_Baseline$Morbidity_ECDC_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
NO_EU_Baseline$Morbidity_FHI_COVIDcat <- factor(NO_EU_Baseline$Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
summary = caret::confusionMatrix(data = NO_EU_Baseline$Morbidity_ECDC_COVIDcat, reference = NO_EU_Baseline$Morbidity_FHI_COVIDcat)
Total = NO_EU_Baseline %>% summarise(n=n())
NO_EU_Baseline = NO_EU_Baseline %>%   mutate(N=n()) %>% group_by(Morbidity_FHI_COVIDcat, Morbidity_ECDC_COVIDcat) %>% summarise(n=n())
NO_EU_Baseline_FHI = NO_EU_Baseline  %>%  group_by(Morbidity_FHI_COVIDcat) %>% summarise(n = sum(n), Morbidity_ECDC_COVIDcat = "Total")
NO_EU_Baseline_ECDC = NO_EU_Baseline  %>%  group_by(Morbidity_ECDC_COVIDcat) %>% summarise(n = sum(n), Morbidity_FHI_COVIDcat = "Total")
NO_EU_Baseline = bind_rows(NO_EU_Baseline, NO_EU_Baseline_FHI, NO_EU_Baseline_ECDC)%>% ungroup() %>% add_row(Morbidity_ECDC_COVIDcat = "Total", Morbidity_FHI_COVIDcat = "Total", n = as.numeric(Total$n)) %>% ungroup()
NO_EU_Baseline = NO_EU_Baseline %>%   mutate(prop = as.numeric(n/Total$n))  %>% 
  mutate(Morbidity_FHI_COVIDcat = factor(Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk", 'Total')), Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat, levels = c("Total", "Low risk", "Moderate risk", "High risk"))) %>%
  ggplot(aes(x=Morbidity_FHI_COVIDcat, y=Morbidity_ECDC_COVIDcat, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat == Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat != Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", y="European\nclassification", title="Norway; General population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 13.8% (95%CI 13.8-13.9%)
Concordance = 86.2% (95%CI 86.1-86.2%)") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 

# C) Discordance Hosp Population the Netherlands
data <- read.table(text = "RIVM ECDC n
                           hoog	hoog	3913
                           hoog	medium	45
                           hoog	laag	76
                           medium	hoog	11488
                           medium	medium	798
                           medium	laag	1732
                           laag	hoog	875
                           laag	medium	36
                           laag	laag	20100", header = TRUE, stringsAsFactors = FALSE)
long_format <- data.frame(ECDC = rep(data$ECDC, data$n), RIVM = rep(data$RIVM, data$n))
long_format$ECDC <- factor(long_format$ECDC, levels = c("hoog", "medium", "laag"))
long_format$RIVM <- factor(long_format$RIVM, levels = c("hoog", "medium", "laag"))
#caret::confusionMatrix(data = long_format$ECDC, reference = long_format$RIVM)
Total = sum(data$n)
NL_EU_Hosp_RIVM = data  %>%  group_by(RIVM) %>% summarise(n = sum(n), ECDC = "Total")
NL_EU_Hosp_ECDC = data  %>%  group_by(ECDC) %>% summarise(n = sum(n), RIVM = "Total")
NL_EU_Hosp = bind_rows(data, NL_EU_Hosp_RIVM, NL_EU_Hosp_ECDC) %>% add_row(ECDC = "Total", RIVM = "Total", n = Total)
NL_EU_Hosp = NL_EU_Hosp %>% 
  mutate(prop=n/Total, RIVM = factor(RIVM, levels = c("hoog", 'medium', 'laag', 'Total')), ECDC = factor(ECDC, levels = c("Total", 'laag', 'medium', "hoog"))) %>%
  ggplot(aes(x=RIVM, y=ECDC, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(ECDC == RIVM, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(ECDC != RIVM, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", y="European\nclassification", title="The Netherlands; Hospitalized population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 36.5% (95%CI 36.0-37.0%)
Concordance = 63.5% (95%CI 63.0-64.0%)") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 

# D) Discordance Hosp Population Norway
NO_EU_Hosp= Inf_hosp_mort %>% filter(!(is.na(AgeGroup) |is.na(Morbidity_FHI_COVIDcat)))   %>% filter(!is.na(Hospitalization_start))  
NO_EU_Hosp  %>% group_by(Morbidity_FHI_COVIDcat,Morbidity_ECDC_COVIDcat) %>%  summarise(n=formatC(n(), format = "f", digits = 0), prop = round(n()/nrow(NO_EU_Hosp)*100, digits=3))  %>% flextable::flextable() 
NO_EU_Hosp$Morbidity_ECDC_COVIDcat <- factor(NO_EU_Hosp$Morbidity_ECDC_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
NO_EU_Hosp$Morbidity_FHI_COVIDcat <- factor(NO_EU_Hosp$Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
caret::confusionMatrix(data = NO_EU_Hosp$Morbidity_ECDC_COVIDcat, reference = NO_EU_Hosp$Morbidity_FHI_COVIDcat)
Total = NO_EU_Hosp %>% summarise(n=n())
NO_EU_Hosp = NO_EU_Hosp %>%   mutate(N=n()) %>% group_by(Morbidity_FHI_COVIDcat, Morbidity_ECDC_COVIDcat) %>% summarise(n=n())
NO_EU_Hosp_FHI = NO_EU_Hosp  %>%  group_by(Morbidity_FHI_COVIDcat) %>% summarise(n = sum(n), Morbidity_ECDC_COVIDcat = "Total")
NO_EU_Hosp_ECDC = NO_EU_Hosp  %>%  group_by(Morbidity_ECDC_COVIDcat) %>% summarise(n = sum(n), Morbidity_FHI_COVIDcat = "Total")
NO_EU_Hosp = bind_rows(NO_EU_Hosp, NO_EU_Hosp_FHI, NO_EU_Hosp_ECDC)%>% ungroup() %>% add_row(Morbidity_ECDC_COVIDcat = "Total", Morbidity_FHI_COVIDcat = "Total", n = as.numeric(Total$n)) %>% ungroup()
NO_EU_Hosp = NO_EU_Hosp %>%   mutate(prop = as.numeric(n/Total$n))  %>% 
  mutate(Morbidity_FHI_COVIDcat = factor(Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk", 'Total')), Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat, levels = c("Total", "Low risk", "Moderate risk", "High risk"))) %>%
  ggplot(aes(x=Morbidity_FHI_COVIDcat, y=Morbidity_ECDC_COVIDcat, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat == Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat != Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", y="European\nclassification", title="Norway; Hospitalized population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 38.2% (95%CI 36.2-40.3%)
Concordance = 61.8% (95%CI 59.7-63.8%)") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 


# E) Discordance Mort Population the Netherlands
data <- read.table(text = "RIVM ECDC n
                           hoog	hoog	733
                           hoog	medium	6.3 # hoog	medium, hoog	laag, laag	medium together 19
                           hoog	laag	6.3
                           laag	medium 6.3	
                           laag	laag	2828
                           medium	hoog	2855
                           medium	medium	190
                           medium	laag	240
                           laag	hoog	166", header = TRUE, stringsAsFactors = FALSE)
long_format <- data.frame(ECDC = rep(data$ECDC, data$n), RIVM = rep(data$RIVM, data$n))
long_format$ECDC <- factor(long_format$ECDC, levels = c("hoog", "medium", "laag"))
long_format$RIVM <- factor(long_format$RIVM, levels = c("hoog", "medium", "laag"))
caret::confusionMatrix(data = long_format$ECDC, reference = long_format$RIVM)
Total = sum(data$n)
NL_EU_Mort_RIVM = data  %>%  group_by(RIVM) %>% summarise(n = sum(n), ECDC = "Total")
NL_EU_Mort_ECDC = data  %>%  group_by(ECDC) %>% summarise(n = sum(n), RIVM = "Total")
NL_EU_Mort = bind_rows(data, NL_EU_Mort_RIVM, NL_EU_Mort_ECDC) %>% add_row(ECDC = "Total", RIVM = "Total", n = Total)
NL_EU_Mort = NL_EU_Mort %>% 
  mutate(prop=n/Total, RIVM = factor(RIVM, levels = c("hoog", 'medium', 'laag', 'Total')), ECDC = factor(ECDC, levels = c("Total", 'laag', 'medium', "hoog"))) %>%
  ggplot(aes(x=RIVM, y=ECDC, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(ECDC == RIVM, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(ECDC != RIVM, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", y="European\nclassification", title="The Netherlands; Deceased population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 46.6% (95%CI 45.5-47.5%)
Concordance = 53.4% (95%CI 52.5-54.5%)") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 

# F) Discordance Mort Population Norway
NO_EU_Mort= Inf_hosp_mort %>% filter(!(is.na(AgeGroup) |is.na(Morbidity_FHI_COVIDcat)))   %>% filter(!is.na(Mortality_Date))  
NO_EU_Mort  %>% group_by(Morbidity_FHI_COVIDcat,Morbidity_ECDC_COVIDcat) %>%  summarise(n=formatC(n(), format = "f", digits = 0), prop = round(n()/nrow(NO_EU_Mort)*100, digits=3))  %>% flextable::flextable() 
NO_EU_Mort$Morbidity_ECDC_COVIDcat <- factor(NO_EU_Mort$Morbidity_ECDC_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
NO_EU_Mort$Morbidity_FHI_COVIDcat <- factor(NO_EU_Mort$Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk"))
caret::confusionMatrix(data = NO_EU_Mort$Morbidity_ECDC_COVIDcat, reference = NO_EU_Mort$Morbidity_FHI_COVIDcat)
Total = NO_EU_Mort %>% summarise(n=n())
NO_EU_Mort = NO_EU_Mort %>%   mutate(N=n()) %>% group_by(Morbidity_FHI_COVIDcat, Morbidity_ECDC_COVIDcat) %>% summarise(n=n())
NO_EU_Mort_FHI = NO_EU_Mort  %>%  group_by(Morbidity_FHI_COVIDcat) %>% summarise(n = sum(n), Morbidity_ECDC_COVIDcat = "Total")
NO_EU_Mort_ECDC = NO_EU_Mort  %>%  group_by(Morbidity_ECDC_COVIDcat) %>% summarise(n = sum(n), Morbidity_FHI_COVIDcat = "Total")
NO_EU_Mort = bind_rows(NO_EU_Mort, NO_EU_Mort_FHI, NO_EU_Mort_ECDC)%>% ungroup() %>% add_row(Morbidity_ECDC_COVIDcat = "Total", Morbidity_FHI_COVIDcat = "Total", n = as.numeric(Total$n)) %>% ungroup()
NO_EU_Mort = NO_EU_Mort %>%   mutate(prop = as.numeric(n/Total$n))  %>% 
  mutate(Morbidity_FHI_COVIDcat = factor(Morbidity_FHI_COVIDcat, levels = c("High risk", "Moderate risk", "Low risk", 'Total')), Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat, levels = c("Total", "Low risk", "Moderate risk", "High risk"))) %>%
  ggplot(aes(x=Morbidity_FHI_COVIDcat, y=Morbidity_ECDC_COVIDcat, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat == Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat != Morbidity_FHI_COVIDcat, paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", y="European\nclassification", title="Norway; Deceased population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 45.1% (95%CI 40.8-49.6%)
Concordance = 54.9% (95%CI 50.4-59.2%)") +
  geom_hline(yintercept = 1.5, color = "black") +  geom_vline(xintercept = 3.5, color = "black") 

# Save as figure
cowplot::plot_grid(NL_EU_Baseline, NO_EU_Baseline, NL_EU_Hosp, NO_EU_Hosp, NL_EU_Mort, NO_EU_Mort, 
                   align = "v", ncol=2, labels=c("A", "B","C", "D", "E", "F"), rel_heights = c(1, 1, 0.9)) 
ggsave("3. Output/SFig. 6 Discordance general, hosp, and deceased population national and ECDC classification for NL and Norway_SENS.pdf",
       width = 24.5, height = 26, units = "cm", dpi=320, limitsize = FALSE)
}



#### Compare performance classifications in predicting severe COVID-19 - Hospitalizations ####
Hosp = Inf_hosp_mort %>% filter(!is.na(Hospitalization_start)) %>% arrange(Hospitalization_start) %>% distinct(id, .keep_all = T) %>% select(id, Hospitalization_start)
BaselineHosp = merge(BaselineOverview, Hosp, by="id", all.x=T) %>%   
  mutate(Hosp = ifelse(is.na(Hospitalization_start), 0, 1),
         Morbidity_FHI_COVIDcat = factor(as.character(Morbidity_FHI_COVIDcat), levels = c("Low risk", "Moderate risk", "High risk")),
         Morbidity_ECDC_COVIDcat = factor(as.character(Morbidity_ECDC_COVIDcat), levels = c("Low risk", "Moderate risk", "High risk"))) %>% 
  select(id, Hosp, contains("COVIDcat"))

## pred functie by glm
model1 <- glm(Hosp ~ Morbidity_FHI_COVIDcat, data = BaselineHosp)
model2 <- glm(Hosp ~ Morbidity_ECDC_COVIDcat, data = BaselineHosp)

predmodel1 <- predict(model1, type="response", newdata=BaselineHosp)
predmodel2 <- predict(model2, type="response", newdata=BaselineHosp)
predmodels = cbind(BaselineHosp, predmodel1, predmodel2)
print(head(predmodels, 2))

predmodels = predmodels %>%
  mutate(Hosp = as.numeric(Hosp), 
         se1 = (predmodel1 - Hosp)^2,
         se2 = (predmodel2 - Hosp)^2)

cat("MSE National classification:", mean((predmodels$predmodel1 - predmodels$Hosp)^2),  "; SD:", sd((predmodels$predmodel1 - predmodels$Hosp)^2), "\n")
cat("MSE European classificaiton:", mean((predmodels$predmodel2 - predmodels$Hosp)^2),  "; SD:", sd((predmodels$predmodel2 - predmodels$Hosp)^2), "\n")

# check normality
e1071::skewness(mse_diff); e1071::kurtosis(mse_diff)

# Paired t-test on mse classifications
t.test(predmodels$se1, predmodels$se2, paired = TRUE)

# If data is not normally distributed or you prefer non-parametric test
wilcox.test(predmodels$se1, predmodels$se2, paired = TRUE)


#ROC Curve and AUC
library(pROC)
roc_n <- pROC::roc(BaselineHosp$Hosp, predict(model1, type = "response"))
roc_eu <- pROC::roc(BaselineHosp$Hosp, predict(model2, type = "response"))
roc.test(roc_n, roc_eu, method = "delong")


# sensitivity, specificity, PPV, and NPV
crosstableclass = BaselineHosp %>% 
  mutate(Morbidity_FHI_COVIDcat_HM = as.factor(ifelse(Morbidity_FHI_COVIDcat =="High risk" | Morbidity_FHI_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Morbidity_ECDC_COVIDcat_HM = as.factor(ifelse(Morbidity_ECDC_COVIDcat =="High risk" | Morbidity_ECDC_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Hosp_PN = as.factor(ifelse(Hosp==1, "Positive", "Negative")))
confusionMatrix(data = crosstableclass$Morbidity_FHI_COVIDcat_HM, reference = crosstableclass$Hosp_PN, positive = "Positive")
confusionMatrix(data = crosstableclass$Morbidity_ECDC_COVIDcat_HM, reference = crosstableclass$Hosp_PN, positive = "Positive")





#### Compare classifications in predicting severe COVID-19 - Mortality ####
Mort = Inf_hosp_mort %>% filter(!is.na(Mortality_Date)) %>% arrange(Mortality_Date) %>% distinct(id, .keep_all = T) %>% select(id, Mortality_Date)
BaselineMort = merge(BaselineOverview, Mort, by="id", all.x=T) %>%   
  mutate(Mort = ifelse(is.na(Mortality_Date), 0, 1)) %>% select(id, Gender, Age, Mort, contains("COVIDcat")) %>%
  mutate(Morbidity_FHI_COVIDcat = factor(as.character(Morbidity_FHI_COVIDcat), levels = c("Low risk", "Moderate risk", "High risk")),
         Morbidity_ECDC_COVIDcat = factor(as.character(Morbidity_ECDC_COVIDcat), levels = c("Low risk", "Moderate risk", "High risk")))

## pred functie by glm
model1 <- glm(Mort ~ Morbidity_FHI_COVIDcat, data = BaselineMort)
model2 <- glm(Mort ~ Morbidity_ECDC_COVIDcat, data = BaselineMort)

predmodel1 <- predict(model1, type="response", newdata=BaselineMort)
predmodel2 <- predict(model2, type="response", newdata=BaselineMort)
predmodels = cbind(BaselineMort, predmodel1, predmodel2)
print(head(predmodels, 2))

predmodels = predmodels %>%
  mutate(Mort = as.numeric(Mort), 
         se1 = (predmodel1 - Mort)^2,
         se2 = (predmodel2 - Mort)^2,
         ae1 = abs(Mort - predmodel1),
         ae2 = abs(Mort - predmodel2))


cat("MAE National classification:", mean(predmodels$ae1),  "; SD:", sd(predmodels$ae2), "\n")
cat("MAE European classification:", mean(predmodels$ae2),  "; SD:", sd(predmodels$ae2), "\n")

cat("MSE National classification:", mean((predmodels$predmodel1 - predmodels$Mort)^2),  "; SD:", sd((predmodels$predmodel1 - predmodels$Mort)^2), "\n")
cat("MSE European classificaiton:", mean((predmodels$predmodel2 - predmodels$Mort)^2),  "; SD:", sd((predmodels$predmodel2 - predmodels$Mort)^2), "\n")

# check normality
e1071::skewness(mse_diff); e1071::kurtosis(mse_diff)

# Paired t-test on mse classifications
t.test(predmodels$se1, predmodels$se2, paired = TRUE)

# If data is not normally distributed or you prefer non-parametric test
wilcox.test(predmodels$se1, predmodels$se2, paired = TRUE)
wilcox.test(predmodels$ae1, predmodels$ae2, paired = TRUE)

# AUC
roc_n <- pROC::roc(BaselineMort$Mort, predict(model1, type = "response"))
roc_eu <- pROC::roc(BaselineMort$Mort, predict(model2, type = "response"))

auc(roc_n)
auc(roc_eu)
roc.test(roc_n, roc_eu, method = "delong")


# sensitivity, specificity, PPV, and NPV
crosstableclass = BaselineMort %>% 
  mutate(Morbidity_FHI_COVIDcat_HM = as.factor(ifelse(Morbidity_FHI_COVIDcat =="High risk" | Morbidity_FHI_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Morbidity_ECDC_COVIDcat_HM = as.factor(ifelse(Morbidity_ECDC_COVIDcat =="High risk" | Morbidity_ECDC_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Mort_PN = as.factor(ifelse(Mort==1, "Positive", "Negative")))
confusionMatrix(data = crosstableclass$Morbidity_FHI_COVIDcat_HM, reference = crosstableclass$Mort_PN, positive = "Positive")
confusionMatrix(data = crosstableclass$Morbidity_ECDC_COVIDcat_HM, reference = crosstableclass$Mort_PN, positive = "Positive")



#### Compare classifications in predicting severe COVID-19 - Death upon hospitalization ####
Mort = Inf_hosp_mort %>% filter(!is.na(Hospitalization_start)) %>% arrange(Mortality_Date) %>% distinct(id, .keep_all = T) %>% select(id, Mortality_Date)
BaselineMort = merge(BaselineOverview, Mort, by="id", all.y=T) %>%   
  mutate(Mort = ifelse(is.na(Mortality_Date), 0, 1)) %>% select(id, Gender, Age, Mort, contains("COVIDcat")) %>%
  mutate(Morbidity_FHI_COVIDcat = factor(as.character(Morbidity_FHI_COVIDcat), levels = c("Low risk", "Moderate risk", "High risk")),
         Morbidity_ECDC_COVIDcat = factor(as.character(Morbidity_ECDC_COVIDcat), levels = c("Low risk", "Moderate risk", "High risk")))%>% 
  filter(!is.na(Morbidity_FHI_COVIDcat))

## pred functie by glm
model1 <- glm(Mort ~ Morbidity_FHI_COVIDcat, data = BaselineMort)
model2 <- glm(Mort ~ Morbidity_ECDC_COVIDcat, data = BaselineMort)

predmodel1 <- predict(model1, type="response", newdata=BaselineMort)
predmodel2 <- predict(model2, type="response", newdata=BaselineMort)
predmodels = cbind(BaselineMort, predmodel1, predmodel2)
print(head(predmodels, 2))

predmodels = predmodels %>%
  mutate(Mort = as.numeric(Mort), 
         se1 = (predmodel1 - Mort)^2,
         se2 = (predmodel2 - Mort)^2) 

cat("MSE National classification:", mean(predmodels$se1),  "; SD:", sd(predmodels$se1), "\n")
cat("MSE European classificaiton:", mean(predmodels$se2),  "; SD:", sd(predmodels$se2), "\n")

# check normality
mse_diff <- mean(predmodels$se1) - mean(predmodels$se2)
e1071::skewness(mse_diff); e1071::kurtosis(mse_diff)

# Paired t-test on mse classifications
t.test(predmodels$se1, predmodels$se2, paired = TRUE)

# If data is not normally distributed or you prefer non-parametric test
wilcox.test(predmodels$se1, predmodels$se2, paired = TRUE)

# AUC
roc_n <- pROC::roc(BaselineMort$Mort, predict(model1, type = "response"))
roc_eu <- pROC::roc(BaselineMort$Mort, predict(model2, type = "response"))

auc(roc_n)
auc(roc_eu)
roc.test(roc_n, roc_eu, method = "delong")

# sensitivity, specificity, PPV, and NPV
crosstableclass = BaselineMort %>% 
  mutate(Morbidity_FHI_COVIDcat_HM = as.factor(ifelse(Morbidity_FHI_COVIDcat =="High risk" | Morbidity_FHI_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Morbidity_ECDC_COVIDcat_HM = as.factor(ifelse(Morbidity_ECDC_COVIDcat =="High risk" | Morbidity_ECDC_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Mort_PN = as.factor(ifelse(Mort==1, "Positive", "Negative")))
caret::confusionMatrix(data = crosstableclass$Morbidity_FHI_COVIDcat_HM, reference = crosstableclass$Mort_PN, positive = "Positive")
caret::confusionMatrix(data = crosstableclass$Morbidity_ECDC_COVIDcat_HM, reference = crosstableclass$Mort_PN, positive = "Positive")



########  END  ########