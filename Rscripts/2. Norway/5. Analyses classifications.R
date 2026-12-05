###############################################################################
# Manuscript:  Medical risk classification for severe COVID-19 based on chronic 
#           medical conditions: comparative analysis of classifications, 
#           by I. Westerhof et al.
# Code:     Analyses classifications
# Author:   Ilse Westerhof
# R-version: 4.2.3
###############################################################################

# Note:
# Here, for efficiency and clearer visualisations, we use data from both the Netherlands and Norway,
# allowing figures to include data from multiple countries.
# Data from the Netherlands were aggregated within the Statistics Netherlands (CBS) environment.
# The code used to aggregate the data can be found in folder Rscripts/1. The Netherlands.


### 1. load data
load("1. Data_Classifications/BaselineOverview2020.RData")  
load("1. Data_Classifications/Inf_hosp_mortDiseases2020.RData") 


### 2. prep data
age_group_levels <- c("0-9", "10-19", "20-29", "30-39", "40-49",
                      "50-59", "60-69", "70-79", "80+")
age_groups <- c(-1, 10, 20,30,40,50,60,70,80, Inf)
assign_age_group <- function(age) {
  group_labels <- c("0-9", "10-19", "20-29", "30-39", "40-49", 
                    "50-59", "60-69", "70-79", "80+")
  group <- findInterval(age, age_groups);  group_labels[group]}
desired_order_Risk <- c("LR", "MR", "HR")

BaselineOverview <- BaselineOverviewDiseases  %>% 
  mutate(AgeGroup = assign_age_group(Age)) %>% 
  mutate(AgeGroup = factor(AgeGroup, levels = age_group_levels)) %>% 
  arrange(AgeGroup) %>%
  select(id, Age, AgeGroup, Gender, contains("Morbidity"))

Inf_hosp_mort <- Inf_hosp_mort  %>% 
  mutate(AgeGroup = assign_age_group(Age)) %>% 
  mutate(AgeGroup = factor(AgeGroup, levels = age_group_levels))
group.colors <- c("Moderate/high risk" = "#646460","High risk" = "#00008B",
                  "Moderate risk" = "#EE7600", "Low risk" = "#D6E6D6")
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
                                                                                                                                                                                                        ifelse(name == "Morbidity_FHI_ICD10_DownSyndrome_HR" | name=="Morbidity_FHI_Morbidity_FHI_ICD10_DownSyndrome_HR", "Down syndrome (HR)", 
                                                                                                                                                                                                        name))))))))))))))))))))))))))))))}

TARGET_LEN = 40 # to align disease names in Upset plot we need longest disease 
                # name #nchar("Neurological/-muscular disorder (HR)")
pad_right <- function(x, width = TARGET_LEN) {
  sprintf(paste0("%-", width, "s"), x)
}

######### Analyses ######### 
summary(BaselineOverview$Age) 
summary(Inf_hosp_mort$Age) # Hospitalized
summary(subset(Inf_hosp_mort, !(is.na(Mortality_Date)))$Age) # Deceased

#### Fig 1. Upset plots general population ####
# Figure 1. UpSet figure with chronic conditions in the general population. 
# A-B) National and C-D) ECDC-based medical risk classification for severe 
# COVID-19. The left bars show the number and proportion of each chronic medical 
# condition category in the population. Orange bars indicate the high-risk 
# chronic conditions according to the classification, while blue bars indicate
# moderate-risk chronic conditions. The dots represent the presence of one or 
# more chronic medical condition combinations in an individual, with the upper 
# bars showing the 10 most common combinations.
# Note; Panels B and D are generated below. Panels A and C are generated in the 
# CBS environment. Panels are afterwards combined using Adobe Acrobat.

popsize = BaselineOverview %>% summarise(n=n())
upset_data = BaselineOverviewDiseases %>% 
  filter(!(Morbidity_FHI_COVIDcat =="Low risk" &
             Morbidity_ECDC_COVIDcat=="Low risk")) %>%
  select(contains(c("id", "Morbidity_"))) %>% 
  select(-contains("cat"))%>%  
  pivot_longer(-id) %>% 
  filter(value==1)
upset_data = upset_data %>% filter(grepl("FHI", name)) %>%  
  disease_names() %>% 
  mutate(name = pad_right(name))  ;gc()
upset_data %>% group_by(name) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0), 
            prop = round(n()/popsize$n*100, digits=3)) %>% 
  arrange(desc(prop)) %>% 
  flextable::flextable() 
upset_data = upset_data %>% 
  pivot_wider(names_from = name, values_from = value, 
              values_fill = 0, values_fn = sum) %>%  
  select(-id); gc()
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F, order.by = "freq",set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", 
              sets.x.label = "",
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10, mb.ratio = c(0.3, 0.7),
              text.scale = c(1,1,1,1,1,0.85),
              set_size.scale_max = 280000)   
plot +  grid.text(label = "Norway, National classification", 
                  x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_FHI = grid.grab()

upset_data = BaselineOverviewDiseases %>% 
  filter(!(Morbidity_FHI_COVIDcat =="Low risk" & 
             Morbidity_ECDC_COVIDcat=="Low risk")) %>%
  select(contains(c("id", "Morbidity_"))) %>%
  select(-contains("cat"))%>%  pivot_longer(-id) %>% filter(value==1)
upset_data = upset_data %>% filter(grepl("ECDC", name)) %>%  disease_names() %>% 
  mutate(name = pad_right(name))  ;gc()
upset_data %>% group_by(name) %>%
  summarise(n(), prop = round(n()/popsize$n*100, digits=3)) %>%
  arrange(desc(prop)) %>% flextable::flextable() 
upset_data = upset_data %>% pivot_wider(names_from = name, 
                                        values_from = value, 
                                        values_fill = 0, values_fn = sum) %>%   
  select(-id); gc()
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F, order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", 
              sets.x.label = "",
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10, mb.ratio = c(0.3, 0.7),
              text.scale = c(1,1,1,1,1,0.85),
              set_size.scale_max = 280000)   
plot +  grid.text(label = "Norway, ECDC-based classification",
                  x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_ECDC = grid.grab()

UPSETNO = cowplot::plot_grid(UpsetNO_FHI, UpsetNO_ECDC, ncol=1, 
                             align = "v", labels=c("B", "D"));UPSETNO
ggsave("3. Output/Classifications/Fig 1. Upsetplots.pdf", UPSETNO, 
       width = 18, height = 20, units = "cm", dpi=320, limitsize = FALSE)

#### Fig 2. Histograms general population ####
# Figure 2. Classification of the general population by risk for severe COVID-19.
# Population shown as absolute numbers (top) and proportions (bottom) classified 
# by age and risk for severe COVID-19 due to chronic medical condition categories 
# in the A-B) national and C-D) ECDC-based classifications. 

# A) Histograms Population the Netherlands by national classification stratified
# by age
# Here, we use data from the Netherlands, aggregated by CBS.
# The code to obtain the aggregated data can be found in
# Rscripts/1. The Netherlands.

data <- read.table(text = "High Moderate Low
                           1562	22528	1732342
1833	9191	1987738
3326	15200	2212842
5571	18671	2124368
9195	23750	2169724
19592	42767	2472186
29561	60964	2026518
33997	76206	1471570
16361	61651	753065", header = TRUE, stringsAsFactors = FALSE)
data$AgeGroup = c("0-9", "10-19", "20-29", "30-39", "40-49",
                  "50-59", "60-69", "70-79", "80+")
data_long <- data %>%  gather(key = "Morbidity_GR_COVIDcat",
                              value = "Aantal", -AgeGroup) %>%
  mutate(Morbidity_GR_COVIDcat = paste(Morbidity_GR_COVIDcat, "risk", sep=" "))%>%
  mutate(Morbidity_GR_COVIDcat = factor(Morbidity_GR_COVIDcat, 
                                        levels = c("High risk", 'Moderate risk',
                                                   'Low risk'))) %>% 
  arrange(Morbidity_GR_COVIDcat) 

BaselineGRNL1 <- data_long %>%
  ggplot(aes(AgeGroup, fill=Morbidity_GR_COVIDcat)) + 
  geom_col(aes(y=Aantal)) + 
  scale_y_continuous(breaks = seq(from = 600000, to = 3900000, by = 600000), 
                     labels = scales::comma, 
                     limits=c(0,2600000), expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", axis.title.x=element_blank(), 
        axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + 
  labs(y="\nPopulation\n", title = "The Netherlands, National classification")
BaselineGRNL2 <- data_long  %>%  
  ggplot(aes(AgeGroup, fill=Morbidity_GR_COVIDcat)) + 
  geom_col(aes(y=Aantal),position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"),
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), 
                     expand= c(0.005,0)) +
  labs(y="\n", fill="Risk", x="Age\n")

# B) Histograms Population Norway by national classification stratified by age
BaselineFHI1 <- BaselineOverview %>%  filter(!is.na(AgeGroup)) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_FHI_COVIDcat)) + geom_bar() + 
  scale_y_continuous(breaks = seq(from = 200000, to = 3900000, by = 200000), 
                     labels = scales::comma, limits=c(0,850000), expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", axis.title.x=element_blank(), 
        axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + 
  labs(y="\nPopulation\n", title = "Norway, National classification")
BaselineFHI2 <- BaselineOverview  %>% filter(!is.na(AgeGroup)) %>%
  ggplot(aes(AgeGroup, fill=Morbidity_FHI_COVIDcat)) + 
  geom_bar(stat="count", position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), 
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), 
                     expand= c(0.005,0)) + 
  labs(y="\n", fill="Risk", x="Age\n")

# C) Histograms Population the Netherlands by ECDC-based classification stratified 
# by age. 
# Here, we use data from the Netherlands, aggregated by CBS.
# The code to obtain the aggregated data can be found in Rscripts/1. The Netherlands.

data <- read.table(text = "High Moderate Low
                           3988	1356	1751088
3245	1046	1994471
5048	2213	2224107
8406	2989	2137215
17184	3350	2182135
43792	4331	2486422
72899	5175	2038969
93615	6301	1481857
66615	6847	757615", header = TRUE, stringsAsFactors = FALSE)
data$AgeGroup = c("0-9", "10-19", "20-29", "30-39", "40-49", 
                  "50-59", "60-69", "70-79", "80+")
data_long <- data %>%  gather(key = "Morbidity_ECDC_COVIDcat", 
                              value = "Aantal", -AgeGroup) %>%
  mutate(Morbidity_ECDC_COVIDcat = paste(Morbidity_ECDC_COVIDcat, 
                                         "risk", sep=" "))%>%
  mutate(Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat, 
                                          levels = c("High risk", 'Moderate risk', 'Low risk'))) %>% 
  arrange(Morbidity_ECDC_COVIDcat) 
BaselineECDCNL1 <- data_long %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + 
  geom_col(aes(y=Aantal)) + 
  scale_y_continuous(breaks = seq(from = 600000, to = 3900000, by = 600000), 
                     labels = scales::comma,
                     limits=c(0,2600000), expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", axis.title.x=element_blank(), 
        axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) +
  labs(y="\nPopulation\n", title = "The Netherlands, ECDC-based classification")
BaselineECDCNL2 <- data_long  %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) +
  geom_col(aes(y=Aantal),position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) + 
  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), 
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), 
                     expand= c(0.005,0)) + 
  labs(y="\n", fill="Risk", x="Age\n")

# D) Histograms Population Norway by ECDC-based classification stratified by age
BaselineECDC1 <- BaselineOverview %>%    filter(!is.na(AgeGroup)) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_bar() + 
  scale_y_continuous(breaks = seq(from = 200000, to = 3900000, by = 200000), 
                     labels = scales::comma, limits=c(0,850000), expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", axis.title.x=element_blank(), 
        axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) +
  labs(y="\nPopulation", title = "Norway, ECDC-based classification")
BaselineECDC2 <- BaselineOverview %>%  filter(!is.na(AgeGroup)) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) +
  geom_bar(stat="count", position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors, 
                                 labels=c('High', 'Moderate', 'Low')) + 
  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), 
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"),
                     expand= c(0.005,0)) + 
  labs(y="\n", fill="Risk", x="Age\n")+ 
  guides(fill = guide_legend(nrow = 1, byrow = TRUE))

BARPLOTS  = cowplot::plot_grid(BaselineGRNL1 + theme(axis.text.x = element_blank(),
                                                     axis.ticks.x = element_blank(),
                                                     axis.title.x = element_blank()), 
                               BaselineFHI1 + theme(axis.text.x = element_blank(),
                                                    axis.ticks.x = element_blank(),
                                                    axis.title.x = element_blank()), 
                               BaselineGRNL2 + theme(legend.position="none"), 
                               BaselineFHI2 + theme(legend.position="none"), 
                               BaselineECDCNL1 + theme(axis.text.x = element_blank(),
                                                       axis.ticks.x = element_blank()),
                               BaselineECDC1 + theme(axis.text.x = element_blank(),
                                                     axis.ticks.x = element_blank()),
                               BaselineECDCNL2 + theme(legend.position="none"), 
                               BaselineECDC2 + theme(legend.position="none"),
                               align = "v", ncol=2,rel_heights = c(1,1.3, 1,1.3),
                               labels=c("A", "B", "", "", "C", "D", "", "")) 
legend <- cowplot::get_legend(BaselineGRNL1 + theme(legend.position="bottom", 
                                                    legend.title = element_text(size = 14), 
                                                    legend.text = element_text(size = 14))+ 
                                scale_fill_manual(values=group.colors, 
                                                  labels=c('High', 'Moderate', 'Low'))  + 
                                labs(fill="Risk due to chronic medical conditions"))
cowplot::plot_grid(legend, BARPLOTS, ncol=1, nrow = 2, rel_heights = c(0.045, 1))    
ggsave("3. Output/Classifications/Fig 2. Barplots baseline by age and national and ECDC classification for NL and Norway.pdf", 
       width = 24.5, height = 20, units = "cm", dpi=320, limitsize = FALSE)


#### Fig 3. Discordance general, hospitalized and deceased population ####
# Figure 3. Discordance in assigning risk status to individuals between the 
# ECDC-based and national classifications in the A-B) general population, C-D) 
# hospitalized population, and E-F) deceased population. The discordance between 
# the ECDC-based and each national classification was calculated as the proportion 
# of the general populations with a different risk status (off-diagonal 
# elements). Concordance is the proportion of the population classified into the 
# same risk group (diagonal elements). Since every individual belongs to one of 
# the risk groups, the elements of the matrix plots add up to 100%. 

# A) Discordance Population the Netherlands
# Here, we use data from the Netherlands, aggregated by CBS.
# The code to obtain the aggregated data can be found in Rscripts/1. The Netherlands.

{data <- read.table(text = "RIVM ECDC n
                          hoog	hoog	92679
hoog	medium	1424
hoog	laag	26895
medium	hoog	200239
medium	medium	30496
medium	laag	100193
laag	hoog	21874
laag	medium	1688
laag	laag	16926791", header = TRUE, stringsAsFactors = FALSE)
long_format <- data.frame(ECDC = rep(data$ECDC, data$n), RIVM = rep(data$RIVM, data$n))
long_format$ECDC <- factor(long_format$ECDC, levels = c("hoog", "medium", "laag"))
long_format$RIVM <- factor(long_format$RIVM, levels = c("hoog", "medium", "laag"))
summary = caret::confusionMatrix(data = long_format$ECDC, reference = long_format$RIVM)
Total = sum(data$n)
NL_EU_Baseline_RIVM = data  %>%  group_by(RIVM) %>% summarise(n = sum(n), ECDC = "Total")
NL_EU_Baseline_ECDC = data  %>%  group_by(ECDC) %>% summarise(n = sum(n), RIVM = "Total")
NL_EU_Baseline = bind_rows(data, NL_EU_Baseline_RIVM, NL_EU_Baseline_ECDC) %>% 
  add_row(ECDC = "Total", RIVM = "Total", n = Total)
NL_EU_Baseline = NL_EU_Baseline %>% 
  mutate(prop=n/Total, RIVM = factor(RIVM, levels = c("hoog", 'medium', 'laag', 'Total')), 
         ECDC = factor(ECDC, levels = c("Total", 'laag', 'medium', "hoog"))) %>%
  ggplot(aes(x=RIVM, y=ECDC, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) + 
  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(ECDC == RIVM, 
                               paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(ECDC != RIVM, 
                               paste0(round(prop*100, digits=1), "%"), "")),
            fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) + 
  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", 
       y="ECDC-based\nclassification",
       title="The Netherlands; General population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 2.0% (95%CI 2.0-2.0%)
Concordance = 98.0% (95%CI 98.0-98.0%)") +
  geom_hline(yintercept = 1.5, color = "black") +
  geom_vline(xintercept = 3.5, color = "black") 

# B) Discordance Population Norway
NO_EU_Baseline=BaselineOverview 
NO_EU_Baseline  %>% group_by(Morbidity_FHI_COVIDcat,Morbidity_ECDC_COVIDcat) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0),
            prop = round(n()/nrow(NO_EU_Baseline)*100, digits=3))  %>% 
  flextable::flextable() 
NO_EU_Baseline$Morbidity_ECDC_COVIDcat <- factor(NO_EU_Baseline$Morbidity_ECDC_COVIDcat,
                                                 levels = c("High risk", "Moderate risk", "Low risk"))
NO_EU_Baseline$Morbidity_FHI_COVIDcat <- factor(NO_EU_Baseline$Morbidity_FHI_COVIDcat, 
                                                levels = c("High risk", "Moderate risk", "Low risk"))
summary = caret::confusionMatrix(data = NO_EU_Baseline$Morbidity_ECDC_COVIDcat, 
                                 reference = NO_EU_Baseline$Morbidity_FHI_COVIDcat)
Total = NO_EU_Baseline %>% summarise(n=n())
NO_EU_Baseline = NO_EU_Baseline %>%   mutate(N=n()) %>% 
  group_by(Morbidity_FHI_COVIDcat, Morbidity_ECDC_COVIDcat) %>% 
  summarise(n=n())
NO_EU_Baseline_FHI = NO_EU_Baseline  %>% 
  group_by(Morbidity_FHI_COVIDcat) %>% 
  summarise(n = sum(n), Morbidity_ECDC_COVIDcat = "Total")
NO_EU_Baseline_ECDC = NO_EU_Baseline  %>% 
  group_by(Morbidity_ECDC_COVIDcat) %>% 
  summarise(n = sum(n), Morbidity_FHI_COVIDcat = "Total")
NO_EU_Baseline = bind_rows(NO_EU_Baseline, NO_EU_Baseline_FHI, NO_EU_Baseline_ECDC)%>% 
  ungroup() %>% add_row(Morbidity_ECDC_COVIDcat = "Total", 
                        Morbidity_FHI_COVIDcat = "Total", 
                        n = as.numeric(Total$n)) %>% ungroup()
NO_EU_Baseline = NO_EU_Baseline %>%   mutate(prop = as.numeric(n/Total$n))  %>% 
  mutate(Morbidity_FHI_COVIDcat = factor(Morbidity_FHI_COVIDcat, 
                                         levels = c("High risk", "Moderate risk",
                                                    "Low risk", 'Total')),
         Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat, 
                                          levels = c("Total", "Low risk", 
                                                     "Moderate risk", "High risk"))) %>%
  ggplot(aes(x=Morbidity_FHI_COVIDcat, y=Morbidity_ECDC_COVIDcat, 
             fill=prop, label=paste0(round(prop*100, digits=1), "%"))) + 
  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat == Morbidity_FHI_COVIDcat, 
                               paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat != Morbidity_FHI_COVIDcat,
                               paste0(round(prop*100, digits=1), "%"), "")), 
            fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  
  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", 
       y="ECDC-based\nclassification", 
       title="Norway; General population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 13.8% (95%CI 13.8-13.9%)
Concordance = 86.2% (95%CI 86.1-86.2%)") +
  geom_hline(yintercept = 1.5, color = "black") +
  geom_vline(xintercept = 3.5, color = "black") 

# C) Discordance Hosp Population the Netherlands
# Here, we use data from the Netherlands, aggregated by CBS.
# The code to obtain the aggregated data can be found in Rscripts/1. The Netherlands.

data <- read.table(text = "RIVM ECDC n
                           hoog	hoog	1994
hoog	medium	32
hoog	laag	265
medium	hoog	3265
medium	medium	298
medium	laag	381
laag	hoog	144
laag	medium	22
laag	laag	32662", header = TRUE, stringsAsFactors = FALSE)
long_format <- data.frame(ECDC = rep(data$ECDC, data$n), RIVM = rep(data$RIVM, data$n))
long_format$ECDC <- factor(long_format$ECDC, levels = c("hoog", "medium", "laag"))
long_format$RIVM <- factor(long_format$RIVM, levels = c("hoog", "medium", "laag"))
caret::confusionMatrix(data = long_format$ECDC, reference = long_format$RIVM)
Total = sum(data$n)
NL_EU_Hosp_RIVM = data  %>%  group_by(RIVM) %>% summarise(n = sum(n), ECDC = "Total")
NL_EU_Hosp_ECDC = data  %>%  group_by(ECDC) %>% summarise(n = sum(n), RIVM = "Total")
NL_EU_Hosp = bind_rows(data, NL_EU_Hosp_RIVM, NL_EU_Hosp_ECDC) %>%
  add_row(ECDC = "Total", RIVM = "Total", n = Total)
NL_EU_Hosp = NL_EU_Hosp %>% 
  mutate(prop=n/Total, RIVM = factor(RIVM, 
                                     levels = c("hoog", 'medium', 'laag', 'Total')), 
         ECDC = factor(ECDC, levels = c("Total", 'laag', 'medium', "hoog"))) %>%
  ggplot(aes(x=RIVM, y=ECDC, fill=prop, label=paste0(round(prop*100, digits=1), "%"))) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(ECDC == RIVM, 
                               paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(ECDC != RIVM, 
                               paste0(round(prop*100, digits=1), "%"), "")), 
            fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) + 
  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", 
       y="ECDC-based\nclassification", 
       title="The Netherlands; Hospitalized population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 10.5% (95%CI 10.2-10.8%)
Concordance = 89.5% (95%CI 89.2-89.8%)") +
  geom_hline(yintercept = 1.5, color = "black") + 
  geom_vline(xintercept = 3.5, color = "black") 

# D) Discordance Hosp Population Norway
NO_EU_Hosp= Inf_hosp_mort %>% 
  filter(!(is.na(AgeGroup) |is.na(Morbidity_FHI_COVIDcat)))   %>% 
  filter(!is.na(Hospitalization_start))  
NO_EU_Hosp  %>% group_by(Morbidity_FHI_COVIDcat,Morbidity_ECDC_COVIDcat) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0), 
            prop = round(n()/nrow(NO_EU_Hosp)*100, digits=3))  %>% 
  flextable::flextable() 
NO_EU_Hosp$Morbidity_ECDC_COVIDcat <- factor(NO_EU_Hosp$Morbidity_ECDC_COVIDcat, 
                                             levels = c("High risk", "Moderate risk", "Low risk"))
NO_EU_Hosp$Morbidity_FHI_COVIDcat <- factor(NO_EU_Hosp$Morbidity_FHI_COVIDcat, 
                                            levels = c("High risk", "Moderate risk", "Low risk"))
caret::confusionMatrix(data = NO_EU_Hosp$Morbidity_ECDC_COVIDcat, 
                       reference = NO_EU_Hosp$Morbidity_FHI_COVIDcat)
Total = NO_EU_Hosp %>% summarise(n=n())
NO_EU_Hosp = NO_EU_Hosp %>% 
  mutate(N=n()) %>% 
  group_by(Morbidity_FHI_COVIDcat, Morbidity_ECDC_COVIDcat) %>%
  summarise(n=n())
NO_EU_Hosp_FHI = NO_EU_Hosp  %>% 
  group_by(Morbidity_FHI_COVIDcat) %>% 
  summarise(n = sum(n), Morbidity_ECDC_COVIDcat = "Total")
NO_EU_Hosp_ECDC = NO_EU_Hosp  %>% 
  group_by(Morbidity_ECDC_COVIDcat) %>%
  summarise(n = sum(n), 
            Morbidity_FHI_COVIDcat = "Total")
NO_EU_Hosp = bind_rows(NO_EU_Hosp, NO_EU_Hosp_FHI, NO_EU_Hosp_ECDC)%>% 
  ungroup() %>%
  add_row(Morbidity_ECDC_COVIDcat = "Total",
          Morbidity_FHI_COVIDcat = "Total", 
          n = as.numeric(Total$n)) %>% 
  ungroup()
NO_EU_Hosp = NO_EU_Hosp %>% 
  mutate(prop = as.numeric(n/Total$n),
         Morbidity_FHI_COVIDcat = factor(Morbidity_FHI_COVIDcat, 
                                         levels = c("High risk", "Moderate risk",
                                                    "Low risk", 'Total')), 
         Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat, 
                                          levels = c("Total", "Low risk", 
                                                     "Moderate risk", "High risk"))) %>%
  ggplot(aes(x=Morbidity_FHI_COVIDcat,
             y=Morbidity_ECDC_COVIDcat,
             fill=prop, 
             label=paste0(round(prop*100, digits=1), "%"))) +  
  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat == Morbidity_FHI_COVIDcat,
                               paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat != Morbidity_FHI_COVIDcat,
                               paste0(round(prop*100, digits=1), "%"), "")),
            fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +  
  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", y="ECDC-based\nclassification",
       title="Norway; Hospitalized population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 38.3% (95%CI 36.3-40.3%)
Concordance = 61.7% (95%CI 59.7-63.7%)") +
  geom_hline(yintercept = 1.5, color = "black") + 
  geom_vline(xintercept = 3.5, color = "black") 


# E) Discordance Mort Population the Netherlands
# Here, we use data from the Netherlands, aggregated by CBS.
# The code to obtain the aggregated data can be found in Rscripts/1. The Netherlands.

data <- read.table(text = "RIVM ECDC n
                           hoog	hoog	590
hoog	medium	7
hoog	laag	80
medium	hoog	952
medium	medium	68
medium	laag	49
laag	hoog	28
laag	medium	7
laag	laag	5486", header = TRUE, stringsAsFactors = FALSE)
long_format <- data.frame(ECDC = rep(data$ECDC, data$n), RIVM = rep(data$RIVM, data$n))
long_format$ECDC <- factor(long_format$ECDC, levels = c("hoog", "medium", "laag"))
long_format$RIVM <- factor(long_format$RIVM, levels = c("hoog", "medium", "laag"))
caret::confusionMatrix(data = long_format$ECDC, reference = long_format$RIVM)
Total = sum(data$n)
NL_EU_Mort_RIVM = data  %>%  
  group_by(RIVM) %>% 
  summarise(n = sum(n), ECDC = "Total")
NL_EU_Mort_ECDC = data  %>% 
  group_by(ECDC) %>% 
  summarise(n = sum(n), RIVM = "Total")
NL_EU_Mort = bind_rows(data, NL_EU_Mort_RIVM, NL_EU_Mort_ECDC) %>%
  add_row(ECDC = "Total", RIVM = "Total", n = Total)
NL_EU_Mort = NL_EU_Mort %>% 
  mutate(prop=n/Total,
         RIVM = factor(RIVM, levels = c("hoog", 'medium', 'laag', 'Total')), 
         ECDC = factor(ECDC, levels = c("Total", 'laag', 'medium', "hoog"))) %>%
  ggplot(aes(x=RIVM, y=ECDC, 
             fill=prop, 
             label=paste0(round(prop*100, digits=1), "%"))) +  
  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(ECDC == RIVM,
                               paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(ECDC != RIVM, 
                               paste0(round(prop*100, digits=1), "%"), "")), 
            fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) +
  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", y="ECDC-based\nclassification",
       title="The Netherlands; Deceased population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 15.4% (95%CI 14.6-16.3%)
Concordance = 84.6% (95%CI 83.7-85.4%)") +
  geom_hline(yintercept = 1.5, color = "black") +  
  geom_vline(xintercept = 3.5, color = "black") 

# F) Discordance Mort Population Norway
NO_EU_Mort= Inf_hosp_mort %>% 
  filter(!(is.na(AgeGroup) |is.na(Morbidity_FHI_COVIDcat)))   %>%
  filter(!is.na(Mortality_Date))  
NO_EU_Mort  %>% group_by(Morbidity_FHI_COVIDcat,Morbidity_ECDC_COVIDcat) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0), 
            prop = round(n()/nrow(NO_EU_Mort)*100, digits=3))  %>% 
  flextable::flextable() 
NO_EU_Mort$Morbidity_ECDC_COVIDcat <- factor(NO_EU_Mort$Morbidity_ECDC_COVIDcat, 
                                             levels = c("High risk", "Moderate risk",
                                                        "Low risk"))
NO_EU_Mort$Morbidity_FHI_COVIDcat <- factor(NO_EU_Mort$Morbidity_FHI_COVIDcat, 
                                            levels = c("High risk", "Moderate risk",
                                                       "Low risk"))
caret::confusionMatrix(data = NO_EU_Mort$Morbidity_ECDC_COVIDcat, 
                       reference = NO_EU_Mort$Morbidity_FHI_COVIDcat)
Total = NO_EU_Mort %>% summarise(n=n())
NO_EU_Mort = NO_EU_Mort %>%   mutate(N=n()) %>% 
  group_by(Morbidity_FHI_COVIDcat, Morbidity_ECDC_COVIDcat) %>%
  summarise(n=n())
NO_EU_Mort_FHI = NO_EU_Mort  %>% 
  group_by(Morbidity_FHI_COVIDcat) %>%
  summarise(n = sum(n), Morbidity_ECDC_COVIDcat = "Total")
NO_EU_Mort_ECDC = NO_EU_Mort  %>% 
  group_by(Morbidity_ECDC_COVIDcat) %>% 
  summarise(n = sum(n), Morbidity_FHI_COVIDcat = "Total")
NO_EU_Mort = bind_rows(NO_EU_Mort, NO_EU_Mort_FHI, NO_EU_Mort_ECDC)%>% 
  ungroup() %>% 
  add_row(Morbidity_ECDC_COVIDcat = "Total", 
          Morbidity_FHI_COVIDcat = "Total", 
          n = as.numeric(Total$n)) %>% ungroup()
NO_EU_Mort = NO_EU_Mort %>% 
  mutate(prop = as.numeric(n/Total$n),
         Morbidity_FHI_COVIDcat = factor(Morbidity_FHI_COVIDcat, 
                                         levels = c("High risk", "Moderate risk",
                                                    "Low risk", 'Total')), 
         Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat, 
                                          levels = c("Total", "Low risk", 
                                                     "Moderate risk", "High risk"))) %>%
  ggplot(aes(x=Morbidity_FHI_COVIDcat, 
             y=Morbidity_ECDC_COVIDcat, 
             fill=prop, 
             label=paste0(round(prop*100, digits=1), "%"))) +  
  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat == Morbidity_FHI_COVIDcat,
                               paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(Morbidity_ECDC_COVIDcat != Morbidity_FHI_COVIDcat, 
                               paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) + 
  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="National classification", y="ECDC-based\nclassification",
       title="Norway; Deceased population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 45.3% (95%CI 41.0-49.7%)
Concordance = 54.7% (95%CI 50.3-59.0%)") +
  geom_hline(yintercept = 1.5, color = "black") + 
  geom_vline(xintercept = 3.5, color = "black") 

# Save as figure
cowplot::plot_grid(NL_EU_Baseline, NO_EU_Baseline, 
                   NL_EU_Hosp, NO_EU_Hosp, 
                   NL_EU_Mort, NO_EU_Mort, 
                               align = "v", ncol=2, 
                   labels=c("A", "B","C", "D", "E", "F"), 
                   rel_heights = c(1, 1, 0.9)) 
ggsave("3. Output/Classifications/Fig. 3 Discordance general, hosp, and deceased population national and ECDC classification for NL and Norway.pdf",
       width = 24.5, height = 26, units = "cm", dpi=320, limitsize = FALSE)
}


# Figure 4. barplots hospitalized and deceased patients
# Figure 4. Classification of the hospitalized and deceased population by risk 
# for severe COVID-19. Population shown as absolute numbers (top) and 
# proportions (bottom) classified by age and risk for severe COVID-19 due to 
# chronic medical condition categories in the A-B and ) national and C-D) 
# ECDC-based classifications. Panels B and D do not show age group 0-9 due to low 
# numbers. Grey bars indicate moderate and high risk together due to low numbers.

data <- read.table(text = "High Moderate Low
13 0	263 # h&M n=13
16 0 120 # h&M n=13
16	28	452
40	51	1040
98	105	2449
281	295	5729
590	684	7243
835	1430	8679
415	1326	6853", header = TRUE, stringsAsFactors = FALSE)
data$AgeGroup = c("0-9", "10-19", "20-29", "30-39", "40-49", 
                  "50-59", "60-69", "70-79", "80+")
data_long <- data %>% 
  gather(key = "Morbidity_GR_COVIDcat", value = "Aantal", -AgeGroup) %>%
  mutate(Morbidity_GR_COVIDcat = paste(Morbidity_GR_COVIDcat, "risk", sep=" "))%>%
  mutate(Morbidity_GR_COVIDcat = factor(Morbidity_GR_COVIDcat,
                                        levels = c( "Moderate/high risk", "High risk", 
                                                    'Moderate risk','Low risk'))) %>% 
  arrange(Morbidity_GR_COVIDcat) 
data_long$Morbidity_GR_COVIDcat[(data_long$AgeGroup=="0-9"|data_long$AgeGroup=="10-19") & 
                                  (data_long$Morbidity_GR_COVIDcat== "High risk" | 
                                     data_long$Morbidity_GR_COVIDcat== "Moderate risk")] <- "Moderate/high risk" # because of low values
legendplot <- data_long %>%  filter(AgeGroup=="80+") %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_GR_COVIDcat)) +
  geom_col(aes(y=Aantal)) + 
  scale_y_continuous(breaks = seq(from = 2000, to = 3900000, by = 2000), 
                     labels = scales::comma, 
                     limits=c(0,12000),
                     expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", 
        axis.title.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) +
  labs(y="\nHospitalizations", title = "The Netherlands, National classification")
HOSPGRNL1 <- data_long %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_GR_COVIDcat)) + 
  geom_col(aes(y=Aantal)) + 
  scale_y_continuous(breaks = seq(from = 2000, to = 3900000, by = 2000), 
                     labels = scales::comma,
                     limits=c(0,12000),
                     expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", 
        axis.title.x=element_blank(), 
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + 
  labs(y="\nHospitalizations", 
       title = "The Netherlands, National classification")
HOSPGRNL2 <- data_long  %>% 
  ggplot(aes(AgeGroup, 
             fill=Morbidity_GR_COVIDcat)) + 
  geom_col(aes(y=Aantal),position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) +
  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), 
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), 
                     expand= c(0.005,0)) +
  labs(y="\n", fill="Risk", x="Age\n")

## Hospitalizations 2020 NL - EU classification
# Here, we use data from the Netherlands, aggregated by CBS.
# The code to obtain the aggregated data can be found in Rscripts/1. The Netherlands.

data <- read.table(text = "High Moderate Low
13 0 275
15 0 121
34 0 462
60	18	1053
137	24	2491
445	32	5828
1125	54	7338
2031	104	8809
1555	108	6931", header = TRUE, stringsAsFactors = FALSE)
data$AgeGroup = c("0-9", "10-19", "20-29", 
                  "30-39", "40-49", "50-59", "60-69", "70-79", "80+")
data_long <- data %>%  
  gather(key = "Morbidity_ECDC_COVIDcat", value = "Aantal", -AgeGroup) %>%
  mutate(Morbidity_ECDC_COVIDcat = paste(Morbidity_ECDC_COVIDcat, "risk", sep=" "))%>%
  mutate(Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat,
                                          levels = c("Moderate/high risk", 
                                                     "High risk", 'Moderate risk','Low risk'))) %>% 
  arrange(Morbidity_ECDC_COVIDcat) 
data_long$Morbidity_ECDC_COVIDcat[(data_long$AgeGroup=="0-9"| data_long$AgeGroup=="10-19"|
                                     data_long$AgeGroup=="20-29") &
                                    (data_long$Morbidity_ECDC_COVIDcat== "High risk" | 
                                       data_long$Morbidity_ECDC_COVIDcat== "Moderate risk")] <- "Moderate/high risk" # because of low values
HOSPECDCNL1 <- data_long %>%  
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + geom_col(aes(y=Aantal)) + 
  scale_y_continuous(breaks = seq(from = 2000, to = 3900000, by = 2000),  
                     labels = scales::comma, limits=c(0,12000), expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", axis.title.x=element_blank(), axis.text.x=element_blank(), axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + 
  labs(y="\nHospitalizations", title = "The Netherlands, ECDC-based classification")
HOSPECDCNL2 <- data_long  %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + 
  geom_col(aes(y=Aantal),position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"),
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), 
                     expand= c(0.005,0)) +
  labs(y="\n", fill="Risk", x="Age\n")


## Hospitalizations 2020 NO - FHI classification
HOSPFHI1 <- Inf_hosp_mort %>% 
  filter(!(is.na(AgeGroup) |is.na(Morbidity_FHI_COVIDcat) |
             is.na(Hospitalization_start))) %>% 
  as.data.frame()
HOSPFHI1 %>%  filter(!is.na(AgeGroup)) %>% 
  group_by(AgeGroup, Morbidity_FHI_COVIDcat) %>%
  summarise(n(), prop = round(n()/popsize$n*100, digits=3)) %>%  
  flextable::flextable() 
HOSPFHI1$Morbidity_FHI_COVIDcat <- factor(HOSPFHI1$Morbidity_FHI_COVIDcat,
                                          levels = c("Moderate/high risk", 
                                                     "High risk", "Moderate risk", 
                                                     "Low risk"))
HOSPFHI1$Morbidity_FHI_COVIDcat[(HOSPFHI1$AgeGroup=="10-19"|HOSPFHI1$AgeGroup=="20-29") & 
                                  (HOSPFHI1$Morbidity_FHI_COVIDcat== "High risk" |
                                     HOSPFHI1$Morbidity_FHI_COVIDcat== "Moderate risk")] <- "Moderate/high risk" # because of low values

HOSPFHI1 = HOSPFHI1 %>% filter(!AgeGroup=="0-9") %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_FHI_COVIDcat)) + geom_bar() + 
  scale_y_continuous(breaks = seq(from = 100, to = 80000, by = 100), 
                     limits = c(0, 500), expand= c(0.005,0),
                     labels = scales::comma) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", 
        axis.title.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(), 
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) +  
  labs(y="Hospitalizations",
       title = "Norway, National classification")


HOSPFHI2 <- Inf_hosp_mort  %>% 
  filter(!(is.na(AgeGroup) |is.na(Morbidity_FHI_COVIDcat) | is.na(Hospitalization_start))) 
HOSPFHI2$Morbidity_FHI_COVIDcat <- factor(HOSPFHI2$Morbidity_FHI_COVIDcat, 
                                          levels = c("Moderate/high risk", 
                                                     "High risk", "Moderate risk",
                                                     "Low risk"))
HOSPFHI2$Morbidity_FHI_COVIDcat[(HOSPFHI2$AgeGroup=="10-19"|HOSPFHI2$AgeGroup=="20-29") &
                                  (HOSPFHI2$Morbidity_FHI_COVIDcat== "High risk" | 
                                     HOSPFHI2$Morbidity_FHI_COVIDcat== "Moderate risk")] <- "Moderate/high risk" # because of low values
HOSPFHI2 %>% group_by(AgeGroup, Morbidity_FHI_COVIDcat) %>% summarise(n=n())
HOSPFHI2 = HOSPFHI2 %>% filter(!AgeGroup=="0-9") %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_FHI_COVIDcat)) +  
  geom_bar(stat="count", position = "fill") + 
  theme_bw() + scale_fill_manual(values=group.colors) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1),
        legend.position="none", 
        plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"),
                     expand= c(0.005,0)) + labs(y="\n\n", x="Age\n")

## Hospitalizations 2020 NO - EU classification
HOSPECDC1 <- Inf_hosp_mort %>% 
  filter(!(is.na(AgeGroup) |is.na(Morbidity_ECDC_COVIDcat)| is.na(Hospitalization_start))) 
HOSPECDC1 %>%  filter(!is.na(AgeGroup)) %>% 
  group_by(AgeGroup, Morbidity_ECDC_COVIDcat) %>% 
  summarise(n(), prop = round(n()/popsize$n*100, digits=3)) %>%   
  flextable::flextable() 
HOSPECDC1$Morbidity_ECDC_COVIDcat <- factor(HOSPECDC1$Morbidity_ECDC_COVIDcat, 
                                            levels = c("Moderate/high risk", "High risk", 
                                                       "Moderate risk", "Low risk"))
HOSPECDC1$Morbidity_ECDC_COVIDcat[(HOSPECDC1$AgeGroup=="10-19"|
                                     HOSPECDC1$AgeGroup=="20-29"|HOSPECDC1$AgeGroup=="30-39") & 
                                    (HOSPECDC1$Morbidity_ECDC_COVIDcat== "High risk" | 
                                       HOSPECDC1$Morbidity_ECDC_COVIDcat== "Moderate risk")] <- "Moderate/high risk" # because of low values

HOSPECDC1 = HOSPECDC1 %>% filter(!AgeGroup=="0-9") %>% 
  ggplot(aes(AgeGroup,
             fill=Morbidity_ECDC_COVIDcat)) + 
  geom_bar() + 
  scale_y_continuous(breaks = seq(from = 100, to = 80000, by = 100), 
                     limits = c(0, 500), expand= c(0.005,0),
                     labels = scales::comma) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", 
        axis.title.x=element_blank(), 
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(), 
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + 
  labs(y="Hospitalizations",
       title = "Norway, ECDC-based classification")
HOSPECDC2 <- Inf_hosp_mort   %>%
  filter(!(is.na(AgeGroup) |is.na(Morbidity_ECDC_COVIDcat) |is.na(Hospitalization_start))) 
HOSPECDC2$Morbidity_ECDC_COVIDcat <- factor(HOSPECDC2$Morbidity_ECDC_COVIDcat, 
                                            levels = c("Moderate/high risk",
                                                       "High risk", "Moderate risk",
                                                       "Low risk"))
HOSPECDC2$Morbidity_ECDC_COVIDcat[(HOSPECDC2$AgeGroup=="10-19"|
                                     HOSPECDC2$AgeGroup=="20-29"|
                                     HOSPECDC2$AgeGroup=="30-39") & 
                                    (HOSPECDC2$Morbidity_ECDC_COVIDcat== "High risk" |
                                       HOSPECDC2$Morbidity_ECDC_COVIDcat== "Moderate risk")] <- "Moderate/high risk" # because of low values
HOSPECDC2 = HOSPECDC2 %>% 
  filter(!AgeGroup=="0-9") %>% 
  ggplot(aes(AgeGroup, 
             fill=Morbidity_ECDC_COVIDcat)) + 
  geom_bar(stat="count", position = "fill") + 
  theme_bw() + scale_fill_manual(values=group.colors, 
                                 labels=c('High', 'Moderate', 'Low')) + 
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1), 
        plot.margin = unit(c(0, 0.2, 0.2, 0,2), "cm"))  +
  scale_y_continuous(labels = function(x) paste0(x*100, "%"),
                     expand= c(0.005,0)) + 
  labs(y="\n\n", x="Age\n")


## Deaths 2020 NL - NL classification
# Here, we use data from the Netherlands, aggregated by CBS.
# The code to obtain the aggregated data can be found in Rscripts/1. The Netherlands.

data <- read.table(text = "High Moderate Low
                           20 0 55
                           50	22	216
150	118	742
282	420	1936
179	500	2546", header = TRUE, stringsAsFactors = FALSE)
data$AgeGroup = c("40-49", "50-59", "60-69", "70-79", "80+")
data_long <- data %>% 
  gather(key = "Morbidity_GR_COVIDcat", value = "Aantal", -AgeGroup) %>%
  mutate(Morbidity_GR_COVIDcat = paste(Morbidity_GR_COVIDcat, "risk", sep=" "))%>%
  mutate(Morbidity_GR_COVIDcat = factor(Morbidity_GR_COVIDcat,
                                        levels = c("Moderate/high risk",
                                                   "High risk", 'Moderate risk', 
                                                   'Low risk'))) %>% 
  arrange(Morbidity_GR_COVIDcat) 
data_long$Morbidity_GR_COVIDcat[(data_long$AgeGroup=="40-49") & 
                                  (data_long$Morbidity_GR_COVIDcat== "High risk" | 
                                     data_long$Morbidity_GR_COVIDcat== "Moderate risk")] <- "Moderate/high risk" # because of low values
MORTGRNL1 <- data_long %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_GR_COVIDcat)) + geom_col(aes(y=Aantal)) + 
  scale_y_continuous(breaks = seq(from = 500, 
                                  to = 3900000,
                                  by = 500), 
                     labels = scales::comma, 
                     limits=c(0,3500), 
                     expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none",
        axis.title.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + 
  labs(y="\nDeaths\n", 
       title = "The Netherlands, National classification")
MORTGRNL2 <- data_long  %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_GR_COVIDcat)) +
  geom_col(aes(y=Aantal),position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) + 
  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), 
        axis.text.x = element_text(angle = 90,
                                   vjust = 0.5,
                                   hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), 
                     expand= c(0.005,0)) + 
  labs(y="\n", fill="Risk", x="Age\n")

## Deaths 2020 NL - EU classification
# Here, we use data from the Netherlands, aggregated by CBS.
# The code to obtain the aggregated data can be found in Rscripts/1. The Netherlands.

data <- read.table(text = "High Moderate Low
                           18	 0 	57
                           62	0 226
                           242	11	757
639	27	1972
608	40	2577", header = TRUE, stringsAsFactors = FALSE)
data$AgeGroup = c("40-49", "50-59", "60-69", "70-79", "80+")
data_long <- data %>%  gather(key = "Morbidity_ECDC_COVIDcat", value = "Aantal", -AgeGroup) %>%
  mutate(Morbidity_ECDC_COVIDcat = paste(Morbidity_ECDC_COVIDcat, "risk", sep=" "))%>%
  mutate(Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat,
                                          levels = c("Moderate/high risk", 
                                                     "High risk", 'Moderate risk', 
                                                     'Low risk'))) %>% 
  arrange(Morbidity_ECDC_COVIDcat) 
data_long$Morbidity_ECDC_COVIDcat[(data_long$AgeGroup=="40-49"|
                                     data_long$AgeGroup=="50-59") & 
                                    (data_long$Morbidity_ECDC_COVIDcat== "High risk" |
                                       data_long$Morbidity_ECDC_COVIDcat== "Moderate risk")] <- "Moderate/high risk" # because of low values
MORTECDCNL1 <- data_long %>% filter(AgeGroup %in% c("40-49", "50-59", "60-69", "70-79", "80+")) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + 
  geom_col(aes(y=Aantal)) + 
  scale_y_continuous(breaks = seq(from = 500, 
                                  to = 3900000,
                                  by = 500), 
                     labels = scales::comma,
                     limits=c(0,3500), 
                     expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", 
        axis.title.x=element_blank(), 
        axis.text.x=element_blank(), 
        axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + 
  labs(y="\nDeaths\n", 
       title = "The Netherlands, ECDC-based classification")
MORTECDCNL2 <- data_long  %>%
  filter(AgeGroup %in% c("40-49", "50-59", "60-69", "70-79", "80+")) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) +
  geom_col(aes(y=Aantal),position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) + 
  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"),
        axis.text.x = element_text(angle = 90,
                                   vjust = 0.5, 
                                   hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), 
                     expand= c(0.005,0)) +
  labs(y="\n", fill="Risk", x="Age\n")


## Deaths 2020 NO - FHI classification
MORTFHI1 <- Inf_hosp_mort %>% 
  filter(!(is.na(AgeGroup)|is.na(Morbidity_FHI_COVIDcat) | is.na(Mortality_Date))) %>%   
  filter(AgeGroup %in% c("40-49", "50-59", "60-69", "70-79", "80+")) %>%
  ggplot(aes(AgeGroup, fill=Morbidity_FHI_COVIDcat)) + 
  geom_bar() + 
  scale_y_continuous(breaks = seq(from = 50, to = 80000, by = 50), 
                     limits = c(0, 350),
                     expand= c(0.005,0), 
                     labels = scales::comma) +
  theme_bw() + scale_fill_manual(values=group.colors) + 
  theme(legend.position="none", axis.title.x=element_blank(), 
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),                       
         plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) +
  labs(y="Deaths\n",
       title = "Norway, National classification")
MORTFHI2 <- Inf_hosp_mort  %>% 
  filter(!(is.na(AgeGroup)|is.na(Morbidity_FHI_COVIDcat) | is.na(Mortality_Date))) %>%   
  filter(AgeGroup %in% c("40-49", "50-59", "60-69", "70-79", "80+")) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_FHI_COVIDcat)) + 
  geom_bar(stat="count", position = "fill") + 
  theme_bw() + scale_fill_manual(values=group.colors) + 
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1),
        legend.position="none", 
        plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"),
                     expand= c(0.005,0)) +
  labs(y="\n\n", x="Age\n")


## Deaths 2020 NO - EU classification
MORTECDC1 <- Inf_hosp_mort %>% 
  filter(!(is.na(AgeGroup)|is.na(Morbidity_ECDC_COVIDcat) | is.na(Mortality_Date))) %>%    
  filter(AgeGroup %in% c("40-49", "50-59", "60-69", "70-79", "80+")) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) +
    geom_bar() + 
  scale_y_continuous(breaks = seq(from = 50, to = 80000, by = 50), 
                     limits = c(0, 350), 
                     expand= c(0.005,0), 
                     labels = scales::comma) +
  theme_bw() + scale_fill_manual(values=group.colors) + 
    theme(legend.position="none", 
          axis.title.x=element_blank(), 
          axis.text.x=element_blank(), 
          axis.ticks.x=element_blank(),
          plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + 
    labs(y="Deaths\n", 
         title = "Norway, ECDC-based classification")
MORTECDC2 <- Inf_hosp_mort  %>% 
  filter(!(is.na(AgeGroup)|is.na(Morbidity_ECDC_COVIDcat)|is.na(Mortality_Date))) %>%  
  filter(AgeGroup %in% c("40-49", "50-59", "60-69", "70-79", "80+")) %>%
    ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + 
    geom_bar(stat="count", position = "fill") + 
  theme_bw() + scale_fill_manual(values=group.colors) +  
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1),
          legend.position="none", plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), 
                     expand= c(0.005,0)) + 
    labs(y="\n\n", 
         x="Age\n")


BARPLOTS  = cowplot::plot_grid(HOSPGRNL1 + theme(axis.text.x = element_blank(),
                                                 axis.ticks.x = element_blank(),
                                                 axis.title.x = element_blank()), 
                               HOSPFHI1 + theme(axis.text.x = element_blank(),
                                                axis.ticks.x = element_blank(),
                                                axis.title.x = element_blank()), 
                               HOSPGRNL2 + theme(legend.position="none"), 
                               HOSPFHI2 + theme(legend.position="none"), 
                               HOSPECDCNL1 + theme(axis.text.x = element_blank(),
                                                   axis.ticks.x = element_blank(),
                                                   axis.title.x = element_blank()), 
                               HOSPECDC1 + theme(axis.text.x = element_blank(),
                                                 axis.ticks.x = element_blank(),
                                                 axis.title.x = element_blank()), 
                               HOSPECDCNL2 + theme(legend.position="none"), 
                               HOSPECDC2 + theme(legend.position="none"), 
                               MORTGRNL1 + theme(axis.text.x = element_blank(),
                                                 axis.ticks.x = element_blank(),
                                                 axis.title.x = element_blank()), 
                               MORTFHI1 + theme(axis.text.x = element_blank(),
                                                axis.ticks.x = element_blank(),
                                                axis.title.x = element_blank()), 
                               MORTGRNL2 + theme(legend.position="none"), 
                               MORTFHI2 + theme(legend.position="none"), 
                               MORTECDCNL1 + theme(axis.text.x = element_blank(),
                                                   axis.ticks.x = element_blank(),
                                                   axis.title.x = element_blank()),
                               MORTECDC1 + theme(axis.text.x = element_blank(),
                                                 axis.ticks.x = element_blank(),
                                                 axis.title.x = element_blank()),
                               MORTECDCNL2 + theme(legend.position="none"),
                               MORTECDC2 + theme(legend.position="none"),
                               align = "v", ncol=2, rel_heights = c(1,1.3, 1,1.3, 2),
                               labels=c("A", "B", "", "", "C", "D", "", "", "E", "F"))
legend <- cowplot::get_legend(legendplot+  theme(legend.position="bottom", 
                                                 legend.title = element_text(size = 14),
                                                 legend.text = element_text(size = 14))+ 
                                scale_fill_manual(values=group.colors, 
                                                  labels=c('High', 'Moderate', 'Low')) + 
                                labs(fill="Risk due to chronic medical conditions")) 

cowplot::plot_grid(legend, BARPLOTS, ncol=1, nrow = 2, rel_heights = c(0.045, 1))    
ggsave("3. Output/Classifications/Figure 4. Barplots Hospitalizations and deceased, national and ECDC classification for NL and Norway.pdf", 
       width = 24.5, height = 20, units = "cm", dpi=320, limitsize = FALSE)


## Table 2: Performance and accuracy of COVID-19 classifications for severe 
# COVID-19 for all ages, ages <65 and <60 years and sensitivity analyses. 
#  Hospitalizations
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
cat("MSE ECDC-based classificaiton:", mean((predmodels$predmodel2 - predmodels$Hosp)^2),  "; SD:", sd((predmodels$predmodel2 - predmodels$Hosp)^2), "\n")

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

# Mortality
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
         brier1 = ((predmodels$predmodel1 - predmodels$Mort)^2),
         brier2 = ((predmodels$predmodel2 - predmodels$Mort)^2))


cat("MSE National classification:", round(mean(brier1)*1000, digits = 6), "; SD:", round(sd(brier1)*1000, digits = 6))
cat("MSE ECDC-based classification:", round(mean(brier2)*1000, digits = 6), "; SD:", round(sd(brier2)*1000, digits = 6))

## Calculate difference with 95% CI
d <- predmodels[complete.cases(predmodels)]

diff <- (d$brier1 - d$brier2) *1000

mean_diff = mean(diff)
se_diff <- sd(diff) / sqrt(lenght(diff))
ci <- mean_diff + c(-1, 1) * 
  qt(0.975, df = length(diff) - 1) * se_diff

round(mean_diff, digits = 7); round(ci, digits = 7)

# AUC
roc_n <- pROC::roc(BaselineMort$Mort, predict(model1, type = "response"))
roc_eu <- pROC::roc(BaselineMort$Mort, predict(model2, type = "response"))

auc(roc_n)
auc(roc_eu)
roc.test(roc_n, roc_eu, method = "delong") # incl. 95% CI of difference


# sensitivity, specificity, PPV, and NPV
crosstableclass = BaselineMort %>% 
  mutate(Morbidity_FHI_COVIDcat_HM = as.factor(ifelse(Morbidity_FHI_COVIDcat =="High risk" | Morbidity_FHI_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Morbidity_ECDC_COVIDcat_HM = as.factor(ifelse(Morbidity_ECDC_COVIDcat =="High risk" | Morbidity_ECDC_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Mort_PN = as.factor(ifelse(Mort==1, "Positive", "Negative")))
confusionMatrix(data = crosstableclass$Morbidity_FHI_COVIDcat_HM, reference = crosstableclass$Mort_PN, positive = "Positive")
confusionMatrix(data = crosstableclass$Morbidity_ECDC_COVIDcat_HM, reference = crosstableclass$Mort_PN, positive = "Positive")



# Supplement #### 

#### SFig 1. Upset plots discordant general population ####
# Supplementary Figure 1. UpSet figure with chronic conditions in the discordant 
# general population. A-B) National and C-D) ECDC-based medical risk 
# classification for severe COVID-19. The left bars show the number and 
# proportion of each chronic medical condition category in the population. 
# Orange bars indicate the high-risk chronic conditions according to the 
# classification, while blue bars indicate moderate-risk chronic conditions. The 
# dots represent the presence of one or more chronic medical condition 
# combinations in an individual, with the upper bars showing the 10 most common 
# combinations.
# Note; Panels B and D are generated below. Panels A and C are generated in the 
# CBS environment. Panels are afterwards combined using Adobe Acrobat.

popsize = BaselineOverview  %>% 
  filter(Morbidity_FHI_COVIDcat != Morbidity_ECDC_COVIDcat)%>% 
  summarise(n=n())
upset_data = BaselineOverviewDiseases %>% 
  filter(Morbidity_FHI_COVIDcat != Morbidity_ECDC_COVIDcat) %>%
  select(contains(c("id", "Morbidity_"))) %>%
  select(-contains("cat")) 
upset_data = upset_data %>%  
  pivot_longer(-id) %>% 
  filter(value==1)%>% filter(grepl("FHI", name)) %>%  
  disease_names()%>% 
  mutate(name = pad_right(name))  ;gc()
upset_data %>% group_by(name) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0), 
            prop = round(n()/nrow(upset_data)*100, digits=3)) %>%
  arrange(desc(prop))  %>% 
  flextable::flextable()
upset_data = upset_data %>% pivot_wider(names_from = name, 
                                        values_from = value,
                                        values_fill = 0,
                                        values_fn = sum) %>% 
  select(-id); gc()
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F, order.by = "freq",set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10,
              mb.ratio = c(0.3, 0.7),
              text.scale = c(1,1,1,1,1,0.85),
              set_size.scale_max = 250000)  
plot +  grid.text(label = "Norway, National classification",
                  x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_FHI = grid.grab()

upset_data = BaselineOverviewDiseases %>% 
  filter(Morbidity_FHI_COVIDcat != Morbidity_ECDC_COVIDcat) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat"))%>% 
  pivot_longer(-id) %>%
  filter(value==1)
upset_data = upset_data %>% 
  filter(grepl("ECDC", name)) %>%   
  disease_names() %>% 
  mutate(name = pad_right(name))  ;gc()
upset_data %>% group_by(name) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0),
            prop = round(n()/nrow(upset_data)*100, digits=3)) %>% 
  arrange(desc(prop))  %>% 
  flextable::flextable()
upset_data = upset_data %>% 
  pivot_wider(names_from = name,
              values_from = value, 
              values_fill = 0, 
              values_fn = sum) %>%  
  select(-id); gc()
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F, order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10, 
              mb.ratio = c(0.3, 0.7),
              text.scale = c(1,1,1,1,1,0.85),
              set_size.scale_max = 250000)  
plot +  grid.text(label = "Norway, ECDC-based classification",
                  x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_ECDC = grid.grab()

UPSETNO = cowplot::plot_grid(UpsetNO_FHI, UpsetNO_ECDC,
                             ncol=1, align = "v", labels=c("B", "D"))
ggsave("3. Output/Classifications/SFig 1. Upsetplots Discordant.pdf",
       UPSETNO, width = 18, height = 20, units = "cm", dpi=320, limitsize = FALSE)


# Supplementary Figure 2. UpSet figure with chronic conditions in the 
# hospitalized and deceased population. A-B and E-F) National and C-D and G-H) 
# ECDC-based medical risk classification for severe COVID-19. The left bars show 
# the number and proportion of each chronic medical condition category in the 
# population. Orange bars indicate the high-risk chronic conditions according to 
# the classification, while blue bars indicate moderate-risk chronic conditions. 
# The dots represent the presence of one or more chronic medical condition 
# combinations in an individual, with the upper bars showing the 10 most common 
# combinations.

#### Hosp ####
popsize = Inf_hosp_mort %>% 
  filter(!is.na(Hospitalization_start)) %>%  
  summarise(n=n())

upset_data = Inf_hosp_mort %>% 
  filter(!is.na(Hospitalization_start)) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) %>% 
  pivot_longer(-id) %>% 
  filter(value==1) 
upset_data = upset_data %>% 
  filter(grepl("FHI", name)) %>% 
  disease_names() %>% 
  mutate(name = pad_right(name))  ;gc()
upset_data %>% group_by(name) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0), 
            prop = round(n()/nrow(upset_data)*100, digits=3)) %>% 
  arrange(desc(prop))  %>% flextable::flextable()
upset_data = upset_data %>% 
  pivot_wider(names_from = name, values_from = value, 
              values_fill = 0, values_fn = sum) %>%   
  select(-id); gc()
upset_data[upset_data == 2] <- 1
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F,  order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", 
              sets.x.label = "",
              nintersects = 10,  
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              mb.ratio = c(0.3, 0.7), text.scale = c(1,1,1,1,1,0.85),
              set_size.scale_max = 325)   
plot +  grid.text(label = "Norway, National classification", x = 0.06, y = .965, 
                  just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsethospNO_FHI = grid.grab()

upset_data = Inf_hosp_mort %>% 
  filter(!is.na(Hospitalization_start)) %>% 
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) %>% 
  pivot_longer(-id) %>% filter(value==1) 
upset_data = upset_data  %>% filter(grepl("ECDC", name)) %>%  
  disease_names()  %>% 
  mutate(name = pad_right(name));gc()
upset_data %>% group_by(name) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0), 
            prop = round(n()/nrow(upset_data)*100, digits=3)) %>% 
  arrange(desc(prop))  %>% 
  flextable::flextable()
upset_data = upset_data %>% 
  pivot_wider(names_from = name, values_from = value, 
              values_fill = 0, values_fn = sum) %>%   
  select(-id); gc()
upset_data[upset_data == 2] <- 1
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F,  order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", 
              sets.x.label = "",
              nintersects = 10,  
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              mb.ratio = c(0.3, 0.7), text.scale = c(1,1,1,1,1,0.85),
              set_size.scale_max = 325)  
plot +  grid.text(label = "Norway, ECDC-based classification", 
                  x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsethospNO_ECDC = grid.grab()

####  Deceased population
popsize = Inf_hosp_mort %>% 
  filter(!is.na(Mortality_Date)) %>%  
  summarise(n=n())
upset_data = Inf_hosp_mort %>%
  filter(!is.na(Mortality_Date)) %>%
  select(contains(c("id", "Morbidity_"))) %>% 
  select(-contains("cat")) %>% 
  pivot_longer(-id) %>% filter(value==1) 
upset_data = upset_data  %>% 
  filter(grepl("FHI", name)) %>% 
  disease_names() %>% 
  mutate(name = pad_right(name))  ;gc()
upset_data %>% group_by(name) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0), 
            prop = round(n()/nrow(upset_data)*100, digits=3)) %>% 
  arrange(desc(prop))  %>%
  flextable::flextable()
upset_data = upset_data %>% 
  pivot_wider(names_from = name, 
              values_from = value, 
              values_fill = 0,
              values_fn = sum) %>%   
  select(-id); gc()
upset_data = as.data.frame(upset_data)
upset(upset_data,  
      sets = colnames(upset_data), 
      keep.order = F, 
      order.by = "freq",
      set_size.show = T,
      mainbar.y.label = "Combinations of\nchronic conditions", 
      sets.x.label = "",
      #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
      nsets = 4,
      nintersects = 10, 
      mb.ratio = c(0.3, 0.7),
      text.scale = c(1,1,1,1,1,0.85),
      set_size.scale_max = 125)  
plot +  grid.text(label = "Norway, National classification",
                  x = 0.06, y = .965, just = "left", 
                  gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetdeceasedNO_FHI = grid.grab()


# Deceased population ECDC
upset_data = Inf_hosp_mort %>% 
  filter(!is.na(Mortality_Date)) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) %>%  
  pivot_longer(-id) %>% filter(value==1) 
upset_data = upset_data  %>% filter(grepl("ECDC", name)) %>%  disease_names() %>% 
  mutate(name = pad_right(name))  ;gc()
upset_data %>% group_by(name) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0), 
            prop = round(n()/nrow(upset_data)*100, digits=3)) %>% 
  arrange(desc(prop))  %>% flextable::flextable()
upset_data = upset_data %>% pivot_wider(names_from = name, values_from = value, 
                                        values_fill = 0, values_fn = sum) %>% 
  select(-id); gc()
upset_data = as.data.frame(upset_data)
upset(upset_data,   sets = colnames(upset_data), 
      keep.order = F,  order.by = "freq", set_size.show = T,
      mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
      #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
      nintersects = 10,   mb.ratio = c(0.3, 0.7), text.scale = c(1,1,1,1,1,0.85),
      set_size.scale_max = 125)   
plot +  grid.text(label = "Norway, ECDC-based classification", 
                  x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetdeceasedNO_ECDC = grid.grab()

UPSETNO = cowplot::plot_grid(UpsethospNO_FHI, UpsethospNO_ECDC, 
                             UpsetdeceasedNO_FHI, UpsetdeceasedNO_ECDC, 
                             ncol=2, align = "v", 
                             labels=c("B", "D", "F", "G"));UPSETNO
ggsave("3. Output/Classifications/Fig 6. Upsetplots_Hosp Deceased.pdf",
       UPSETNO, width = 18, height = 40, units = "cm", dpi=320, limitsize = FALSE)


# Supplementary Figure 3. UpSet figure with chronic conditions in the discordant 
# hospitalized and deceased population. A-B and E-F) National and C-D and G-H) 
# ECDC-based medical risk classification for severe COVID-19. The left bars show 
# the number and proportion of each chronic medical condition category in the 
# population. Orange bars indicate the high-risk chronic conditions according to 
# the classification, while blue bars indicate moderate-risk chronic conditions. 
# The dots represent the presence of one or more chronic medical condition 
# combinations in an individual, with the upper bars showing the 10 most common 
# combinations.

#### Discordant Hosp ####
popsize = Inf_hosp_mort %>% 
  filter(!(is.na(Hospitalization_start) | 
             (Morbidity_FHI_COVIDcat == Morbidity_ECDC_COVIDcat))) %>%  
  summarise(n=n())

upset_data = Inf_hosp_mort %>% 
  filter(!(is.na(Hospitalization_start) |
             (Morbidity_FHI_COVIDcat == Morbidity_ECDC_COVIDcat))) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) %>% 
  pivot_longer(-id) %>% 
  filter(value==1) 
upset_data = upset_data %>% 
  filter(grepl("FHI", name)) %>% 
  disease_names() %>% 
  mutate(name = pad_right(name))  ;gc()
upset_data %>% group_by(name) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0), 
            prop = round(n()/nrow(upset_data)*100, digits=3)) %>% 
  arrange(desc(prop))  %>% flextable::flextable()
upset_data = upset_data %>% 
  pivot_wider(names_from = name, values_from = value, 
              values_fill = 0, values_fn = sum) %>%   
  select(-id); gc()
upset_data[upset_data == 2] <- 1
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F,  order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", 
              sets.x.label = "",
              nintersects = 10,  
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              mb.ratio = c(0.3, 0.7), text.scale = c(1,1,1,1,1,0.85),
              set_size.scale_max = 325)   
plot +  grid.text(label = "Norway, National classification", x = 0.06, y = .965, 
                  just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsethospNO_FHI = grid.grab()

upset_data = Inf_hosp_mort %>% 
  filter(!(is.na(Hospitalization_start) | 
             (Morbidity_FHI_COVIDcat == Morbidity_ECDC_COVIDcat))) %>% 
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) %>% 
  pivot_longer(-id) %>% filter(value==1) 
upset_data = upset_data  %>% filter(grepl("ECDC", name)) %>%  
  disease_names()  %>% 
  mutate(name = pad_right(name));gc()
upset_data %>% group_by(name) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0), 
            prop = round(n()/nrow(upset_data)*100, digits=3)) %>% 
  arrange(desc(prop))  %>% 
  flextable::flextable()
upset_data = upset_data %>% 
  pivot_wider(names_from = name, values_from = value, 
              values_fill = 0, values_fn = sum) %>%   
  select(-id); gc()
upset_data[upset_data == 2] <- 1
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F,  order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", 
              sets.x.label = "",
              nintersects = 10,  
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              mb.ratio = c(0.3, 0.7), text.scale = c(1,1,1,1,1,0.85),
              set_size.scale_max = 325)  
plot +  grid.text(label = "Norway, ECDC-based classification", 
                  x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsethospNO_ECDC = grid.grab()


popsize = Inf_hosp_mort %>% filter(!is.na(Mortality_Date)) %>%  
  summarise(n=n())

#### Discordant Deceased population
upset_data = Inf_hosp_mort %>%
  filter(!(is.na(Mortality_Date) | 
             (Morbidity_FHI_COVIDcat == Morbidity_ECDC_COVIDcat))) %>%
  select(contains(c("id", "Morbidity_"))) %>% 
  select(-contains("cat")) %>% 
  pivot_longer(-id) %>% filter(value==1) 
upset_data = upset_data  %>% filter(grepl("FHI", name)) %>% 
  disease_names() %>% 
  filter(!grepl("obesity|Kidney", name)) %>% 
  mutate(name = pad_right(name))  ;gc()
upset_data %>% group_by(name) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0), 
            prop = round(n()/nrow(upset_data)*100, digits=3)) %>% 
  arrange(desc(prop))  %>% flextable::flextable()
upset_data = upset_data %>% 
  pivot_wider(names_from = name, values_from = value, 
              values_fill = 0, values_fn = sum) %>%   
  select(-id); gc()
upset_data = as.data.frame(upset_data)
upset(upset_data,   sets = colnames(upset_data), 
      keep.order = F,  order.by = "freq", set_size.show = T,
      mainbar.y.label = "Combinations of\nchronic conditions", 
      sets.x.label = "",
      #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
      nsets = 4, nintersects = 10,   mb.ratio = c(0.3, 0.7),
      text.scale = c(1,1,1,1,1,0.85),
      set_size.scale_max = 125)  
plot +  grid.text(label = "Norway, National classification",
                  x = 0.06, y = .965, just = "left", 
                  gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetdeceasedNO_FHI = grid.grab()


# Deceased population ECDC
upset_data = Inf_hosp_mort %>% 
  filter(!(is.na(Mortality_Date) | 
             (Morbidity_FHI_COVIDcat == Morbidity_ECDC_COVIDcat))) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) %>%  
  pivot_longer(-id) %>% filter(value==1) 
upset_data = upset_data  %>% filter(grepl("ECDC", name)) %>%  disease_names() %>% 
  mutate(name = pad_right(name))  ;gc()
upset_data %>% group_by(name) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0), 
            prop = round(n()/nrow(upset_data)*100, digits=3)) %>% 
  arrange(desc(prop))  %>% flextable::flextable()
upset_data = upset_data %>% pivot_wider(names_from = name, values_from = value, 
                                        values_fill = 0, values_fn = sum) %>% 
  select(-id); gc()
upset_data = as.data.frame(upset_data)
upset(upset_data,   sets = colnames(upset_data), 
      keep.order = F,  order.by = "freq", set_size.show = T,
      mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
      #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
      nintersects = 10,   mb.ratio = c(0.3, 0.7), text.scale = c(1,1,1,1,1,0.85),
      set_size.scale_max = 125)   
plot +  grid.text(label = "Norway, ECDC-based classification", 
                  x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetdeceasedNO_ECDC = grid.grab()

UPSETNO = cowplot::plot_grid(UpsethospNO_FHI, UpsethospNO_ECDC, 
                             UpsetdeceasedNO_FHI, UpsetdeceasedNO_ECDC, 
                             ncol=2, align = "v", 
                             labels=c("B", "D", "F", "G"));UPSETNO
ggsave("3. Output/Classifications/SFig 3. Upsetplots Discordant_Hosp Deceased.pdf",
       UPSETNO, width = 18, height = 40, units = "cm", dpi=320, limitsize = FALSE)



#### Suppl Fig 4: Discordance hospitalized and deceased population NO and NL 
# classification, Norwegian data ####
# Supplementary Figure 4. Discordance in assigning risk status to individuals 
# between the Dutch and Norwegian national classifications in the A-B) general
# population, C-D) hospitalized population, and E-F) deceased population. The 
# discordance between the ECDC-based and each national classification was
# calculated as the proportion of the general populations with a different risk
# status (off-diagonal elements). Concordance is the proportion of the
# population classified into the same risk group (diagonal elements). Since
# every individual belongs to one of the risk groups, the elements of the matrix 
# plots add up to 100%. 

# A) Discordance Hosp Population Norway
Inf_hosp_mort$Morbidity_RIVM_COVIDcat[Inf_hosp_mort$Morbidity_RIVM_COVIDcat=="Low risk" & 
                                        Inf_hosp_mort$Morbidity_FHI_Diabetes_MR==1] <-  "Moderate risk"
Inf_hosp_mort$Morbidity_RIVM_COVIDcat[Inf_hosp_mort$Morbidity_RIVM_COVIDcat=="Low risk" & 
                                        Inf_hosp_mort$Morbidity_FHI_Obesity_MR==1] <-  "Moderate risk"
Inf_hosp_mort$Morbidity_RIVM_COVIDcat[Inf_hosp_mort$Morbidity_RIVM_COVIDcat=="Low risk" & 
                                        Inf_hosp_mort$Morbidity_FHI_Stroke_MR==1] <-  "Moderate risk"

NO_NL_Hosp= Inf_hosp_mort %>%
  filter(!(is.na(AgeGroup) |is.na(Morbidity_FHI_COVIDcat)))   %>%
  filter(!is.na(Hospitalization_start))  
NO_NL_Hosp  %>% group_by(Morbidity_FHI_COVIDcat,Morbidity_RIVM_COVIDcat) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0), 
            prop = round(n()/nrow(NO_EU_Hosp)*100, digits=3))  %>% 
  flextable::flextable() 
NO_NL_Hosp$Morbidity_RIVM_COVIDcat <- factor(NO_NL_Hosp$Morbidity_RIVM_COVIDcat, 
                                             levels = c("High risk", "Moderate risk", "Low risk"))
NO_NL_Hosp$Morbidity_FHI_COVIDcat <- factor(NO_NL_Hosp$Morbidity_FHI_COVIDcat,
                                            levels = c("High risk", "Moderate risk", "Low risk"))
caret::confusionMatrix(data = NO_NL_Hosp$Morbidity_RIVM_COVIDcat, 
                       reference = NO_NL_Hosp$Morbidity_FHI_COVIDcat)
Total = NO_NL_Hosp %>% summarise(n=n())
NO_NL_Hosp = NO_NL_Hosp %>%   mutate(N=n()) %>%
  group_by(Morbidity_FHI_COVIDcat, Morbidity_RIVM_COVIDcat) %>% 
  summarise(n=n())
NO_NL_Hosp_FHI = NO_NL_Hosp  %>% 
  group_by(Morbidity_FHI_COVIDcat) %>%
  summarise(n = sum(n), 
            Morbidity_RIVM_COVIDcat = "Total")
NO_NL_Hosp_ECDC = NO_NL_Hosp  %>% 
  group_by(Morbidity_RIVM_COVIDcat) %>% 
  summarise(n = sum(n), 
            Morbidity_FHI_COVIDcat = "Total")
NO_NL_Hosp = bind_rows(NO_NL_Hosp, NO_NL_Hosp_FHI, NO_NL_Hosp_ECDC) %>% 
  ungroup() %>% 
  add_row(Morbidity_RIVM_COVIDcat = "Total", 
          Morbidity_FHI_COVIDcat = "Total", 
          n = as.numeric(Total$n)) %>%
  ungroup()
NO_NL_Hosp = NO_NL_Hosp %>%  
  mutate(prop = as.numeric(n/Total$n))  %>% 
  mutate(Morbidity_FHI_COVIDcat = factor(Morbidity_FHI_COVIDcat, 
                                         levels = c("High risk", "Moderate risk", 
                                                    "Low risk", 'Total')),
         Morbidity_RIVM_COVIDcat = factor(Morbidity_RIVM_COVIDcat,
                                          levels = c("Total", "Low risk", 
                                                     "Moderate risk", "High risk"))) %>%
  ggplot(aes(x=Morbidity_FHI_COVIDcat,
             y=Morbidity_RIVM_COVIDcat, 
             fill=prop, 
             label=paste0(round(prop*100, digits=1), "%"))) + 
  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(Morbidity_RIVM_COVIDcat == Morbidity_FHI_COVIDcat,
                               paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(Morbidity_RIVM_COVIDcat != Morbidity_FHI_COVIDcat,
                               paste0(round(prop*100, digits=1), "%"), "")), fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) + 
  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="Norwegian classification",
       y="Dutch\nclassification",
       title="Norway; Hospitalized population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 17.0% (95%CI 15.5-18.6%)
Concordance = 83.0% (95%CI 81.4-84.5%)") +
  geom_hline(yintercept = 1.5, color = "black") + 
  geom_vline(xintercept = 3.5, color = "black") 


# B) Discordance Deceased Population Norway
NO_NL_Mort= Inf_hosp_mort %>%
  filter(!(is.na(AgeGroup) | is.na(Morbidity_FHI_COVIDcat)| is.na(Mortality_Date)))  %>% 
  group_by(Morbidity_FHI_COVIDcat,Morbidity_RIVM_COVIDcat) %>%
  summarise(n=formatC(n(), format = "f", digits = 0), 
            prop = round(n()/nrow(NO_EU_Hosp)*100, digits=3))  %>% 
  flextable::flextable() 
NO_NL_Mort$Morbidity_RIVM_COVIDcat <- factor(NO_NL_Mort$Morbidity_RIVM_COVIDcat,
                                             levels = c("High risk", "Moderate risk", "Low risk"))
NO_NL_Mort$Morbidity_FHI_COVIDcat <- factor(NO_NL_Mort$Morbidity_FHI_COVIDcat,
                                            levels = c("High risk", "Moderate risk", "Low risk"))
caret::confusionMatrix(data = NO_NL_Mort$Morbidity_RIVM_COVIDcat, 
                       reference = NO_NL_Mort$Morbidity_FHI_COVIDcat)
Total = NO_NL_Mort %>% summarise(n=n())
NO_NL_Mort = NO_NL_Mort %>%  
  mutate(N=n()) %>%
  group_by(Morbidity_FHI_COVIDcat, Morbidity_RIVM_COVIDcat) %>% 
  summarise(n=n())
NO_NL_Mort_FHI = NO_NL_Mort  %>%  
  group_by(Morbidity_FHI_COVIDcat) %>% 
  summarise(n = sum(n), 
            Morbidity_RIVM_COVIDcat = "Total")
NO_NL_Mort_ECDC = NO_NL_Mort  %>%  
  group_by(Morbidity_RIVM_COVIDcat) %>% 
  summarise(n = sum(n), 
            Morbidity_FHI_COVIDcat = "Total")
NO_NL_Mort = bind_rows(NO_NL_Mort, NO_NL_Mort_FHI, NO_NL_Mort_ECDC)%>%
  ungroup() %>% 
  add_row(Morbidity_RIVM_COVIDcat = "Total",
          Morbidity_FHI_COVIDcat = "Total",
          n = as.numeric(Total$n)) %>% ungroup()
NO_NL_Mort = NO_NL_Mort %>%   mutate(prop = as.numeric(n/Total$n))  %>% 
  mutate(Morbidity_FHI_COVIDcat = factor(Morbidity_FHI_COVIDcat, 
                                         levels = c("High risk", "Moderate risk", 
                                                    "Low risk", 'Total')), 
         Morbidity_RIVM_COVIDcat = factor(Morbidity_RIVM_COVIDcat, 
                                          levels = c("Total", "Low risk",
                                                     "Moderate risk", "High risk"))) %>%
  ggplot(aes(x=Morbidity_FHI_COVIDcat, 
             y=Morbidity_RIVM_COVIDcat,
             fill=prop,
             label=paste0(round(prop*100, digits=1), "%"))) +  
  geom_tile() +
  scale_fill_gradient(low = "white", high = "white") +  
  geom_text(aes(label = ifelse(Morbidity_RIVM_COVIDcat == Morbidity_FHI_COVIDcat, 
                               paste0(round(prop*100, digits=1), "%"), ""))) +  # Make diagonal elements bold
  geom_text(aes(label = ifelse(Morbidity_RIVM_COVIDcat != Morbidity_FHI_COVIDcat,
                               paste0(round(prop*100, digits=1), "%"), "")),
            fontface = "bold") +  # Make diagonal elements bold
  theme_bw() + theme(legend.position="none") +
  scale_x_discrete(labels=c("High", "Moderate", "Low", "Total")) + 
  scale_y_discrete(labels=c("Total", "Low", "Moderate", "High")) +
  labs(x="Norwegian classification",
       y="Dutch\nclassification",
       title="Norway; Deceased population")+
  theme(plot.caption = element_text(hjust = 0)) +
  labs(caption = "\nDiscordance = 21.8% (95%CI 18.1-25.4%)
Concordance = 78.4% (95%CI 74.6-81.9%)")  +
  geom_hline(yintercept = 1.5, color = "black") +
  geom_vline(xintercept = 3.5, color = "black") 

# Save as figure
cowplot::plot_grid(NO_NL_Hosp, NO_NL_Mort, 
                   align = "hv", ncol=2, labels=c("A", "B")) 
ggsave("3. Output/Classifications/SFig. 4 Discordance hosp, and deceased population in Norway for No and NL classification.pdf",
       width = 24.5, height = 10, units = "cm", dpi=320, limitsize = FALSE)




### Table 2: Performance and accuracy of COVID-19 classifications for severe 
# COVID-19 for all ages, ages <65 and <60 years and sensitivity analyses. 

# Hospitalizations
Hosp = Inf_hosp_mort %>% 
  filter(!is.na(Hospitalization_start)) %>% 
  arrange(Hospitalization_start) %>% 
  distinct(id, .keep_all = T) %>% 
  select(id, Hospitalization_start)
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
         brier1 = ((predmodels$predmodel1 - predmodels$Hosp)^2),
         brier2 = ((predmodels$predmodel2 - predmodels$Hosp)^2))


cat("MSE National classification:", round(mean(brier1)*1000, digits = 6), "; SD:", round(sd(brier1)*1000, digits = 6))
cat("MSE ECDC-based classification:", round(mean(brier2)*1000, digits = 6), "; SD:", round(sd(brier2)*1000, digits = 6))

## Calculate difference with 95% CI
d <- predmodels[complete.cases(predmodels)]

diff <- (d$brier1 - d$brier2) *1000

mean_diff = mean(diff)
se_diff <- sd(diff) / sqrt(lenght(diff))
ci <- mean_diff + c(-1, 1) * 
  qt(0.975, df = length(diff) - 1) * se_diff

round(mean_diff, digits = 7); round(ci, digits = 7)

# AUC
roc_n <- pROC::roc(BaselineHosp$Hosp, predict(model1, type = "response"))
roc_eu <- pROC::roc(BaselineHosp$Hosp, predict(model2, type = "response"))
auc(roc_n)
auc(roc_eu)
roc.test(roc_n, roc_eu, method = "delong") # incl. 95% CI of difference

# sensitivity, specificity, PPV, and NPV
crosstableclass = BaselineHosp %>% 
  mutate(Morbidity_FHI_COVIDcat_HM = as.factor(ifelse(Morbidity_FHI_COVIDcat =="High risk" | Morbidity_FHI_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Morbidity_ECDC_COVIDcat_HM = as.factor(ifelse(Morbidity_ECDC_COVIDcat =="High risk" | Morbidity_ECDC_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Hosp_PN = as.factor(ifelse(Hosp==1, "Positive", "Negative")))
confusionMatrix(data = crosstableclass$Morbidity_FHI_COVIDcat_HM, reference = crosstableclass$Hosp_PN, positive = "Positive")
confusionMatrix(data = crosstableclass$Morbidity_ECDC_COVIDcat_HM, reference = crosstableclass$Hosp_PN, positive = "Positive")



# Mortality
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
  
  predmodels = predmodels %>%
  mutate(Mort = as.numeric(Mort), 
         brier1 = ((predmodels$predmodel1 - predmodels$Mort)^2),
         brier2 = ((predmodels$predmodel2 - predmodels$Mort)^2))


cat("MSE National classification:", round(mean(brier1)*1000, digits = 6), "; SD:", round(sd(brier1)*1000, digits = 6))
cat("MSE ECDC-based classification:", round(mean(brier2)*1000, digits = 6), "; SD:", round(sd(brier2)*1000, digits = 6))

## Calculate difference with 95% CI
d <- predmodels[complete.cases(predmodels)]

diff <- (d$brier1 - d$brier2) *1000

mean_diff = mean(diff)
se_diff <- sd(diff) / sqrt(lenght(diff))
ci <- mean_diff + c(-1, 1) * 
  qt(0.975, df = length(diff) - 1) * se_diff

round(mean_diff, digits = 7); round(ci, digits = 7)

# AUC
roc_n <- pROC::roc(BaselineMort$Mort, predict(model1, type = "response"))
roc_eu <- pROC::roc(BaselineMort$Mort, predict(model2, type = "response"))

auc(roc_n)
auc(roc_eu)
roc.test(roc_n, roc_eu, method = "delong") # incl. 95% CI of difference


# sensitivity, specificity, PPV, and NPV
crosstableclass = BaselineMort %>% 
  mutate(Morbidity_FHI_COVIDcat_HM = as.factor(ifelse(Morbidity_FHI_COVIDcat =="High risk" | Morbidity_FHI_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Morbidity_ECDC_COVIDcat_HM = as.factor(ifelse(Morbidity_ECDC_COVIDcat =="High risk" | Morbidity_ECDC_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Mort_PN = as.factor(ifelse(Mort==1, "Positive", "Negative")))
confusionMatrix(data = crosstableclass$Morbidity_FHI_COVIDcat_HM, reference = crosstableclass$Mort_PN, positive = "Positive")
confusionMatrix(data = crosstableclass$Morbidity_ECDC_COVIDcat_HM, reference = crosstableclass$Mort_PN, positive = "Positive")














#### Sensitivity analyses - 5 year lookback period #####

### load data
load("1. Data_Classifications/BaselineOverview2020_5YP.RData")  
load("1. Data_Classifications/Inf_hosp_mortDiseases2020_5YP.RData") 

### prep data
BaselineOverview <- BaselineOverviewDiseases  %>% 
  mutate(AgeGroup = assign_age_group(Age)) %>% 
  mutate(AgeGroup = factor(AgeGroup, levels = age_group_levels)) %>% arrange(AgeGroup) %>%
  select(id, Age, AgeGroup, Gender, contains("Morbidity"))

Inf_hosp_mort <- Inf_hosp_mort  %>% 
  mutate(AgeGroup = assign_age_group(Age)) %>% 
  mutate(AgeGroup = factor(AgeGroup, levels = age_group_levels))


# Supplementary Figure 5. Classification of the general population by risk for
# severe COVID-19 using a 5-year look-back period (sensitivity analyses).
# Population shown as absolute numbers (top) and proportions (bottom) classified
# by age and risk for severe COVID-19 due to chronic medical condition 
# categories in the A-B) national and C-D) ECDC-based classifications.

# A) Histograms Population the Netherlands by national classification stratified by age
# Here, we use data from the Netherlands, aggregated by CBS.
# The code to obtain the aggregated data can be found in Rscripts/1. The Netherlands.

data <- read.table(text = "High Moderate Low
                          2505	83132	1670795
3409	29269	1966084
7330	48503	2175535
14211	59468	2074931
22460	74701	2105508
44461	131752	2358332
61888	178600	1876555
69705	214558	1297510
33143	175703	622231", header = TRUE, stringsAsFactors = FALSE)
data$AgeGroup = c("0-9", "10-19", "20-29", "30-39", "40-49", 
                  "50-59", "60-69", "70-79", "80+")
data_long <- data %>%  gather(key = "Morbidity_GR_COVIDcat", 
                              value = "Aantal", -AgeGroup) %>%
  mutate(Morbidity_GR_COVIDcat = paste(Morbidity_GR_COVIDcat, "risk", sep=" "))%>%
  mutate(Morbidity_GR_COVIDcat = factor(Morbidity_GR_COVIDcat, 
                                        levels = c("High risk", 'Moderate risk', 
                                                   'Low risk'))) %>% 
  arrange(Morbidity_GR_COVIDcat) 

BaselineGRNL1 <- data_long %>%
  ggplot(aes(AgeGroup, fill=Morbidity_GR_COVIDcat)) +
  geom_col(aes(y=Aantal)) + 
  scale_y_continuous(breaks = seq(from = 600000, to = 3900000, by = 600000), 
                     labels = scales::comma,
                     limits=c(0,2600000),
                     expand= c(0,0)) +
  theme_bw() + 
  scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", 
        axis.title.x=element_blank(), 
        axis.text.x=element_blank(), 
        axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + 
  labs(y="\nPopulation\n",
       title = "The Netherlands, National classification")
BaselineGRNL2 <- data_long  %>% 
  ggplot(aes(AgeGroup,
             fill=Morbidity_GR_COVIDcat)) + 
  geom_col(aes(y=Aantal),
           position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) +
  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), 
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), 
                     expand= c(0.005,0)) +
  labs(y="\n", 
       fill="Risk",
       x="Age\n")

# B) Histograms Population Norway by national classification stratified by age
BaselineFHI1 <- BaselineOverview %>%  filter(!is.na(AgeGroup)) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_FHI_COVIDcat)) +
  geom_bar() + 
  scale_y_continuous(breaks = seq(from = 200000, to = 3900000, by = 200000), 
                     labels = scales::comma,
                     limits=c(0,850000),
                     expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none", 
        axis.title.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + 
  labs(y="\nPopulation\n",
       title = "Norway, National classification")
BaselineFHI2 <- BaselineOverview  %>% 
  filter(!is.na(AgeGroup)) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_FHI_COVIDcat)) +
  geom_bar(stat="count", position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) + 
  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"),
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), 
                     expand= c(0.005,0)) + 
  labs(y="\n", fill="Risk", x="Age\n")

# C) Histograms Population the Netherlands by ECDC-based classification stratified by age
# Here, we use data from the Netherlands, aggregated by CBS.
# The code to obtain the aggregated data can be found in Rscripts/1. The Netherlands.

data <- read.table(text = "High Moderate Low
                          11703	4047	1740682
9635	2853	1986274
15284	6742	2209342
25293	9613	2113704
49626	9845	2143198
124639	12383	2397523
200887	13241	1902915
253843	15690	1312240
186530	18075	626472", header = TRUE, stringsAsFactors = FALSE)
data$AgeGroup = c("0-9", "10-19", "20-29", "30-39", "40-49", 
                  "50-59", "60-69", "70-79", "80+")
data_long <- data %>% 
  gather(key = "Morbidity_ECDC_COVIDcat", value = "Aantal", -AgeGroup) %>%
  mutate(Morbidity_ECDC_COVIDcat = paste(Morbidity_ECDC_COVIDcat, "risk", sep=" "))%>%
  mutate(Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat,
                                          levels = c("High risk", 
                                                     'Moderate risk', 'Low risk'))) %>% 
  arrange(Morbidity_ECDC_COVIDcat) 
BaselineECDCNL1 <- data_long %>%  
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + 
  geom_col(aes(y=Aantal)) + 
  scale_y_continuous(breaks = seq(from = 600000, to = 3900000, by = 600000), 
                     labels = scales::comma, 
                     limits=c(0,2600000), 
                     expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none",
        axis.title.x=element_blank(),
        axis.text.x=element_blank(), 
        axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + 
  labs(y="\nPopulation\n",
       title = "The Netherlands, ECDC-based classification")
BaselineECDCNL2 <- data_long  %>%  
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) +
  geom_col(aes(y=Aantal),position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"), 
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), 
                     expand= c(0.005,0)) + 
  labs(y="\n",
       fill="Risk",
       x="Age\n")

# D) Histograms Population Norway by ECDC-based classification stratified by age
BaselineECDC1 <- BaselineOverview %>% 
  filter(!is.na(AgeGroup)) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + 
  geom_bar() + 
  scale_y_continuous(breaks = seq(from = 200000, to = 3900000, by = 200000),
                     labels = scales::comma, 
                     limits=c(0,850000), 
                     expand= c(0,0)) +
  theme_bw() + scale_fill_manual(values=group.colors) +  
  theme(legend.position="none",
        axis.title.x=element_blank(), 
        axis.text.x=element_blank(), 
        axis.ticks.x=element_blank(),
        plot.margin = unit(c(0.3, 0.2, 0, 0.2), "cm")) + 
  labs(y="\nPopulation", 
       title = "Norway, ECDC-based classification")
BaselineECDC2 <- BaselineOverview %>%  
  filter(!is.na(AgeGroup)) %>% 
  ggplot(aes(AgeGroup, fill=Morbidity_ECDC_COVIDcat)) + 
  geom_bar(stat="count", position = "fill")  +
  guides(fill=guide_legend(nrow=3))+ 
  theme_bw() + scale_fill_manual(values=group.colors, 
                                 labels=c('High', 'Moderate', 'Low')) +  
  theme(plot.margin = unit(c(0, 0.2, 0.2, 0.2), "cm"),
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))  + 
  scale_y_continuous(labels = function(x) paste0(x*100, "%"), 
                     expand= c(0.005,0)) + labs(y="\n", fill="Risk", x="Age\n") + 
  guides(fill = guide_legend(nrow = 1, byrow = TRUE))

BARPLOTS  = cowplot::plot_grid(BaselineGRNL1 + theme(axis.text.x = element_blank(),
                                                     axis.ticks.x = element_blank(),
                                                     axis.title.x = element_blank()), 
                               BaselineFHI1 + theme(axis.text.x = element_blank(),
                                                    axis.ticks.x = element_blank(),
                                                    axis.title.x = element_blank()), 
                               BaselineGRNL2 + theme(legend.position="none"), 
                               BaselineFHI2 + theme(legend.position="none"), 
                               BaselineECDCNL1 + theme(axis.text.x = element_blank(),
                                                       axis.ticks.x = element_blank()),
                               BaselineECDC1 + theme(axis.text.x = element_blank(),
                                                     axis.ticks.x = element_blank()),
                               BaselineECDCNL2 + theme(legend.position="none"), 
                               BaselineECDC2 + theme(legend.position="none"),
                               align = "v", ncol=2,rel_heights = c(1,1.3, 1,1.3),
                               labels=c("A", "B", "", "", "C", "D", "", "")) 
legend <- cowplot::get_legend(BaselineGRNL1 + theme(legend.position="bottom",
                                                    legend.title = element_text(size = 14), 
                                                    legend.text = element_text(size = 14))+ 
                                scale_fill_manual(values=group.colors, 
                                                  labels=c('High', 'Moderate', 'Low'))  +
                                labs(fill="Risk due to chronic medical conditions"))
cowplot::plot_grid(legend, BARPLOTS, ncol=1, nrow = 2, rel_heights = c(0.045, 1))    
ggsave("3. Output/Classifications/SFig 5. Barplots baseline by age and national and ECDC classification for NL and Norway_sens.pdf", 
       width = 24.5, height = 20, units = "cm", dpi=320, limitsize = FALSE)



# Supplementary Figure 6. Discordance in assigning risk status to individuals
# between the ECDC-based and national classifications in the A-B) general 
# population, C-D) hospitalized population, and E-F) deceased population using 
# a 5-year look-back period (sensitivity analyses). The discordance between the 
# ECDC-based and each national classification was calculated as the proportion of 
# the general populations with a different risk status (off-diagonal elements). 
# Concordance is the proportion of the population classified into the same risk 
# group (diagonal elements). Since every individual belongs to one of the risk 
# groups, the elements of the matrix plots add up to 100%. 

# A) Discordance Population the Netherlands
# Here, we use data from the Netherlands, aggregated by CBS.
# The code to obtain the aggregated data can be found in Rscripts/1. The Netherlands.

data <- read.table(text = "RIVM ECDC n
                         hoog	hoog	240059
hoog	medium	2555
hoog	laag	16498
medium	hoog	577356
medium	medium	85739
medium	laag	332591
laag	hoog	60025\
laag	medium	4195
laag	laag	16083261", header = TRUE, stringsAsFactors = FALSE)
long_format <- data.frame(ECDC = rep(data$ECDC, data$n), RIVM = rep(data$RIVM, data$n))
long_format$ECDC <- factor(long_format$ECDC, levels = c("hoog", "medium", "laag"))
long_format$RIVM <- factor(long_format$RIVM, levels = c("hoog", "medium", "laag"))
summary = caret::confusionMatrix(data = long_format$ECDC, reference = long_format$RIVM)
round((summary$overall*100)-100, digits=1)

# B) Discordance Population Norway
NO_EU_Baseline=BaselineOverview 
NO_EU_Baseline  %>% group_by(Morbidity_FHI_COVIDcat,Morbidity_ECDC_COVIDcat) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0), 
            prop = round(n()/nrow(NO_EU_Baseline)*100, digits=3))  %>%
  flextable::flextable() 
NO_EU_Baseline$Morbidity_ECDC_COVIDcat <- factor(NO_EU_Baseline$Morbidity_ECDC_COVIDcat, 
                                                 levels = c("High risk", "Moderate risk", "Low risk"))
NO_EU_Baseline$Morbidity_FHI_COVIDcat <- factor(NO_EU_Baseline$Morbidity_FHI_COVIDcat, 
                                                levels = c("High risk", "Moderate risk", "Low risk"))
summary = caret::confusionMatrix(data = NO_EU_Baseline$Morbidity_ECDC_COVIDcat,
                                 reference = NO_EU_Baseline$Morbidity_FHI_COVIDcat)
round((summary$overall*100)-100, digits=1)

# C) Discordance Hosp Population the Netherlands
# Here, we use data from the Netherlands, aggregated by CBS.
# The code to obtain the aggregated data can be found in Rscripts/1. The Netherlands.

data <- read.table(text = "RIVM ECDC n
hoog	hoog	3797
hoog	medium	48
hoog	laag	34
medium	hoog	7415
medium	medium	610
medium	laag	1001
laag	hoog	283
laag	medium	31
laag	laag	25844", header = TRUE, stringsAsFactors = FALSE)
long_format <- data.frame(ECDC = rep(data$ECDC, data$n), RIVM = rep(data$RIVM, data$n))
long_format$ECDC <- factor(long_format$ECDC, levels = c("hoog", "medium", "laag"))
long_format$RIVM <- factor(long_format$RIVM, levels = c("hoog", "medium", "laag"))
summary = caret::confusionMatrix(data = long_format$ECDC, reference = long_format$RIVM)
round((summary$overall*100)-100, digits=1)

# D) Discordance Hosp Population Norway
NO_EU_Hosp= Inf_hosp_mort %>% 
  filter(!(is.na(AgeGroup) |
             is.na(Morbidity_FHI_COVIDcat) |
             is.na(Hospitalization_start)))  
NO_EU_Hosp  %>% group_by(Morbidity_FHI_COVIDcat,Morbidity_ECDC_COVIDcat) %>%  
  summarise(n=formatC(n(), format = "f", digits = 0),
            prop = round(n()/nrow(NO_EU_Hosp)*100, digits=3))  %>% 
  flextable::flextable() 
NO_EU_Hosp$Morbidity_ECDC_COVIDcat <- factor(NO_EU_Hosp$Morbidity_ECDC_COVIDcat, 
                                             levels = c("High risk", 
                                                        "Moderate risk", "Low risk"))
NO_EU_Hosp$Morbidity_FHI_COVIDcat <- factor(NO_EU_Hosp$Morbidity_FHI_COVIDcat, 
                                            levels = c("High risk", "
                                                       Moderate risk", "Low risk"))
summary = caret::confusionMatrix(data = NO_EU_Hosp$Morbidity_ECDC_COVIDcat,
                                 reference = NO_EU_Hosp$Morbidity_FHI_COVIDcat)
round((summary$overall*100)-100, digits=1)

# E) Discordance Mort Population the Netherlands
# Here, we use data from the Netherlands, aggregated by CBS.
# The code to obtain the aggregated data can be found in Rscripts/1. The Netherlands.

data <- read.table(text = "RIVM ECDC n
hoog	hoog	1022
hoog	medium	5.3
hoog	laag	5.3
medium	hoog	1959
medium	medium	145
medium	laag	142
laag	hoog	49
laag	medium	5.3
laag	laag	3934", header = TRUE, stringsAsFactors = FALSE)
long_format <- data.frame(ECDC = rep(data$ECDC, data$n), RIVM = rep(data$RIVM, data$n))
long_format$ECDC <- factor(long_format$ECDC, levels = c("hoog", "medium", "laag"))
long_format$RIVM <- factor(long_format$RIVM, levels = c("hoog", "medium", "laag"))
summary = caret::confusionMatrix(data = long_format$ECDC, reference = long_format$RIVM)
round((summary$overall*100)-100, digits=1)

# F) Discordance Mort Population Norway
NO_EU_Mort= Inf_hosp_mort %>% filter(!(is.na(AgeGroup) |
                                         is.na(Morbidity_FHI_COVIDcat) |
                                         is.na(Mortality_Date)))  
NO_EU_Mort  %>% group_by(Morbidity_FHI_COVIDcat,Morbidity_ECDC_COVIDcat) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0), 
            prop = round(n()/nrow(NO_EU_Mort)*100, digits=3))  %>% 
  flextable::flextable() 
NO_EU_Mort$Morbidity_ECDC_COVIDcat <- factor(NO_EU_Mort$Morbidity_ECDC_COVIDcat,
                                             levels = c("High risk", 
                                                        "Moderate risk", "Low risk"))
NO_EU_Mort$Morbidity_FHI_COVIDcat <- factor(NO_EU_Mort$Morbidity_FHI_COVIDcat, 
                                            levels = c("High risk",
                                                       "Moderate risk", "Low risk"))
summary = caret::confusionMatrix(data = NO_EU_Mort$Morbidity_ECDC_COVIDcat, 
                                 reference = NO_EU_Mort$Morbidity_FHI_COVIDcat)
round((summary$overall*100)-100, digits=1)


#### Fig 4. Upset plots discordant general population ####
popsize = BaselineOverview  %>% 
  filter(Morbidity_FHI_COVIDcat != Morbidity_ECDC_COVIDcat) %>% 
  summarise(n=n())
upset_data = BaselineOverviewDiseases %>% 
  filter(Morbidity_FHI_COVIDcat != Morbidity_ECDC_COVIDcat) %>%
  select(contains(c("id", "Morbidity_"))) %>% select(-contains("cat")) 
upset_data = upset_data %>%  pivot_longer(-id) %>% filter(value==1) %>%
  filter(grepl("FHI", name)) %>% 
  disease_names()%>% 
  mutate(name = pad_right(name))  ;gc()
upset_data %>% group_by(name) %>%
  summarise(n=formatC(n(), format = "f", digits = 0),
            prop = round(n()/nrow(upset_data)*100, digits=3)) %>% 
  arrange(desc(prop))  %>%
  flextable::flextable()
upset_data = upset_data %>%
  pivot_wider(names_from = name, values_from = value, 
              values_fill = 0, values_fn = sum) %>%  
  select(-id); gc()
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F, order.by = "freq",set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10, mb.ratio = c(0.3, 0.7),
              text.scale = c(1,1,1,1,1,0.85),
              set_size.scale_max = 500000)  
plot +  grid.text(label = "Norway, National classification", 
                  x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_FHI = grid.grab()

upset_data = BaselineOverviewDiseases %>% 
  filter(Morbidity_FHI_COVIDcat != Morbidity_ECDC_COVIDcat) %>%
  select(contains(c("id", "Morbidity_"))) %>% 
  select(-contains("cat"))%>% 
  pivot_longer(-id) %>%
  filter(value==1)
upset_data = upset_data %>% 
  filter(grepl("ECDC", name)) %>% 
  disease_names() %>% 
  mutate(name = pad_right(name))  ;gc()
upset_data %>% group_by(name) %>% 
  summarise(n=formatC(n(), format = "f", digits = 0), 
            prop = round(n()/nrow(upset_data)*100, digits=3)) %>%
  arrange(desc(prop))  %>% 
  flextable::flextable()
upset_data = upset_data %>% 
  pivot_wider(names_from = name, values_from = value, 
              values_fill = 0, values_fn = sum) %>% 
  select(-id); gc()
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data), 
              keep.order = F, order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10, mb.ratio = c(0.3, 0.7),
              text.scale = c(1,1,1,1,1,0.85),
              set_size.scale_max = 500000)  
plot +  grid.text(label = "Norway, ECDC-based classification",
                  x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNO_ECDC = grid.grab()

UPSETNO = cowplot::plot_grid(UpsetNO_FHI, UpsetNO_ECDC,
                             ncol=1, align = "v", labels=c("B", "D"))
ggsave("3. Output/Classifications/SFig 6. Upsetplots Discordant_sens.pdf",
       UPSETNO, width = 18, height = 20, units = "cm", dpi=320, limitsize = FALSE)



### Table 2: Performance and accuracy of COVID-19 classifications for severe 
# COVID-19 for all ages, ages <65 and <60 years and sensitivity analyses. 
# Row with sensitivity results

# Hospitalizations
Hosp = Inf_hosp_mort %>% 
  filter(!is.na(Hospitalization_start)) %>% 
  arrange(Hospitalization_start) %>% 
  distinct(id, .keep_all = T) %>% 
  select(id, Hospitalization_start)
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
         brier1 = ((predmodels$predmodel1 - predmodels$Hosp)^2),
         brier2 = ((predmodels$predmodel2 - predmodels$Hosp)^2))


cat("MSE National classification:", round(mean(brier1)*1000, digits = 6), "; SD:", round(sd(brier1)*1000, digits = 6))
cat("MSE ECDC-based classification:", round(mean(brier2)*1000, digits = 6), "; SD:", round(sd(brier2)*1000, digits = 6))

## Calculate difference with 95% CI
d <- predmodels[complete.cases(predmodels)]

diff <- (d$brier1 - d$brier2) *1000

mean_diff = mean(diff)
se_diff <- sd(diff) / sqrt(lenght(diff))
ci <- mean_diff + c(-1, 1) * 
  qt(0.975, df = length(diff) - 1) * se_diff

round(mean_diff, digits = 7); round(ci, digits = 7)

# AUC
roc_n <- pROC::roc(BaselineHosp$Hosp, predict(model1, type = "response"))
roc_eu <- pROC::roc(BaselineHosp$Hosp, predict(model2, type = "response"))
auc(roc_n)
auc(roc_eu)
roc.test(roc_n, roc_eu, method = "delong") # incl. 95% CI of difference

# sensitivity, specificity, PPV, and NPV
crosstableclass = BaselineHosp %>% 
  mutate(Morbidity_FHI_COVIDcat_HM = as.factor(ifelse(Morbidity_FHI_COVIDcat =="High risk" | Morbidity_FHI_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Morbidity_ECDC_COVIDcat_HM = as.factor(ifelse(Morbidity_ECDC_COVIDcat =="High risk" | Morbidity_ECDC_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Hosp_PN = as.factor(ifelse(Hosp==1, "Positive", "Negative")))
confusionMatrix(data = crosstableclass$Morbidity_FHI_COVIDcat_HM, reference = crosstableclass$Hosp_PN, positive = "Positive")
confusionMatrix(data = crosstableclass$Morbidity_ECDC_COVIDcat_HM, reference = crosstableclass$Hosp_PN, positive = "Positive")



# Mortality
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
  
  predmodels = predmodels %>%
  mutate(Mort = as.numeric(Mort), 
         brier1 = ((predmodels$predmodel1 - predmodels$Mort)^2),
         brier2 = ((predmodels$predmodel2 - predmodels$Mort)^2))


cat("MSE National classification:", round(mean(brier1)*1000, digits = 6), "; SD:", round(sd(brier1)*1000, digits = 6))
cat("MSE ECDC-based classification:", round(mean(brier2)*1000, digits = 6), "; SD:", round(sd(brier2)*1000, digits = 6))

## Calculate difference with 95% CI
d <- predmodels[complete.cases(predmodels)]

diff <- (d$brier1 - d$brier2) *1000

mean_diff = mean(diff)
se_diff <- sd(diff) / sqrt(lenght(diff))
ci <- mean_diff + c(-1, 1) * 
  qt(0.975, df = length(diff) - 1) * se_diff

round(mean_diff, digits = 7); round(ci, digits = 7)

# AUC
roc_n <- pROC::roc(BaselineMort$Mort, predict(model1, type = "response"))
roc_eu <- pROC::roc(BaselineMort$Mort, predict(model2, type = "response"))

auc(roc_n)
auc(roc_eu)
roc.test(roc_n, roc_eu, method = "delong") # incl. 95% CI of difference


# sensitivity, specificity, PPV, and NPV
crosstableclass = BaselineMort %>% 
  mutate(Morbidity_FHI_COVIDcat_HM = as.factor(ifelse(Morbidity_FHI_COVIDcat =="High risk" | Morbidity_FHI_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Morbidity_ECDC_COVIDcat_HM = as.factor(ifelse(Morbidity_ECDC_COVIDcat =="High risk" | Morbidity_ECDC_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Mort_PN = as.factor(ifelse(Mort==1, "Positive", "Negative")))
confusionMatrix(data = crosstableclass$Morbidity_FHI_COVIDcat_HM, reference = crosstableclass$Mort_PN, positive = "Positive")
confusionMatrix(data = crosstableclass$Morbidity_ECDC_COVIDcat_HM, reference = crosstableclass$Mort_PN, positive = "Positive")




### STable: Compare performance and accuracy of Dutch vs Norwegian COVID-19 
# classifications for severe COVID-19 for all ages.


### 1. load data
load("1. Data_Classifications/BaselineOverview2020.RData")  
load("1. Data_Classifications/Inf_hosp_mortDiseases2020.RData") 


### 2. prep data
age_group_levels <- c("0-9", "10-19", "20-29", "30-39", "40-49",
                      "50-59", "60-69", "70-79", "80+")
age_groups <- c(-1, 10, 20,30,40,50,60,70,80, Inf)
assign_age_group <- function(age) {
  group_labels <- c("0-9", "10-19", "20-29", "30-39", "40-49", 
                    "50-59", "60-69", "70-79", "80+")
  group <- findInterval(age, age_groups);  group_labels[group]}
desired_order_Risk <- c("LR", "MR", "HR")

BaselineOverview <- BaselineOverviewDiseases  %>% 
  mutate(AgeGroup = assign_age_group(Age)) %>% 
  mutate(AgeGroup = factor(AgeGroup, levels = age_group_levels)) %>% 
  arrange(AgeGroup) %>%
  select(id, Age, AgeGroup, Gender, contains("Morbidity"))

Inf_hosp_mort <- Inf_hosp_mort  %>% 
  mutate(AgeGroup = assign_age_group(Age)) %>% 
  mutate(AgeGroup = factor(AgeGroup, levels = age_group_levels))

# Hospitalizations
Hosp = Inf_hosp_mort %>% 
  filter(!is.na(Hospitalization_start)) %>% 
  arrange(Hospitalization_start) %>% 
  distinct(id, .keep_all = T) %>% 
  select(id, Hospitalization_start)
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
         brier1 = ((predmodels$predmodel1 - predmodels$Hosp)^2),
         brier2 = ((predmodels$predmodel2 - predmodels$Hosp)^2))


cat("MSE National classification:", round(mean(predmodels$brier1)*1000, digits = 6), 
    "; SD:", round(sd(predmodels$brier1)*1000, digits = 6))
cat("MSE ECDC-based classification:", round(mean(predmodels$brier2)*1000, digits = 6),
    "; SD:", round(sd(predmodels$brier2)*1000, digits = 6))

## Calculate difference with 95% CI
diff <- (predmodels$brier1 - predmodels$brier2) *1000

mean_diff = mean(diff)
se_diff <- sd(diff) / sqrt(lenght(diff))
ci <- mean_diff + c(-1, 1) * 
  qt(0.975, df = length(diff) - 1) * se_diff

round(mean_diff, digits = 7); round(ci, digits = 7)

# AUC
roc_n <- pROC::roc(BaselineHosp$Hosp, predict(model1, type = "response"))
roc_eu <- pROC::roc(BaselineHosp$Hosp, predict(model2, type = "response"))
auc(roc_n)
auc(roc_eu)
roc.test(roc_n, roc_eu, method = "delong") # incl. 95% CI of difference

# sensitivity, specificity, PPV, and NPV
crosstableclass = BaselineHosp %>% 
  mutate(Morbidity_FHI_COVIDcat_HM = as.factor(ifelse(Morbidity_FHI_COVIDcat =="High risk" | Morbidity_FHI_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Morbidity_ECDC_COVIDcat_HM = as.factor(ifelse(Morbidity_ECDC_COVIDcat =="High risk" | Morbidity_ECDC_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Hosp_PN = as.factor(ifelse(Hosp==1, "Positive", "Negative")))
confusionMatrix(data = crosstableclass$Morbidity_FHI_COVIDcat_HM, reference = crosstableclass$Hosp_PN, positive = "Positive")
confusionMatrix(data = crosstableclass$Morbidity_ECDC_COVIDcat_HM, reference = crosstableclass$Hosp_PN, positive = "Positive")



# Mortality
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
         brier1 = ((predmodels$predmodel1 - predmodels$Mort)^2),
         brier2 = ((predmodels$predmodel2 - predmodels$Mort)^2))


cat("MSE National classification:", round(mean(brier1)*1000, digits = 6), "; SD:", round(sd(brier1)*1000, digits = 6))
cat("MSE ECDC-based classification:", round(mean(brier2)*1000, digits = 6), "; SD:", round(sd(brier2)*1000, digits = 6))

## Calculate difference with 95% CI
d <- predmodels[complete.cases(predmodels)]

diff <- (d$brier1 - d$brier2) *1000

mean_diff = mean(diff)
se_diff <- sd(diff) / sqrt(lenght(diff))
ci <- mean_diff + c(-1, 1) * 
  qt(0.975, df = length(diff) - 1) * se_diff

round(mean_diff, digits = 7); round(ci, digits = 7)

# AUC
roc_n <- pROC::roc(BaselineMort$Mort, predict(model1, type = "response"))
roc_eu <- pROC::roc(BaselineMort$Mort, predict(model2, type = "response"))

auc(roc_n)
auc(roc_eu)
roc.test(roc_n, roc_eu, method = "delong") # incl. 95% CI of difference


# sensitivity, specificity, PPV, and NPV
crosstableclass = BaselineMort %>% 
  mutate(Morbidity_FHI_COVIDcat_HM = as.factor(ifelse(Morbidity_FHI_COVIDcat =="High risk" | Morbidity_FHI_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Morbidity_ECDC_COVIDcat_HM = as.factor(ifelse(Morbidity_ECDC_COVIDcat =="High risk" | Morbidity_ECDC_COVIDcat=="Moderate risk", "Positive", "Negative")),
         Mort_PN = as.factor(ifelse(Mort==1, "Positive", "Negative")))
confusionMatrix(data = crosstableclass$Morbidity_FHI_COVIDcat_HM, reference = crosstableclass$Mort_PN, positive = "Positive")
confusionMatrix(data = crosstableclass$Morbidity_ECDC_COVIDcat_HM, reference = crosstableclass$Mort_PN, positive = "Positive")



########  END  ########