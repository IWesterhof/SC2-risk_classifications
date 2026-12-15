###############################################################################
# Manuscript:  Medical risk classification for severe COVID-19 based on chronic 
#           medical conditions: comparative analysis of classifications, 
#           by I. Westerhof et al.
# Code:     Results all inhabitants
# Author:   A.R. de Boer and I. Westerhof 
# R-version: 4.2.3
###############################################################################

# 1. Load packages
library(data.table)
library(ggplot2)
library(openxlsx)
library(tidyverse)
library(grid)

# 2. Load data cohort 
risk2020 <- fread("H:/9520/Data/RiskGroups2020MED.csv")
setkey(risk2020, RINPERSOON)

# 3. Create output for Table/Figure with number of individuals stratified for risk category and age category 
## Number of unique individuals in dataset.
Totalpop <- length(unique(risk2020$RINPERSOON)) 

# Second, create age categories.
breaks <- c(0,10,20,30,40,50,60,70,80,Inf)
risk2020[, agecat2 := cut(age, breaks=breaks, right = F)]

## Information about mean/sd and median/IQR age in population.
Age_info_mean <- mean(risk2020$age)
Age_info_sd <- sd(risk2020$age)
Age_info_median <- median(risk2020$age)
Age_info_iqr1 <- quantile(risk2020$age, 1/4)
Age_info_iqr3 <- quantile(risk2020$age, 3/4)

### Overview comorbidities
overviewdat = risk2020 %>% select(contains(c("ECDC_", "NLHoog_", "NLMed_"))) %>% 
  filter(!is.na(ECDC_cvd )) %>% 
  pivot_longer(cols = ECDC_cvd :NLMed_coch, 
               names_to = "Comorbidity",
               values_to = "value") %>% 
  filter(value==1) %>% 
  group_by(Comorbidity) %>% 
  summarise(n = n(), prop = paste0(round(n/Totalpop*100, digits = 2), "%")) 

info_ECDC = risk2020 %>% select(contains(c("ECDC_"))) %>%   filter(!is.na(ECDC_cvd )) 
info_ECDC$sum = rowSums(info_ECDC)
ECDC_info_mean <- round(mean(info_ECDC$sum), digits = 2)
ECDC_info_sd <- round(sd(info_ECDC$sum), digits = 1)
ECDC_info_median <- median(info_ECDC$sum)
ECDC_info_iqr1 <- quantile(info_ECDC$sum, 1/4)
ECDC_info_iqr3 <- quantile(info_ECDC$sum, 3/4)

info_NL = risk2020 %>% select(contains(c("NLHoog_", "NLMed_"))) %>%   filter(!is.na(NLHoog_aanaf)) 
info_NL$sum = rowSums(info_NL)
NL_info_mean <- round(mean(info_NL$sum), digits = 2)
NL_info_sd <- round(sd(info_NL$sum), digits = 1)
NL_info_median <- median(info_NL$sum)
NL_info_iqr1 <- quantile(info_NL$sum, 1/4)
NL_info_iqr3 <- quantile(info_NL$sum, 3/4)


#################################
### Save output in excel file ###
#################################
# Add worksheet (=tabblad)
addWorksheet(wb = wb, sheetName = "PopulationStrat_bycomorbidity")
# Write commentary about the output.
text <- "Stratification population for COVID-19 risk by comorbidity based on chronic conditions"
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = "Total n population = ", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = Totalpop, startCol = 2, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = "Mean ECDC", startCol = 3, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = ECDC_info_mean, startCol = 4, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = "Standard Deviation ECDC", startCol = 5, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = ECDC_info_sd, startCol = 6, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = "Median ECDC", startCol = 7, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = ECDC_info_median, startCol = 8, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = "IQR1 ECDC", startCol = 9, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = ECDC_info_iqr1, startCol = 10, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = "IQR3 ECDC", startCol = 11, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = ECDC_info_iqr3, startCol = 12, startRow = 2)

writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = "Mean NL", startCol = 3, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = NL_info_mean, startCol = 4, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = "Standard Deviation NL", startCol = 5, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = NL_info_sd, startCol = 6, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = "Median NL", startCol = 7, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = NL_info_median, startCol = 8, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = "IQR1 NL", startCol = 9, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = NL_info_iqr1, startCol = 10, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = "IQR3 NL", startCol = 11, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = NL_info_iqr3, startCol = 12, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrat_bycomorbidity", x = overviewdat, startCol = 1, startRow = 5, colNames = T)# Save the workbook.



#### ----------- Figures ####
### Disease names
disease_names <- function(dataset, mutation) {dataset} %>% 
  mutate(name = ifelse(name=="NLHoog_neur", "Neurological disorder (HR)", 
                       ifelse(name=="NLHoog_hemmal" | name=="NLHoog_kank", "Cancer (HR)", 
                              ifelse(name=="NLHoog_sikkel", "Sickle cell disease (HR)", 
                                     ifelse(name=="NLHoog_dial", "Kidney disease (HR)", 
                                            ifelse(name=="NLHoog_trans", "Organ transplant (HR)", 
                                                   ifelse(name=="NLHoog_aanaf", "Immunodeficiency (HR)", 
                                                          ifelse(name=="NLHoog_down", "Down syndrome (HR)", 
                                                                 ifelse(name=="NLMed_obes" | name=="NLHoog_obes", "Overweight and obesity (HR)", 
                                                                        ifelse(name=="NLMed_cvd", "Cardiovascular disease (MR)", 
                                                                               ifelse(name=="NLMed_DM", "Diabetes mellitus (MR)", 
                                                                                      ifelse(name=="NLMed_HIV", "HIV (MR)", 
                                                                                             ifelse(name=="NLMed_verwee", "Reduced infection resistance (MR)", 
                                                                                                    ifelse(name=="NLMed_nier", "Kindey disease (MR)", 
                                                                                                           ifelse(name=="NLMed_lucht", "Lung Disease (MR)", 
                                                                                                                  ifelse(name=="NLMed_neur", "Neurological/-muscular disorder (MR)", 
                                                                                                                         ifelse(name=="NLMed_demen", "Dementia (MR)", 
                                                                                                                                ifelse(name=="NLMed_coch", "Cochlear implants (MR)", 
                                                                                                                                       ifelse(name=="ECDC_cvd " | name=="ECDC_lung", "Lung disease (HR)", 
                                                                                                                                              ifelse(name=="ECDC_immu", "Immunodeficiency (HR)", 
                                                                                                                                                     ifelse(name=="ECDC_anaemia", "Anaemia (MR)", 
                                                                                                                                                            ifelse(name=="ECDC_kank", "Cancer (HR)", 
                                                                                                                                                                   ifelse(name=="ECDC_DM", "Diabetes mellitus  (HR)", 
                                                                                                                                                                          ifelse(name=="ECDC_cvd", "  Cardiovascular disease (HR)  ", 
                                                                                                                                                                                 ifelse(name=="ECDC_hyp", "Hypertension (HR)", 
                                                                                                                                                                                        ifelse(name=="ECDC_obe", "Overweight and obesity (HR)", 
                                                                                                                                                                                               ifelse(name=="ECDC_asplenia", "Asplenia (MR)", 
                                                                                                                                                                                                      ifelse(name=="ECDC_liver", "Liver disease (MR)", 
                                                                                                                                                                                                             ifelse(name=="ECDC_dem", "Dementia (MR)", 
                                                                                                                                                                                                                    ifelse(name=="ECDC_neur", "Neurological disorder (MR)", 
                                                                                                                                                                                                                           ifelse(name=="ECDC_ren", "Renal disease (MR)", 
                                                                                                                                                                                                                                  ifelse(name=="ECDC_reu", "Rheumatologic disease (MR)", 
                                                                                                                                                                                                                                         ifelse(name=="ECDC_cva", "Neurological disorder (MR)", 
                                                                                                                                                                                                                                                ifelse(name=="ECDC_tbc", "Tuberculosis (MR)", name))))))))))))))))))))))))))))))))))




TARGET_LEN = 40 # to align disease names in Upset plot we need longest disease 
                # name #nchar("Neurological/-muscular disorder (MR)")
pad_right <- function(x, width = TARGET_LEN) {
  sprintf(paste0("%-", width, "s"), x)
}

#### Fig 1. Upset plots general population ####
# Figure 1. UpSet figure with chronic conditions in the general population. 
# A-B) National and C-D) ECDC-based medical risk classification for severe 
# COVID-19. The left bars show the number and proportion of each chronic medical 
# condition category in the population. Orange bars indicate the high-risk 
# chronic conditions according to the classification, while blue bars indicate
# moderate-risk chronic conditions. The dots represent the presence of one or 
# more chronic medical condition combinations in an individual, with the upper 
# bars showing the 10 most common combinations.
# Note; Panels containing data from The Netherlands are generated below. Panels
# showing data from Norway are generated in the Norwegian environment. Panels
# are afterwards combined using Adobe Acrobat.

library(UpSetR); library(grid)

### NL
upset_data = risk2020  %>% filter(!NLriskgroup=="laag") %>%
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, 
         contains(c("NLHoog_", "NLMed_")))  %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), 
               names_to="name", values_to = "value") %>% 
  filter(value==1)%>%   select(-ECDCriskgroup, -NLriskgroup) %>%
  disease_names() %>%   distinct() %>% 
  mutate(name = pad_right(name)) %>% group_by(RINPERSOON) %>%   
  pivot_wider(names_from = name, values_from = value, 
              values_fill = list(value=0)) %>% 
  ungroup() %>%  select(-RINPERSOON) 
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data),
              keep.order=F, order.by = "freq", set_size.show = T, 
              mainbar.y.label = "Combinations of\nchronic conditions",
              sets.x.label = "",
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10, mb.ratio = c(0.3, 0.7),
              text.scale = c(1,1,1,1,1,0.85),
              set_size.scale_max = 150000)  
plot + grid.text(label = "The Netherlands, National classification",
                 x = 0.06, y = .965, 
                 just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNL_NL = grid.grab()

### ECDC
upset_data = risk2020  %>% filter(!ECDCriskgroup=="laag") %>%
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("ECDC_")))  %>% 
  mutate(ECDC_neur = ifelse(ECDC_cva==1, 1, ECDC_neur)) %>% 
  select(-ECDC_cva ) %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), 
               names_to="name", values_to = "value") %>% 
  filter(value==1)%>%   select(-ECDCriskgroup, -NLriskgroup) %>%
  disease_names() %>%   distinct() %>% 
  filter(!name== "Asplenia (MR)") %>% # n <10
  mutate(name = pad_right(name)) %>%
  group_by(RINPERSOON) %>%   
  pivot_wider(names_from = name,
              values_from = value, values_fill = list(value=0)) %>% 
  ungroup() %>%  select(-RINPERSOON) 
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data),
              keep.order=F, order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", 
              sets.x.label = "",
         #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10, mb.ratio = c(0.3, 0.7),
             set_size.scale_max = 150000) 
plot + grid.text(label = "The Netherlands, ECDC-based classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNL_EU = grid.grab()

UPSETNL = cowplot::plot_grid(UpsetNL_NL, UpsetNL_EU, ncol=1, align = 'v', labels=c("A", "C")); UPSETNL
#ggsave("H:/9520/Results/Fig 1. General population.pdf", UPSETNL, width = 18, height = 20, units = "cm", dpi = 320, limitsize = FALSE)

### Save related numbers in excel file 
Populationsize = risk2020  %>% summarise(n())
ECDC_overview = risk2020  %>% filter(!ECDCriskgroup=="laag") %>%
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("ECDC_")))  %>% 
  mutate(ECDC_neur = ifelse(ECDC_cva==1, 1, ECDC_neur)) %>% select(-ECDC_cva) %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), names_to="name", values_to = "value") %>% 
  filter(value==1)%>%   select(-ECDCriskgroup, -NLriskgroup) %>%  disease_names()  %>% 
  group_by(name) %>% summarise(n=n(), Prop =  as.numeric(n()/Populationsize*100)) %>% as.data.frame()
NL_overview = risk2020  %>% filter(!NLriskgroup=="laag") %>%
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("NLHoog_", "NLMed_")))  %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), names_to="name", values_to = "value") %>% 
  filter(value==1)%>%   select(-ECDCriskgroup, -NLriskgroup) %>%
  disease_names() %>% distinct() %>% 
  filter(!(grepl("NLMed_beentrans|NLHoog_med|NLMed_med", name))) %>% 
  group_by(name) %>% summarise(n=n(), Prop =  as.numeric(n()/Populationsize*100)) %>% as.data.frame()


# Add worksheet (=tabblad)
addWorksheet(wb = wb, sheetName = "Fig1. General population UpSet")
# Write commentary about the output.
text <- "Overview of chronic conditions in population with discordance between Dutch and ECDC-based classification"
writeData(wb = wb, sheet = "Fig1. General population UpSet", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Fig1. General population UpSet", x = "Total n population = ", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "Fig1. General population UpSet", x = Populationsize$`n()`, startCol = 2, startRow = 2)
writeData(wb = wb, sheet = "Fig1. General population UpSet", x = "Dutch risk classification", startCol = 1, startRow = 4)
writeData(wb = wb, sheet = "Fig1. General population UpSet", x = NL_overview, startCol = 1, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "Fig1. General population UpSet", x = "ECDC risk classification", startCol = 1, startRow = 24)
writeData(wb = wb, sheet = "Fig1. General population UpSet", x = ECDC_overview, startCol = 1, startRow = 25, colNames = T)# Save the workbook.




#### Fig 2 and figure 3. Histogram general population ####
# Figure 2. Classification of the general population by risk for severe COVID-19.
# Population shown as absolute numbers (top) and proportions (bottom) classified 
# by age and risk for severe COVID-19 due to chronic medical condition categories 
# in the A-B) national and C-D) ECDC-based classifications. 

# Figure 3. Discordance in assigning risk status to individuals between the 
# ECDC-based and national classifications in the A-B) general population, C-D) 
# hospitalized population, and E-F) deceased population. The discordance between 
# the ECDC-based and each national classification was calculated as the proportion 
# of the general populations with a different risk status (off-diagonal 
# elements). Concordance is the proportion of the population classified into the 
# same risk group (diagonal elements). Since every individual belongs to one of 
# the risk groups, the elements of the matrix plots add up to 100%. 

# Make agecat a factor and order the levels.
risk2020[, fac_agecat := factor(agecat2, levels = c("[0,10)", "[10,20)", "[20,30)", "[30,40)", "[40,50)", "[50,60)", "[60,70)", "[70,80)", "[80,Inf)"))]
risk2020[, fac_NLriskgroup := factor(NLriskgroup, levels = c("hoog", "medium", "laag"))]
risk2020[, fac_ECDCriskgroup := factor(ECDCriskgroup, levels = c("hoog", "medium", "laag"))]

# Create tables underlying of figures for Stratification population for age and risk group.
NLriskgroups2020 <- risk2020 %>% 
  group_by(fac_NLriskgroup, fac_agecat) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_NLriskgroup, fac_agecat, fill = list(n = 0))

NLriskgroups2020_1 <- NLriskgroups2020 %>% 
  pivot_wider(id_cols = fac_agecat, names_from = fac_NLriskgroup, values_from = n)

ECDCriskgroups2020 <- risk2020 %>% 
  group_by(fac_ECDCriskgroup, fac_agecat) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_ECDCriskgroup, fac_agecat, fill = list(n = 0))

ECDCriskgroups2020_1 <- ECDCriskgroups2020 %>% 
  pivot_wider(id_cols = fac_agecat, names_from = fac_ECDCriskgroup, values_from = n)

# Create output underlying heatmaps.
Heatmap2020 <- risk2020 %>% 
  group_by(fac_NLriskgroup, fac_ECDCriskgroup) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_NLriskgroup, fac_ECDCriskgroup, fill = list(n = 0))

#################################
### Save output in excel file ###
#################################
# Create Workbook (= excel file)
wb <- createWorkbook()
# Add worksheet (=tabblad)
addWorksheet(wb = wb, sheetName = "PopulationStrat")
# Write commentary about the output.
text <- "Stratification population for COVID-19 risk based on chronic conditions"
writeData(wb = wb, sheet = "PopulationStrat", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "PopulationStrat", x = "Total n population = ", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat", x = Totalpop, startCol = 2, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat", x = "Mean age", startCol = 3, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat", x = Age_info_mean, startCol = 4, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat", x = "Standard Deviation age", startCol = 5, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat", x = Age_info_sd, startCol = 6, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat", x = "Median age", startCol = 7, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat", x = Age_info_median, startCol = 8, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat", x = "IQR1 age", startCol = 9, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat", x = Age_info_iqr1, startCol = 10, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat", x = "IQR3 age", startCol = 11, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat", x = Age_info_iqr3, startCol = 12, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat", x = "2020", startCol = 1, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrat", x = "Dutch risk classification", startCol = 1, startRow = 4)
writeData(wb = wb, sheet = "PopulationStrat", x = "ECDC risk classification", startCol = 11, startRow = 4)
writeData(wb = wb, sheet = "PopulationStrat", x = "Heatmap Dutch/ECDC classification", startCol = 16, startRow = 4)
# Add stratification for 2020 to workbook.
writeData(wb = wb, sheet = "PopulationStrat", x = NLriskgroups2020_1, startCol = 1, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "PopulationStrat", x = ECDCriskgroups2020_1, startCol = 11, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "PopulationStrat", x = Heatmap2020, startCol = 16, startRow = 5, colNames = T)#http://127.0.0.1:21017/graphics/75df5938-9945-4099-bee7-3cfcd5e36007.png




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
# Note; Panels containing data from The Netherlands are generated below. Panels
# showing data from Norway are generated in the Norwegian environment. Panels
# are afterwards combined using Adobe Acrobat.

### Discordance between classifications - NL
upset_data = risk2020  %>% filter(ECDCriskgroup != NLriskgroup) %>%
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("NLHoog_", "NLMed_")))  %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), names_to="name", values_to = "value") %>% 
  filter(value==1)%>%   select(-ECDCriskgroup, -NLriskgroup) %>%
  disease_names() %>% distinct() %>% 
  #  filter(!(grepl("NLMed_beentrans|NLHoog_med|NLMed_med", name))) %>% 
  mutate(name = pad_right(name)) %>%
  group_by(RINPERSOON) %>%   pivot_wider(names_from = name, values_from = value, values_fill = list(value=0)) %>% 
  ungroup() %>%  select(-RINPERSOON) 
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data),
              keep.order=F, order.by = "freq", set_size.show = T, #show.numbers = "no",
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10, mb.ratio = c(0.3, 0.7), text.scale = c(1,1,1,1,1,0.85),
              set_size.scale_max = 130000)   
plot + grid.text(label = "The Netherlands, National classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNL_NL = grid.grab()

### Discordance between classifications - ECDC
upset_data = risk2020  %>% filter(ECDCriskgroup != NLriskgroup) %>%
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("ECDC_")))  %>% 
  mutate(ECDC_neur = ifelse(ECDC_cva==1, 1, ECDC_neur)) %>% select(-ECDC_cva) %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), names_to="name", values_to = "value") %>% 
  filter(value==1)%>%   select(-ECDCriskgroup, -NLriskgroup) %>%
  disease_names() %>% distinct() %>% 
  filter(!name== "Asplenia (MR)") %>% # n <10
  mutate(name = pad_right(name)) %>%
  group_by(RINPERSOON) %>%   pivot_wider(names_from = name, values_from = value, values_fill = list(value=0)) %>% 
  ungroup() %>%  select(-RINPERSOON) 
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data),
              keep.order=F, order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "", #show.numbers = "no",
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10, mb.ratio = c(0.3, 0.7),
              set_size.scale_max = 130000) 
plot + grid.text(label = "The Netherlands, ECDC-based classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNL_EU = grid.grab()

UPSETNL = cowplot::plot_grid(UpsetNL_NL, UpsetNL_EU, ncol=1, align = 'v', labels=c("A", "C")); UPSETNL
ggsave("H:/9520/Results/SFig 1. Discordant population.pdf", UPSETNL, width = 18, height = 20, units = "cm", dpi = 320, limitsize = FALSE)

### Save related numbers in excel file 
Populationsize = risk2020  %>% filter(ECDCriskgroup != NLriskgroup) %>% summarise(n())
ECDC_overview = risk2020  %>% filter(ECDCriskgroup != NLriskgroup) %>%
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("ECDC_")))  %>% 
  mutate(ECDC_neur = ifelse(ECDC_cva==1, 1, ECDC_neur)) %>% select(-ECDC_cva) %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), names_to="name", values_to = "value") %>% 
  filter(value==1)%>%   select(-ECDCriskgroup, -NLriskgroup) %>%  disease_names()  %>% 
  group_by(name) %>% summarise(n=n(), Prop =  as.numeric(n()/Populationsize*100)) %>% as.data.frame()
NL_overview = risk2020  %>% filter(ECDCriskgroup != NLriskgroup) %>%
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("NLHoog_", "NLMed_")))  %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), names_to="name", values_to = "value") %>% 
  filter(value==1)%>%   select(-ECDCriskgroup, -NLriskgroup) %>%
  disease_names() %>% distinct() %>% 
  filter(!(grepl("NLMed_beentrans|NLHoog_med|NLMed_med", name))) %>% 
  group_by(name) %>% summarise(n=n(), Prop =  as.numeric(n()/Populationsize*100)) %>% as.data.frame()

# Add worksheet (=tabblad)
addWorksheet(wb = wb, sheetName = "Fig4. Disc Gen population UpSet")
# Write commentary about the output.
text <- "Sfig 1. Overview of chronic conditions in population with discordance between Dutch and ECDC-based classification"
writeData(wb = wb, sheet = "Fig4. Disc Gen population UpSet", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Fig4. Disc Gen population UpSet", x = "Total n population = ", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "Fig4. Disc Gen population UpSet", x = Populationsize$`n()`, startCol = 2, startRow = 2)
writeData(wb = wb, sheet = "Fig4. Disc Gen population UpSet", x = "Dutch risk classification", startCol = 1, startRow = 4)
writeData(wb = wb, sheet = "Fig4. Disc Gen population UpSet", x = NL_overview, startCol = 1, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "Fig4. Disc Gen population UpSet", x = "ECDC risk classification", startCol = 1, startRow = 22)
writeData(wb = wb, sheet = "Fig4. Disc Gen population UpSet", x = ECDC_overview, startCol = 1, startRow = 23, colNames = T)# Save the workbook.








# Create output underlying heatmaps.
Heatmap2020_60 <- risk2020 %>% filter(age<60) %>%
  group_by(fac_NLriskgroup, fac_ECDCriskgroup) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_NLriskgroup, fac_ECDCriskgroup, fill = list(n = 0))

# Create output underlying heatmaps.
Heatmap2020_65 <- risk2020 %>% filter(age<65) %>%
  group_by(fac_NLriskgroup, fac_ECDCriskgroup) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_NLriskgroup, fac_ECDCriskgroup, fill = list(n = 0))


#################################
### Save output in excel file ###
#################################
# Add worksheet (=tabblad)
addWorksheet(wb = wb, sheetName = "Fig 2. PopulationStratbyage")
# Write commentary about the output.
text <- "Stratification population for COVID-19 risk based on chronic conditions"
writeData(wb = wb, sheet = "Fig 2. PopulationStratbyage", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Fig 2. PopulationStratbyage", x = "Heatmap Dutch/ECDC classification aged <60", startCol = 1, startRow = 3)
writeData(wb = wb, sheet = "Fig 2. PopulationStratbyage", x = "Heatmap Dutch/ECDC classification aged <65", startCol = 6, startRow = 3)
# Add stratification for 2020 to workbook.
writeData(wb = wb, sheet = "Fig 2. PopulationStratbyage", x = Heatmap2020_60, startCol = 1, startRow = 4, colNames = T)
writeData(wb = wb, sheet = "Fig 2. PopulationStratbyage", x = Heatmap2020_65, startCol = 6, startRow = 4, colNames = T)#http://127.0.0.1:21017/graphics/75df5938-9945-4099-bee7-3cfcd5e36007.png


# Supplementary Figures 4.
# Supplementary Figure 4. Discordance in assigning risk status to individuals 
# between the Dutch and Norwegian national classifications in the A-B) general 
# population, C-D) hospitalized population, and E-F) deceased population. The 
# discordance between the ECDC-based and each national classification was 
# calculated as the proportion of the general populations with a different risk 
# status (off-diagonal elements). Concordance is the proportion of the population 
# classified into the same risk group (diagonal elements). Since every individual 
# belongs to one of the risk groups, the elements of the matrix plots add up to 100%. 
# Note, figures are generated in the Norwegian research environment using the 
# aggregated numbers below.

# Create output underlying heatmaps.
Heatmap2020_Sfig4 <- risk2020 %>% 
  group_by(fac_NLriskgroup, fac_NOriskgroup) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_NLriskgroup, fac_NOriskgroup, fill = list(n = 0))




#################################
### Save output in excel file ###
#################################
# Add worksheet (=tabblad)
addWorksheet(wb = wb, sheetName = "Sfig 4 PopulationStrat")
# Write commentary about the output.
text <- "Stratification population for COVID-19 risk based on chronic conditions - Sfig 4 No versus Nl classification"
writeData(wb = wb, sheet = "Sfig 4 PopulationStrat", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Sfig 4 PopulationStrat", x = "Heatmap Dutch/Norwegian classification", startCol = 1, startRow = 3)
# Add stratification for 2020 to workbook.
writeData(wb = wb, sheet = "Sfig 4 PopulationStrat", x = Heatmap2020_Sfig4, startCol = 1, startRow = 4, colNames = T)


# Supplementary Figures 5 and 6.

# Supplementary Figure 5. Classification of the general population by risk for
# severe COVID-19 using a 5-year look-back period (sensitivity analyses).
# Population shown as absolute numbers (top) and proportions (bottom) classified
# by age and risk for severe COVID-19 due to chronic medical condition 
# categories in the A-B) national and C-D) ECDC-based classifications.

# Supplementary Figure 6. Discordance in assigning risk status to individuals
# between the ECDC-based and national classifications in the A-B) general 
# population, C-D) hospitalized population, and E-F) deceased population using 
# a 5-year look-back period (sensitivity analyses). The discordance between the 
# ECDC-based and each national classification was calculated as the proportion of 
# the general populations with a different risk status (off-diagonal elements). 
# Concordance is the proportion of the population classified into the same risk 
# group (diagonal elements). Since every individual belongs to one of the risk 
# groups, the elements of the matrix plots add up to 100%. 

risk2020 <- fread("H:/9520/Data/RiskGroups2020MED_sens5YP.csv")
setkey(risk2020, RINPERSOON)

Totalpop <- length(unique(risk2020$RINPERSOON)) 

# Second, create age categories.
breaks <- c(0,10,20,30,40,50,60,70,80,Inf)
risk2020[, agecat2 := cut(age, breaks=breaks, right = F)]

## Information about mean/sd and median/IQR age in population.
Age_info_mean <- mean(risk2020$age)
Age_info_sd <- sd(risk2020$age)
Age_info_median <- median(risk2020$age)
Age_info_iqr1 <- quantile(risk2020$age, 1/4)
Age_info_iqr3 <- quantile(risk2020$age, 3/4)

## 2020
# Make agecat a factor and order the levels.
risk2020[, fac_agecat := factor(agecat2, levels = c("[0,10)", "[10,20)", "[20,30)", 
                                                    "[30,40)", "[40,50)", "[50,60)", 
                                                    "[60,70)", "[70,80)", "[80,Inf)"))]
risk2020[, fac_NLriskgroup := factor(NLriskgroup, levels = c("hoog", "medium", "laag"))]
risk2020[, fac_ECDCriskgroup := factor(ECDCriskgroup, levels = c("hoog", "medium", "laag"))]

# Create tables underlying of figures for Stratification population for age and risk group.
NLriskgroups2020 <- risk2020 %>% 
  group_by(fac_NLriskgroup, fac_agecat) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_NLriskgroup, fac_agecat, fill = list(n = 0))

NLriskgroups2020_1 <- NLriskgroups2020 %>% 
  pivot_wider(id_cols = fac_agecat, names_from = fac_NLriskgroup, values_from = n)

ECDCriskgroups2020 <- risk2020 %>% 
  group_by(fac_ECDCriskgroup, fac_agecat) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_ECDCriskgroup, fac_agecat, fill = list(n = 0))

ECDCriskgroups2020_1 <- ECDCriskgroups2020 %>% 
  pivot_wider(id_cols = fac_agecat, names_from = fac_ECDCriskgroup, values_from = n)

# Create output underlying heatmaps.
Heatmap2020 <- risk2020 %>% 
  group_by(fac_NLriskgroup, fac_ECDCriskgroup) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_NLriskgroup, fac_ECDCriskgroup, fill = list(n = 0))

#################################
### Save output in excel file ###
#################################
# Create Workbook (= excel file)

# Add worksheet (=tabblad)
addWorksheet(wb = wb, sheetName = "PopulationStrat_sens")
# Write commentary about the output.
text <- "Sfig 5 and 6 Stratification population for COVID-19 risk based on chronic conditions"
writeData(wb = wb, sheet = "PopulationStrat_sens", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = "Total n population = ", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = Totalpop, startCol = 2, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = "Mean age", startCol = 3, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = Age_info_mean, startCol = 4, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = "Standard Deviation age", startCol = 5, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = Age_info_sd, startCol = 6, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = "Median age", startCol = 7, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = Age_info_median, startCol = 8, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = "IQR1 age", startCol = 9, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = Age_info_iqr1, startCol = 10, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = "IQR3 age", startCol = 11, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = Age_info_iqr3, startCol = 12, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = "2020", startCol = 1, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = "Dutch risk classification", startCol = 1, startRow = 4)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = "ECDC risk classification", startCol = 11, startRow = 4)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = "Heatmap Dutch/ECDC classification", startCol = 16, startRow = 4)
# Add stratification for 2020 to workbook.
writeData(wb = wb, sheet = "PopulationStrat_sens", x = NLriskgroups2020_1, startCol = 1, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = ECDCriskgroups2020_1, startCol = 11, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "PopulationStrat_sens", x = Heatmap2020, startCol = 16, startRow = 5, colNames = T)#http://127.0.0.1:21017/graphics/75df5938-9945-4099-bee7-3cfcd5e36007.png

####### End ####### 