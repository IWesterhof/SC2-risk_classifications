###############################################################################
# Manuscript:  Medical risk classification for severe COVID-19 based on chronic 
#           medical conditions: comparative analysis of classifications, 
#           by I. Westerhof et al.
# Code:     Results hospitalized patients
# Author:   A.R. de Boer and I. Westerhof 
# R-version: 4.4.3
###############################################################################

# 1. Load packages 
library(data.table)
library(ggplot2)
library(openxlsx)
library(tidyverse)

# 2. Load data cohort #
setwd("H:/9520")
hosp <- fread("Data/RiskGroups_Covidhosp.csv")
hosp <- hosp %>% filter(opndat<"2021-01-01")
setkey(hosp, RINPERSOON)

# 3. Create output for Table/Figure with number of individuals stratified for 
# risk category and age category 
## Number of unique hospitalizations in dataset.
Totalpop <- nrow(hosp) 

## Information about mean/sd and median/IQR age in population.
Age_info_mean <- mean(hosp$age)
Age_info_sd <- sd(hosp$age)
Age_info_median <- median(hosp$age)
Age_info_iqr1 <- quantile(hosp$age, 1/4)
Age_info_iqr3 <- quantile(hosp$age, 3/4)

# Figure 3 and 4. 
# Figure 3. Discordance in assigning risk status to individuals between the 
# ECDC-based  and national classifications in the A-B) general population, C-D) 
# hospitalized population, and E-F) deceased population. The discordance between 
# the ECDC-based  and each national classification was calculated as the proportion 
# of the general populations with a different risk status (off-diagonal 
# elements). Concordance is the proportion of the population classified into the 
# same risk group (diagonal elements). Since every individual belongs to one of 
# the risk groups, the elements of the matrix plots add up to 100%. 

# Figure 4. Classification of the hospitalized and deceased population by risk 
# for severe COVID-19. Population shown as absolute numbers (top) and 
# proportions (bottom) classified by age and risk for severe COVID-19 due to 
# chronic medical condition categories in the A-B and ) national and C-D) 
# ECDC-based  classifications. Panels B and D do not show age group 0-9 due to low 
# numbers. Grey bars indicate moderate and high risk together due to low numbers.

# Make agecat a factor and order the levels.
hosp[, fac_agecat := factor(agecat, levels = c("[0,10)", "[10,20)", "[20,30)", "[30,40)", "[40,50)", "[50,60)", "[60,70)", "[70,80)", "[80,Inf)"))]
hosp[, fac_NLriskgroup := factor(NLriskgroup, levels = c("hoog", "medium", "laag"))]
hosp[, fac_ECDCriskgroup := factor(ECDCriskgroup, levels = c("hoog", "medium", "laag"))]

# Create tables underlying of figures for Stratification population for age and risk group.
NLriskgroups2020 <- hosp %>% 
  group_by(fac_NLriskgroup, fac_agecat) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_NLriskgroup, fac_agecat, fill = list(n = 0))

NLriskgroups2020_1 <- NLriskgroups2020 %>% 
  pivot_wider(id_cols = fac_agecat, names_from = fac_NLriskgroup, values_from = n)

ECDCriskgroups2020 <- hosp %>% 
  group_by(fac_ECDCriskgroup, fac_agecat) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_ECDCriskgroup, fac_agecat, fill = list(n = 0))

ECDCriskgroups2020_1 <- ECDCriskgroups2020 %>% 
  pivot_wider(id_cols = fac_agecat, names_from = fac_ECDCriskgroup, values_from = n)

# Create output underlying heatmaps.
Heatmap2020 <- hosp %>% 
  group_by(fac_NLriskgroup, fac_ECDCriskgroup) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_NLriskgroup, fac_ECDCriskgroup, fill = list(n = 0))


### Save output in excel file ###
# Create Workbook (= excel file)
wb <- createWorkbook()
# Add worksheet (=tabblad)
addWorksheet(wb = wb, sheetName = "Hospitalizations")
# Write commentary about the output.
text <- "Figure 3 and 4 Stratification COVID-19 hospitalizations for COVID-19 risk based on chronic conditions"
writeData(wb = wb, sheet = "Hospitalizations", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Hospitalizations", x = "Mean age", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations", x = Age_info_mean, startCol = 2, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations", x = "Standard Deviation age", startCol = 3, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations", x = Age_info_sd, startCol = 4, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations", x = "Median age", startCol = 5, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations", x = Age_info_median, startCol = 6, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations", x = "IQR1 age", startCol = 7, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations", x = Age_info_iqr1, startCol = 8, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations", x = "IQR3 age", startCol = 9, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations", x = Age_info_iqr3, startCol = 10, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations", x = "Total Hosp", startCol = 11, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations", x = nrow(hosp), startCol = 12, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations", x = "Dutch risk classification", startCol = 1, startRow = 4)
writeData(wb = wb, sheet = "Hospitalizations", x = "ECDC risk classification", startCol = 6, startRow = 4)
writeData(wb = wb, sheet = "Hospitalizations", x = "Heatmap Dutch/ECDC classification", startCol = 11, startRow = 4)
# Add output with hospitalizations to workbook.
writeData(wb = wb, sheet = "Hospitalizations", x = NLriskgroups2020_1, startCol = 1, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "Hospitalizations", x = ECDCriskgroups2020_1, startCol = 6, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "Hospitalizations", x = Heatmap2020, startCol = 11, startRow = 5, colNames = T)




### Compare performance classification in predicting severe COVID-19
pop2020 <- fread("H:/9520/Data/RiskGroups2020MED.csv") %>% select(RINPERSOON, contains("riskgroup"))

Hosp <- hosp %>% arrange(opndat) %>% select(RINPERSOON, opndat)
BaselineHosp = right_join(pop2020, Hosp, by="RINPERSOON") 

## Cumulative incidence
addWorksheet(wb = wb, sheetName = "Hospitalizations cumminc")
text <- "Overview hospitalizations and deaths due to COVID-19. Defined at january 1, 2020. Only first event."
writeData(wb = wb, sheet = "Hospitalizations cumminc", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Hospitalizations cumminc", x = "Cumm incidence Hospitalized - National classification", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations cumminc", x =  addmargins(table(BaselineHosp$NLriskgroup)), startCol = 1, startRow = 3)
writeData(wb = wb, sheet = "Hospitalizations cumminc", x = "Cumm incidence Hospitalized - EU classification", startCol = 1, startRow = 9)
writeData(wb = wb, sheet = "Hospitalizations cumminc", x = addmargins(table(BaselineHosp$ECDCriskgroup)), startCol = 1, startRow = 10, colNames = T)



## Table 2: Performance and accuracy of COVID-19 classifications for severe 
# COVID-19 for all ages, ages <65 and <60 years and sensitivity analyses. 
pop2020 <- fread("H:/9520/Data/RiskGroups2020MED.csv") %>% select(RINPERSOON, contains("riskgroup"))

Hosp <- hosp %>% arrange(opndat) %>% distinct(RINPERSOON, .keep_all=T) %>% select(RINPERSOON, opndat)
BaselineHosp = left_join(pop2020, Hosp, by="RINPERSOON") %>%
  mutate(Hosp = ifelse(is.na(as.numeric(opndat)), 0, 1),
         NLriskgroup = factor(as.character(NLriskgroup), levels=c("laag", "medium", "hoog")),
         ECDCriskgroup = factor(as.character(ECDCriskgroup), levels=c("laag", "medium", "hoog")))

model1 <- glm(Hosp ~ NLriskgroup, data=BaselineHosp)
model2 <- glm(Hosp ~ ECDCriskgroup, data=BaselineHosp)

predmodel1 <- predict(model1, type="response", newdata=BaselineHosp)
predmodel2 <- predict(model2, type="response", newdata=BaselineHosp)
predmodels = cbind(BaselineHosp, predmodel1, predmodel2)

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

#AUC
library(pROC)
roc_n <- pROC::roc(BaselineHosp$Hosp, predict(model1, type="response"))
roc_eu <- pROC::roc(BaselineHosp$Hosp, predict(model2, type="response"))
roctest_class = roc.test(roc_n, roc_eu, method="delong")


crosstableclass = BaselineHosp %>%
  mutate(Morbidity_NL_HM = as.factor(ifelse(NLriskgroup=="hoog" | NLriskgroup=="medium", "Positive", "Negative")),
         Morbidity_EU_HM = as.factor(ifelse(ECDCriskgroup=="hoog" | ECDCriskgroup=="medium", "Positive", "Negative")),
         Hosp = as.factor(ifelse(Hosp==1, "Positive", "Negative")))
conf_n = caret::confusionMatrix(data=crosstableclass$Morbidity_NL_HM, reference=crosstableclass$Hosp, positive="Positive")
conf_eu = caret::confusionMatrix(data=crosstableclass$Morbidity_EU_HM, reference=crosstableclass$Hosp, positive="Positive")



addWorksheet(wb = wb, sheetName = "Hosp Accuracy_discrimination")
text <- "Table 2 Overview accuracy and descrimination power - hospitalizations due to COVID-19."
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x = "Brier score / MSE (SD) ", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x =  paste("National Classification:", mean(predmodels$se1), "; SD:", sd(predmodels$se1), "\n"), startCol = 1, startRow = 3)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x =  paste("ECDC-based Classification:", mean(predmodels$se2), "; SD:", sd(predmodels$se2), "\n"), startCol = 1, startRow = 4)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x =  paste("p-value (wilcoxon) = ", wilcox_class$p.value, "\n"), startCol = 1, startRow = 5) #print(wilcox_class)

writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x = "AUC", startCol = 1, startRow = 7)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x =  paste("National Classification:", auc(roc_n), "\n"), startCol = 1, startRow = 8)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x =  paste("ECDC-based Classification:", auc(roc_eu), "\n"), startCol = 1, startRow = 9)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x =  paste("p-value (DeLong) = ", roctest_class$p.value, "\n"), startCol = 1, startRow = 10)

writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x = "Sens, Spec, PPV, NPV", startCol = 1, startRow = 12)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x =  paste("National Classification:"), startCol = 1, startRow = 13)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x = "Sens", startCol = 1, startRow = 14)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x = "Spec", startCol = 1, startRow = 15)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x = "PPV", startCol = 1, startRow = 16)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x = "NPV", startCol = 1, startRow = 17)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x =  conf_n$byClass %>% head(4), startCol = 2, startRow = 14)

writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x =  paste("ECDC-based Classification:"), startCol = 4, startRow = 13)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x = "Sens", startCol = 4, startRow = 14)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x = "Spec", startCol = 4, startRow = 15)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x = "PPV", startCol = 4, startRow = 16)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x = "NPV", startCol = 4, startRow = 17)
writeData(wb = wb, sheet = "Hosp Accuracy_discrimination", x =  conf_eu$byClass %>% head(4), startCol = 5, startRow = 14)




# Supplement #### 
### Overview comorbidities
overviewdat = hosp %>% select(contains(c("ECDC_", "NLHoog_", "NLMed_"))) %>% 
  filter(!is.na(ECDC_cvd )) %>% 
  pivot_longer(cols = ECDC_cvd :NLMed_coch, 
               names_to = "Comorbidity",
               values_to = "value") %>% 
  filter(value==1) %>% 
  group_by(Comorbidity) %>% 
  summarise(n = n(), prop = paste0(round(n/Totalpop*100, digits = 2), "%")) 

info_ECDC = hosp %>% select(contains(c("ECDC_"))) %>%   filter(!is.na(ECDC_cvd )) 
info_ECDC$sum = rowSums(info_ECDC)
ECDC_info_mean <- round(mean(info_ECDC$sum), digits = 2)
ECDC_info_sd <- round(sd(info_ECDC$sum), digits = 1)
ECDC_info_median <- median(info_ECDC$sum)
ECDC_info_iqr1 <- quantile(info_ECDC$sum, 1/4)
ECDC_info_iqr3 <- quantile(info_ECDC$sum, 3/4)

info_NL = hosp %>% select(contains(c("NLHoog_", "NLMed_"))) 
info_NL$sum = rowSums(info_NL, na.rm = T)
NL_info_mean <- round(mean(info_NL$sum), digits = 2)
NL_info_sd <- round(sd(info_NL$sum), digits = 1)
NL_info_median <- median(info_NL$sum)
NL_info_iqr1 <- quantile(info_NL$sum, 1/4)
NL_info_iqr3 <- quantile(info_NL$sum, 3/4)


#################################
### Save output in excel file ###
#################################
# Create Workbook (= excel file)
addWorksheet(wb = wb, sheetName = "PopulationStrathosp")
# Write commentary about the output.
text <- "Stratification hospitalizations for COVID-19 risk by comorbidity based on chronic conditions"
writeData(wb = wb, sheet = "PopulationStrathosp", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "PopulationStrathosp", x = "Total n population = ", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrathosp", x = Totalpop, startCol = 2, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrathosp", x = "Mean ECDC", startCol = 3, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrathosp", x = ECDC_info_mean, startCol = 4, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrathosp", x = "Standard Deviation ECDC", startCol = 5, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrathosp", x = ECDC_info_sd, startCol = 6, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrathosp", x = "Median ECDC", startCol = 7, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrathosp", x = ECDC_info_median, startCol = 8, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrathosp", x = "IQR1 ECDC", startCol = 9, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrathosp", x = ECDC_info_iqr1, startCol = 10, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrathosp", x = "IQR3 ECDC", startCol = 11, startRow = 2)
writeData(wb = wb, sheet = "PopulationStrathosp", x = ECDC_info_iqr3, startCol = 12, startRow = 2)

writeData(wb = wb, sheet = "PopulationStrathosp", x = "Mean NL", startCol = 3, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrathosp", x = NL_info_mean, startCol = 4, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrathosp", x = "Standard Deviation NL", startCol = 5, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrathosp", x = NL_info_sd, startCol = 6, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrathosp", x = "Median NL", startCol = 7, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrathosp", x = NL_info_median, startCol = 8, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrathosp", x = "IQR1 NL", startCol = 9, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrathosp", x = NL_info_iqr1, startCol = 10, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrathosp", x = "IQR3 NL", startCol = 11, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrathosp", x = NL_info_iqr3, startCol = 12, startRow = 3)
writeData(wb = wb, sheet = "PopulationStrathosp", x = overviewdat, startCol = 1, startRow = 5, colNames = T)# Save the workbook.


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
                                                                                             ifelse(name=="NLMed_verwee", "Reduced immunity (MR)", 
                                                                                                    ifelse(name=="NLMed_nier", "Kindey disease (MR)", 
                                                                                                           ifelse(name=="NLMed_lucht", "Lung Disease (MR)", 
                                                                                                                  ifelse(name=="NLMed_neur", "Neurological/-muscular disorder (MR)", 
                                                                                                                         ifelse(name=="NLMed_demen", "Dementia (MR)", 
                                                                                                                                ifelse(name=="NLMed_coch", "Cochlear implants (MR)", 
                                                                                                                                       ifelse(name=="ECDC_asthma" | name=="ECDC_lung", "Lung disease (HR)", 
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
                                                                                                                                                                                                                           ifelse(name=="ECDC_ren", "Kidney disease (MR)", 
                                                                                                                                                                                                                                  ifelse(name=="ECDC_reu", "Rheumatologic disease (MR)", 
                                                                                                                                                                                                                                         ifelse(name=="ECDC_cva", "Neurological disorder (MR)", 
                                                                                                                                                                                                                                                ifelse(name=="ECDC_tbc", "Tuberculosis (MR)", name))))))))))))))))))))))))))))))))))
library(UpSetR); library(grid)
TARGET_LEN = 40 # to align disease names in Upset plot we need longest disease name #nchar("Neurological/-muscular disorder (MR)")
pad_right <- function(x, width = TARGET_LEN) {
  sprintf(paste0("%-", width, "s"), x)
}


# Supplementary Figure 2. UpSet figure with chronic conditions in the 
# hospitalized and deceased population. A-B and E-F) National and C-D and G-H) 
# ECDC-based medical risk classification for severe COVID-19. The left bars show 
# the number and proportion of each chronic medical condition category in the 
# population. Orange bars indicate the high-risk chronic conditions according to 
# the classification, while blue bars indicate moderate-risk chronic conditions. 
# The dots represent the presence of one or more chronic medical condition 
# combinations in an individual, with the upper bars showing the 10 most common 
# combinations.
# Note; Panels containing data from The Netherlands are generated below. Panels
# showing data from Norway are generated in the Norwegian environment. Panels
# are afterwards combined using Adobe Acrobat.

### Upset plot Hospitalized population - NL
upset_data = hosp  %>% 
  select(RINPERSOON, ECDCriskgroup, NLriskgroup,
         contains(c("NLHoog_", "NLMed_")))  %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup),
               names_to="name", 
               values_to = "value") %>% 
  filter(value==1)%>%   select(-ECDCriskgroup, -NLriskgroup) %>%
  disease_names() %>% distinct() %>% 
  filter(!(grepl("Down|Sickle|Immunodef", name))) %>% 
  mutate(name = pad_right(name)) %>% 
  group_by(RINPERSOON) %>%  
  pivot_wider(names_from = name,
              values_from = value, 
              values_fill = list(value=0)) %>% 
  ungroup() %>%  select(-RINPERSOON) 
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, 
              sets = colnames(upset_data),
              keep.order=F, order.by = "freq", 
              set_size.show = T, #show.numbers = "no",
              mainbar.y.label = "Combinations of\nchronic conditions", 
              sets.x.label = "",
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10, mb.ratio = c(0.3, 0.7), 
              text.scale = c(1,1,1,1,1,0.85),
              set_size.scale_max = 3000)   
plot + grid.text(label = "The Netherlands, National classification",
                 x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNL_NL = grid.grab()

### Comorbidities classifications - ECDC
upset_data = hosp   %>% 
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("ECDC_")))  %>% 
  mutate(ECDC_neur = ifelse(ECDC_cva==1, 1, ECDC_neur)) %>% 
  select(-ECDC_cva) %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup),
               names_to="name", values_to = "value") %>% 
  filter(value==1 & !grepl("asplenia", name))%>%  
  select(-ECDCriskgroup, -NLriskgroup) %>%
  disease_names() %>% distinct() %>% 
  filter(!name=="Tuberculosis (MR)") %>%
  mutate(name = pad_right(name)) %>% group_by(RINPERSOON) %>% 
  pivot_wider(names_from = name, 
              values_from = value, 
              values_fill = list(value=0)) %>% 
  ungroup() %>%  select(-RINPERSOON) 
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data),
              keep.order=F, order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions",
              sets.x.label = "", #show.numbers = "no",
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10, mb.ratio = c(0.3, 0.7),
              set_size.scale_max = 3000) 
plot + grid.text(label = "The Netherlands, ECDC-based classification", 
                 x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNL_EU = grid.grab()

UPSETNL = cowplot::plot_grid(UpsetNL_NL, UpsetNL_EU,
                             ncol=1, align = 'v', labels=c("A", "C")); UPSETNL
ggsave("Results/Suppl. Fig 3 Upset  Hosp population.pdf", UPSETNL, 
       width = 18, height = 20, units = "cm", dpi = 320, limitsize = FALSE)

### Save related numbers in excel file 
Populationsize = hosp  %>% summarise(n()); Populationsize
ECDC_overview = hosp %>%
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("ECDC_")))  %>% 
  mutate(ECDC_neur = ifelse(ECDC_cva==1, 1, ECDC_neur)) %>%
  select(-ECDC_cva) %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), 
               names_to="name",
               values_to = "value") %>% 
  filter(value==1)%>%   select(-ECDCriskgroup, -NLriskgroup) %>% 
  disease_names()  %>% 
  group_by(name) %>% 
  summarise(n=n(),
            Prop =  as.numeric(n()/Populationsize*100)) %>% 
  as.data.frame()
NL_overview = hosp %>%
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, 
         contains(c("NLHoog_", "NLMed_")))  %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup),
               names_to="name", 
               values_to = "value") %>% 
  filter(value==1)%>% 
  select(-ECDCriskgroup, -NLriskgroup) %>%
  disease_names() %>%
  distinct() %>% 
  group_by(name) %>%
  summarise(n=n(),
            Prop =  as.numeric(n()/Populationsize*100)) %>% 
  as.data.frame()



# Add worksheet (=tabblad)
addWorksheet(wb = wb, sheetName = "SFig 2 Upset Hosp")
# Write commentary about the output.
text <- "SFig 2 Overview of chronic conditions in hospitalized population; Dutch and ECDC-based classification"
writeData(wb = wb, sheet = "SFig 2 Upset Hosp", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "SFig 2 Upset Hosp", x = "Total n population = ", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "SFig 2 Upset Hosp", x = Populationsize$`n()`, startCol = 2, startRow = 2)
writeData(wb = wb, sheet = "SFig 2 Upset Hosp", x = "Dutch risk classification", startCol = 1, startRow = 4)
writeData(wb = wb, sheet = "SFig 2 Upset Hosp", x = NL_overview, startCol = 1, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "SFig 2 Upset Hosp", x = "ECDC risk classification", startCol = 1, startRow = 25)
writeData(wb = wb, sheet = "SFig 2 Upset Hosp", x = ECDC_overview, startCol = 1, startRow = 26, colNames = T)# Save the workbook.





# Supplementary Figure 3. UpSet figure with chronic conditions in the discordant 
# hospitalized and deceased population. A-B and E-F) National and C-D and G-H) 
# ECDC-based medical risk classification for severe COVID-19. The left bars show 
# the number and proportion of each chronic medical condition category in the 
# population. Orange bars indicate the high-risk chronic conditions according to 
# the classification, while blue bars indicate moderate-risk chronic conditions. 
# The dots represent the presence of one or more chronic medical condition 
# combinations in an individual, with the upper bars showing the 10 most common 
# combinations.
# Note; Panels containing data from The Netherlands are generated below. Panels
# showing data from Norway are generated in the Norwegian environment. Panels
# are afterwards combined using Adobe Acrobat.

### Upset plot Discordant Hospitalized population - NL
upset_data = hosp  %>% filter(ECDCriskgroup != NLriskgroup) %>% 
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("NLHoog_", "NLMed_")))  %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup),
               names_to="name",
               values_to = "value") %>% 
  filter(value==1)%>% 
  select(-ECDCriskgroup, -NLriskgroup) %>%
  disease_names() %>% 
  distinct() %>% 
  mutate(name = pad_right(name)) %>% 
  group_by(RINPERSOON) %>% 
  pivot_wider(names_from = name, 
              values_from = value, 
              values_fill = list(value=0)) %>% 
  ungroup() %>%  select(-RINPERSOON) 
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, 
              sets = colnames(upset_data),
              keep.order=F, order.by = "freq",
              set_size.show = T, #show.numbers = "no",
              mainbar.y.label = "Combinations of\nchronic conditions", 
              sets.x.label = "",
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10, mb.ratio = c(0.3, 0.7), 
              text.scale = c(1,1,1,1,1,0.85),
              set_size.scale_max = 2000)   
plot + grid.text(label = "The Netherlands, National classification",
                 x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNL_NL = grid.grab()

### Discordance between classifications - ECDC
upset_data = hosp   %>% filter(ECDCriskgroup != NLriskgroup) %>% 
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("ECDC_")))  %>% 
  mutate(ECDC_neur = ifelse(ECDC_cva==1, 1, ECDC_neur)) %>%
  select(-ECDC_cva) %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), 
               names_to="name",
               values_to = "value") %>% 
  filter(value==1 & !grepl("asplenia", name))%>% 
  select(-ECDCriskgroup, -NLriskgroup) %>%
  disease_names() %>% distinct() %>% 
  filter(!name=="Tuberculosis (MR)") %>%
  mutate(name = pad_right(name)) %>% 
  group_by(RINPERSOON) %>%   
  pivot_wider(names_from = name, 
              values_from = value, 
              values_fill = list(value=0)) %>% 
  ungroup() %>%  select(-RINPERSOON) 
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, 
              sets = colnames(upset_data),
              keep.order=F,
              order.by = "freq",
              set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions",
              sets.x.label = "", #show.numbers = "no",
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10, 
              mb.ratio = c(0.3, 0.7),
              set_size.scale_max = 2000) 
plot + grid.text(label = "The Netherlands, ECDC-based classification",
                 x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNL_EU = grid.grab()

UPSETNL = cowplot::plot_grid(UpsetNL_NL, UpsetNL_EU, 
                             ncol=1, align = 'v', labels=c("A", "C")); UPSETNL
ggsave("Results/Suppl. Fig 3 Upset Disc Hosp population.pdf", 
       UPSETNL, width = 18, height = 20, units = "cm", dpi = 320, 
       limitsize = FALSE)

### Save related numbers in excel file 
Populationsize = hosp  %>% 
  filter(ECDCriskgroup != NLriskgroup) %>% 
  summarise(n()); Populationsize
ECDC_overview = hosp %>%filter(ECDCriskgroup != NLriskgroup) %>% 
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, 
         contains(c("ECDC_")))  %>% 
  select(-ECDC_cva) %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), 
               names_to="name",
               values_to = "value") %>% 
  filter(value==1)%>%  
  select(-ECDCriskgroup, -NLriskgroup) %>%  
  disease_names()  %>% 
  group_by(name) %>% 
  summarise(n=n(), 
            Prop =  as.numeric(n()/Populationsize*100)) %>% 
  as.data.frame()
NL_overview = hosp %>%
  filter(ECDCriskgroup != NLriskgroup) %>% 
  select(RINPERSOON, ECDCriskgroup, NLriskgroup,
         contains(c("NLHoog_", "NLMed_")))  %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup),
               names_to="name", 
               values_to = "value") %>% 
  filter(value==1)%>% 
  select(-ECDCriskgroup, -NLriskgroup) %>%
  disease_names() %>% 
  distinct() %>% 
  group_by(name) %>% 
  summarise(n=n(),
            Prop =  as.numeric(n()/Populationsize*100)) %>% 
  as.data.frame()


# Add worksheet (=tabblad)
addWorksheet(wb = wb, sheetName = "SFig 3 Upset Disc Hosp")
# Write commentary about the output.
text <- "SFig 3 Overview of chronic conditions in hospitalized population; Dutch and ECDC-based classification"
writeData(wb = wb, sheet = "Supp Fig 3 Upset Disc", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Supp Fig 3 Upset Disc", x = "Total n population = ", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "Supp Fig 3 Upset Disc", x = Populationsize$`n()`, startCol = 2, startRow = 2)
writeData(wb = wb, sheet = "Supp Fig 3 Upset Disc", x = "Dutch risk classification", startCol = 1, startRow = 4)
writeData(wb = wb, sheet = "Supp Fig 3 Upset Disc", x = NL_overview, startCol = 1, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "Supp Fig 3 Upset Disc", x = "ECDC risk classification", startCol = 1, startRow = 25)
writeData(wb = wb, sheet = "Supp Fig 3 Upset Disc", x = ECDC_overview, startCol = 1, startRow = 26, colNames = T)# Save the workbook.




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
Heatmap2020_Sfig4 <- hosp %>% 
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



#Supplementary Table 5
#Supplementary Table 5: Performance of national COVID-19 classifications for 
# severe COVID-19 within the Netherlands and Norway. P-values were adjusted for 
# multiple testing using the Bonferroni-correction. Values of p<0.0125 were 
# considered statistically significant. 

Hosp <- hosp %>% arrange(opndat) %>% distinct(RINPERSOON, .keep_all=T) %>% select(RINPERSOON, opndat)
BaselineHosp = left_join(pop2020, Hosp, by="RINPERSOON") %>%
  mutate(Hosp = ifelse(is.na(as.numeric(opndat)), 0, 1),
         NLriskgroup = factor(as.character(NLriskgroup), levels=c("laag", "medium", "hoog")),
         NOriskgroup = factor(as.character(NOriskgroup), levels=c("laag", "medium", "hoog")))

model1 <- glm(Hosp ~ NLriskgroup, data=Baselinehosp)
model2 <- glm(Hosp ~ NOriskgroup, data=Baselinehosp)

predmodel1 <- predict(model1, type="response", newdata=Baselinehosp)
predmodel2 <- predict(model2, type="response", newdata=Baselinehosp)
predmodels = cbind(Baselinehosp, predmodel1, predmodel2)

predmodels = predmodels %>%
  mutate(Hosp = as.numeric(Hosp), 
         brier1 = ((predmodels$predmodel1 - predmodels$Hosp)^2),
         brier2 = ((predmodels$predmodel2 - predmodels$Hosp)^2))

cat("MSE National classification:", round(mean(brier1)*1000, digits = 6), "; SD:", round(sd(brier1)*1000, digits = 6))
cat("MSE Norwegian classification:", round(mean(brier2)*1000, digits = 6), "; SD:", round(sd(brier2)*1000, digits = 6))

## Calculate difference with 95% CI
d <- predmodels[complete.cases(predmodels)]

diff <- (d$brier1 - d$brier2) *1000

mean_diff = mean(diff)
se_diff <- sd(diff) / sqrt(lenght(diff))
ci <- mean_diff + c(-1, 1) * 
  qt(0.975, df = length(diff) - 1) * se_diff

round(mean_diff, digits = 7); round(ci, digits = 7)



library(pROC)
roc_nl <- pROC::roc(Baselinehosp$Hosp, predict(model1, type="response"))
roc_no <- pROC::roc(Baselinehosp$Hosp, predict(model2, type="response"))
roctest_class = roc.test(roc_nl, roc_no, method="delong")

crosstableclass = Baselinehosp %>%
  mutate(Morbidity_NL_HM = as.factor(ifelse(NLriskgroup=="hoog" | NLriskgroup=="medium", "Positive", "Negative")),
         Morbidity_NO_HM = as.factor(ifelse(NOriskgroup=="hoog" | NOriskgroup=="medium", "Positive", "Negative")),
         Hosp = as.factor(ifelse(Hosp==1, "Positive", "Negative")))
conf_nl = caret::confusionMatrix(data=crosstableclass$Morbidity_NL_HM, reference=crosstableclass$Hosp, positive="Positive")
conf_no = caret::confusionMatrix(data=crosstableclass$Morbidity_NO_HM, reference=crosstableclass$Hosp, positive="Positive")




# Supplementary Figure 6. Discordance in assigning risk status to individuals
# between the ECDC-based and national classifications in the A-B) general 
# population, C-D) hospitalized population, and E-F) deceased population using 
# a 5-year look-back period (sensitivity analyses). The discordance between the 
# ECDC-based and each national classification was calculated as the proportion of 
# the general populations with a different risk status (off-diagonal elements). 
# Concordance is the proportion of the population classified into the same risk 
# group (diagonal elements). Since every individual belongs to one of the risk 
# groups, the elements of the matrix plots add up to 100%. 

hosp <- fread("Data/RiskGroups_Covidhosp_sens5YP.csv")
hosp <- hosp %>% filter(opndat<"2021-01-01")
setkey(hosp, RINPERSOON)

## Number of unique hospitalizations in dataset.
Totalpop <- nrow(hosp) #

## Information about mean/sd and median/IQR age in population.
Age_info_mean <- mean(hosp$age)
Age_info_sd <- sd(hosp$age)
Age_info_median <- median(hosp$age)
Age_info_iqr1 <- quantile(hosp$age, 1/4)
Age_info_iqr3 <- quantile(hosp$age, 3/4)

# Make agecat a factor and order the levels.
hosp[, fac_agecat := factor(agecat, levels = c("[0,10)", "[10,20)", "[20,30)", 
                                               "[30,40)", "[40,50)", "[50,60)",
                                               "[60,70)", "[70,80)", "[80,Inf)"))]
hosp[, fac_NLriskgroup := factor(NLriskgroup, levels = c("hoog", "medium", "laag"))]
hosp[, fac_ECDCriskgroup := factor(ECDCriskgroup, levels = c("hoog", "medium", "laag"))]

# Create tables underlying of figures for Stratification population for age and risk group.
NLriskgroups2020 <- hosp %>% 
  group_by(fac_NLriskgroup, fac_agecat) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_NLriskgroup, fac_agecat, fill = list(n = 0))

NLriskgroups2020_1 <- NLriskgroups2020 %>% 
  pivot_wider(id_cols = fac_agecat, names_from = fac_NLriskgroup, values_from = n)

ECDCriskgroups2020 <- hosp %>% 
  group_by(fac_ECDCriskgroup, fac_agecat) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_ECDCriskgroup, fac_agecat, fill = list(n = 0))

ECDCriskgroups2020_1 <- ECDCriskgroups2020 %>% 
  pivot_wider(id_cols = fac_agecat, names_from = fac_ECDCriskgroup, values_from = n)

# Create output underlying heatmaps.
Heatmap2020 <- hosp %>% 
  group_by(fac_NLriskgroup, fac_ECDCriskgroup) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_NLriskgroup, fac_ECDCriskgroup, fill = list(n = 0))


### Save output in excel file 
# Add worksheet (=tabblad)
addWorksheet(wb = wb, sheetName = "Hospitalizations_sens")
# Write commentary about the output.
text <- "Sfig 6 Stratification COVID-19 hospitalizations for COVID-19 risk based on chronic conditions"
writeData(wb = wb, sheet = "Hospitalizations_sens", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Hospitalizations_sens", x = "Mean age", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations_sens", x = Age_info_mean, startCol = 2, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations_sens", x = "Standard Deviation age", startCol = 3, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations_sens", x = Age_info_sd, startCol = 4, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations_sens", x = "Median age", startCol = 5, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations_sens", x = Age_info_median, startCol = 6, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations_sens", x = "IQR1 age", startCol = 7, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations_sens", x = Age_info_iqr1, startCol = 8, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations_sens", x = "IQR3 age", startCol = 9, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations_sens", x = Age_info_iqr3, startCol = 10, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations_sens", x = "Total Hosp", startCol = 11, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations_sens", x = nrow(hosp), startCol = 12, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations_sens", x = "Dutch risk classification", startCol = 1, startRow = 4)
writeData(wb = wb, sheet = "Hospitalizations_sens", x = "ECDC risk classification", startCol = 6, startRow = 4)
writeData(wb = wb, sheet = "Hospitalizations_sens", x = "Heatmap Dutch/ECDC classification", startCol = 11, startRow = 4)
# Add output with Hospitalizations_sens to workbook.
writeData(wb = wb, sheet = "Hospitalizations_sens", x = NLriskgroups2020_1, startCol = 1, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "Hospitalizations_sens", x = ECDCriskgroups2020_1, startCol = 6, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "Hospitalizations_sens", x = Heatmap2020, startCol = 11, startRow = 5, colNames = T)


### Compare performance classification in predicting severe COVID-19
pop2020 <- fread("H:/9520/Data/RiskGroups2020MED_sens5YP.csv") %>%
  select(RINPERSOON, contains("riskgroup"))

Hosp <- hosp %>% arrange(opndat) %>% select(RINPERSOON, opndat)
BaselineHosp = right_join(pop2020, Hosp, by="RINPERSOON") 

## Cumulative incidence
addWorksheet(wb = wb, sheetName = "Hospitalizations cumminc_sens")
text <- "Stab 4 Overview hospitalizations and deaths due to COVID-19. Defined at january 1, 2020. Only first event."
writeData(wb = wb, sheet = "Hospitalizations cumminc_sens", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Hospitalizations cumminc_sens", x = "Cumm incidence Hospitalized - National classification", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "Hospitalizations cumminc_sens", x =  addmargins(table(BaselineHosp$NLriskgroup)), startCol = 1, startRow = 3)
writeData(wb = wb, sheet = "Hospitalizations cumminc_sens", x = "Cumm incidence Hospitalized - EU classification", startCol = 1, startRow = 9)
writeData(wb = wb, sheet = "Hospitalizations cumminc_sens", x = addmargins(table(BaselineHosp$ECDCriskgroup)), startCol = 1, startRow = 10, colNames = T)

## Accuracy and discrimination power of classifications 
pop2020 <- fread("H:/9520/Data/RiskGroups2020MED_sens2YP.csv") %>% select(RINPERSOON, contains("riskgroup"))

Hosp <- hosp %>% arrange(opndat) %>% distinct(RINPERSOON, .keep_all=T) %>% select(RINPERSOON, opndat)
BaselineHosp = left_join(pop2020, Hosp, by="RINPERSOON") %>%
  mutate(Hosp = ifelse(is.na(as.numeric(opndat)), 0, 1),
         NLriskgroup = factor(as.character(NLriskgroup), levels=c("laag", "medium", "hoog")),
         ECDCriskgroup = factor(as.character(ECDCriskgroup), levels=c("laag", "medium", "hoog")))

model1 <- glm(Hosp ~ NLriskgroup, data=BaselineHosp)
model2 <- glm(Hosp ~ ECDCriskgroup, data=BaselineHosp)

predmodel1 <- predict(model1, type="response", newdata=BaselineHosp)
predmodel2 <- predict(model2, type="response", newdata=BaselineHosp)
predmodels = cbind(BaselineHosp, predmodel1, predmodel2)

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

#AUC
library(pROC)
roc_n <- pROC::roc(BaselineHosp$Hosp, predict(model1, type="response"))
roc_eu <- pROC::roc(BaselineHosp$Hosp, predict(model2, type="response"))
roctest_class = roc.test(roc_n, roc_eu, method="delong")


crosstableclass = BaselineHosp %>%
  mutate(Morbidity_NL_HM = as.factor(ifelse(NLriskgroup=="hoog" | NLriskgroup=="medium", "Positive", "Negative")),
         Morbidity_EU_HM = as.factor(ifelse(ECDCriskgroup=="hoog" | ECDCriskgroup=="medium", "Positive", "Negative")),
         Hosp = as.factor(ifelse(Hosp==1, "Positive", "Negative")))
conf_n = caret::confusionMatrix(data=crosstableclass$Morbidity_NL_HM, reference=crosstableclass$Hosp, positive="Positive")
conf_eu = caret::confusionMatrix(data=crosstableclass$Morbidity_EU_HM, reference=crosstableclass$Hosp, positive="Positive")

addWorksheet(wb = wb, sheetName = "Hosp Accuracy_discr_sens")
text <- "Tab 2 Overview accuracy and descrimination power - hospitalizations due to COVID-19."
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x = "Brier score / MSE (SD) ", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x =  paste("National Classification:", mean(predmodels$se1), "; SD:", sd(predmodels$se1), "\n"), startCol = 1, startRow = 3)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x =  paste("ECDC-based Classification:", mean(predmodels$se2), "; SD:", sd(predmodels$se2), "\n"), startCol = 1, startRow = 4)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x =  paste("p-value (wilcoxon) = ", wilcox_class$p.value, "\n"), startCol = 1, startRow = 5) #print(wilcox_class)

writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x = "AUC", startCol = 1, startRow = 7)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x =  paste("National Classification:", auc(roc_n), "\n"), startCol = 1, startRow = 8)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x =  paste("ECDC-based Classification:", auc(roc_eu), "\n"), startCol = 1, startRow = 9)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x =  paste("p-value (DeLong) = ", roctest_class$p.value, "\n"), startCol = 1, startRow = 10)

writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x = "Sens, Spec, PPV, NPV", startCol = 1, startRow = 12)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x =  paste("National Classification:"), startCol = 1, startRow = 13)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x = "Sens", startCol = 1, startRow = 14)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x = "Spec", startCol = 1, startRow = 15)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x = "PPV", startCol = 1, startRow = 16)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x = "NPV", startCol = 1, startRow = 17)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x =  conf_n$byClass %>% head(4), startCol = 2, startRow = 14)

writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x =  paste("ECDC-based Classification:"), startCol = 4, startRow = 13)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x = "Sens", startCol = 4, startRow = 14)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x = "Spec", startCol = 4, startRow = 15)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x = "PPV", startCol = 4, startRow = 16)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x = "NPV", startCol = 4, startRow = 17)
writeData(wb = wb, sheet = "Hosp Accuracy_discr_sens", x =  conf_eu$byClass %>% head(4), startCol = 5, startRow = 14)

#Save all results
saveWorkbook(wb, "Results/Results Hosp 2020.xlsx", overwrite = T)

###### End ###### 