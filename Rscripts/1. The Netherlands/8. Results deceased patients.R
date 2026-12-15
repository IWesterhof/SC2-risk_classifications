###############################################################################
# Manuscript:  Medical risk classification for severe COVID-19 based on chronic 
#           medical conditions: comparative analysis of classifications, 
#           by I. Westerhof et al.
# Code:     Results Deceased patients
# Author:   A.R. de Boer and I. Westerhof 
# R-version: 4.4.3
###############################################################################

# 1. Load packages
library(data.table)
library(ggplot2)
library(openxlsx)
library(tidyverse)

#2.  Load data cohort 
setwd("H:/9520")
mort <- fread("Data/RiskGroups_Covidmort.csv")
mort <- mort %>% select(RINPERSOON, age, agecat,
                        contains(c("dat", "ECDC_", "NLHoog_", "NLMed_", "riskgroup"))) %>%
  mutate(agecat = ifelse(age>= 80, "[80,Inf)", agecat ))%>%
  mutate(agecat = ifelse(age<10, "[0,10)", agecat ))

# 3. Create output for Table/Figure with number of individuals stratified for 
# risk category and age category 
## Information about mean/sd and median/IQR age in population.
Age_info_mean <- mean(mort$age)
Age_info_sd <- sd(mort$age)
Age_info_median <- median(mort$age)
Age_info_iqr1 <- quantile(mort$age, 1/4)
Age_info_iqr3 <- quantile(mort$age, 3/4)

# Figure 3 and 4. 
# Figure 3. Discordance in assigning risk status to individuals between the 
# ECDC-based and national classifications in the A-B) general population, C-D) 
# hospitalized population, and E-F) deceased population. The discordance between 
# the ECDC-based and each national classification was calculated as the proportion 
# of the general populations with a different risk status (off-diagonal 
# elements). Concordance is the proportion of the population classified into the 
# same risk group (diagonal elements). Since every individual belongs to one of 
# the risk groups, the elements of the matrix plots add up to 100%. 
# Figure 4. Classification of the hospitalized and deceased population by risk 
# for severe COVID-19. Population shown as absolute numbers (top) and 
# proportions (bottom) classified by age and risk for severe COVID-19 due to 
# chronic medical condition categories in the A-B and ) national and C-D) 
# ECDC-based classifications. Panels B and D do not show age group 0-9 due to low 
# numbers. Grey bars indicate moderate and high risk together due to low numbers.

# Make agecat a factor and order the levels.
mort[, fac_agecat := factor(agecat, levels = c("[0,10)", "[10,20)", "[20,30)", "[30,40)", "[40,50)", "[50,60)", "[60,70)", "[70,80)", "[80,Inf)"))]
mort[, fac_NLriskgroup := factor(NLriskgroup, levels = c("hoog", "medium", "laag"))]
mort[, fac_ECDCriskgroup := factor(ECDCriskgroup, levels = c("hoog", "medium", "laag"))]

# Create tables underlying of figures for Stratification population for age and risk group.
NLriskgroups2020 <- mort %>% 
  group_by(fac_NLriskgroup, fac_agecat) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_NLriskgroup, fac_agecat, fill = list(n = 0))

NLriskgroups2020_1 <- NLriskgroups2020 %>% 
  pivot_wider(id_cols = fac_agecat, names_from = fac_NLriskgroup, values_from = n)

ECDCriskgroups2020 <- mort %>% 
  group_by(fac_ECDCriskgroup, fac_agecat) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_ECDCriskgroup, fac_agecat, fill = list(n = 0))

ECDCriskgroups2020_1 <- ECDCriskgroups2020 %>% 
  pivot_wider(id_cols = fac_agecat, names_from = fac_ECDCriskgroup, values_from = n)

# Create output underlying heatmaps.
Heatmap2020 <- mort %>% 
  group_by(fac_NLriskgroup, fac_ECDCriskgroup) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_NLriskgroup, fac_ECDCriskgroup, fill = list(n = 0))


### Save output in excel file ###
#################################
# Create Workbook (= excel file)
wb <- createWorkbook()
# Add worksheet (=tabblad)
addWorksheet(wb = wb, sheetName = "Mortality")
# Write commentary about the output.
text <- "Figure 3 and 4 Stratification COVID-19 mortality for COVID-19 risk based on chronic conditions"
writeData(wb = wb, sheet = "Mortality", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Mortality", x = "Mean age", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "Mortality", x = Age_info_mean, startCol = 2, startRow = 2)
writeData(wb = wb, sheet = "Mortality", x = "Standard Deviation age", startCol = 3, startRow = 2)
writeData(wb = wb, sheet = "Mortality", x = Age_info_sd, startCol = 4, startRow = 2)
writeData(wb = wb, sheet = "Mortality", x = "Median age", startCol = 5, startRow = 2)
writeData(wb = wb, sheet = "Mortality", x = Age_info_median, startCol = 6, startRow = 2)
writeData(wb = wb, sheet = "Mortality", x = "IQR1 age", startCol = 7, startRow = 2)
writeData(wb = wb, sheet = "Mortality", x = Age_info_iqr1, startCol = 8, startRow = 2)
writeData(wb = wb, sheet = "Mortality", x = "IQR3 age", startCol = 9, startRow = 2)
writeData(wb = wb, sheet = "Mortality", x = Age_info_iqr3, startCol = 10, startRow = 2)
writeData(wb = wb, sheet = "Mortality", x = "Total Deceased", startCol = 11, startRow = 2)
writeData(wb = wb, sheet = "Mortality", x = nrow(mort), startCol = 12, startRow = 2)
writeData(wb = wb, sheet = "Mortality", x = "Dutch risk classification", startCol = 1, startRow = 4)
writeData(wb = wb, sheet = "Mortality", x = "ECDC risk classification", startCol = 6, startRow = 4)
writeData(wb = wb, sheet = "Mortality", x = "Heatmap Dutch/ECDC classification", startCol = 11, startRow = 4)
# Add output with hospitalizations to workbook.
writeData(wb = wb, sheet = "Mortality", x = NLriskgroups2020_1, startCol = 1, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "Mortality", x = ECDCriskgroups2020_1, startCol = 6, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "Mortality", x = Heatmap2020, startCol = 11, startRow = 5, colNames = T)






### Compare performance classification in predicting severe COVID-19
pop2020 <- fread("H:/9520/Data/RiskGroups2020MED.csv") %>% select(RINPERSOON, contains("riskgroup"))

Mort <- mort %>% arrange(opndat) %>% select(RINPERSOON, opndat)
BaselineMort = right_join(pop2020, Mort, by="RINPERSOON") 

## Cumulative incidence

addWorksheet(wb = wb, sheetName = "Cumm Incidence Deceased")
text <- "Overview deaths due to COVID-19. Defined at january 1, 2020. Only first event."
writeData(wb = wb, sheet = "Cumm Incidence Deceased", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Cumm Incidence Deceased", x = "Cumm incidence Cumm Incidence Deceased - National classification", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "Cumm Incidence Deceased", x =  addmargins(table(BaselineMort$NLriskgroup)), startCol = 1, startRow = 3)
writeData(wb = wb, sheet = "Cumm Incidence Deceased", x = "Cumm incidence Hospitalized - EU classification", startCol = 1, startRow = 9)
writeData(wb = wb, sheet = "Cumm Incidence Deceased", x = addmargins(table(BaselineMort$ECDCriskgroup)), startCol = 1, startRow = 10, colNames = T)




## Table 2: Performance and accuracy of COVID-19 classifications for severe 
# COVID-19 for all ages, ages <65 and <60 years and sensitivity analyses. 
Mort <- mort %>% arrange(opndat) %>% distinct(RINPERSOON, .keep_all=T) %>% select(RINPERSOON, opndat)
BaselineMort = left_join(pop2020, Mort, by="RINPERSOON") %>%
  mutate(Mort = ifelse(is.na(as.numeric(opndat)), 0, 1),
         NLriskgroup = factor(as.character(NLriskgroup), levels=c("laag", "medium", "hoog")),
         ECDCriskgroup = factor(as.character(ECDCriskgroup), levels=c("laag", "medium", "hoog")))

model1 <- glm(Mort ~ NLriskgroup, data=BaselineMort)
model2 <- glm(Mort ~ ECDCriskgroup, data=BaselineMort)

predmodel1 <- predict(model1, type="response", newdata=BaselineMort)
predmodel2 <- predict(model2, type="response", newdata=BaselineMort)
predmodels = cbind(BaselineMort, predmodel1, predmodel2)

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


#AUC
library(pROC)
roc_n <- pROC::roc(BaselineMort$Mort, predict(model1, type="response"))
roc_eu <- pROC::roc(BaselineMort$Mort, predict(model2, type="response"))
roctest_class = roc.test(roc_n, roc_eu, method="delong")


crosstableclass = BaselineMort %>%
  mutate(Morbidity_NL_HM = as.factor(ifelse(NLriskgroup=="hoog" | NLriskgroup=="medium", "Positive", "Negative")),
         Morbidity_EU_HM = as.factor(ifelse(ECDCriskgroup=="hoog" | ECDCriskgroup=="medium", "Positive", "Negative")),
         Mort = as.factor(ifelse(Mort==1, "Positive", "Negative")))
conf_n = caret::confusionMatrix(data=crosstableclass$Morbidity_NL_HM, reference=crosstableclass$Mort, positive="Positive")
conf_eu = caret::confusionMatrix(data=crosstableclass$Morbidity_EU_HM, reference=crosstableclass$Mort, positive="Positive")



addWorksheet(wb = wb, sheetName = "Deceased AccuracyDescr")
text <- "Overview accuracy and descrimination power - Deceased due to COVID-19."
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x = "Brier score / MSE (SD) ", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x =  paste("National Classification:", mean(predmodels$se1), "; SD:", sd(predmodels$se1), "\n"), startCol = 1, startRow = 3)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x =  paste("ECDC-based Classification:", mean(predmodels$se2), "; SD:", sd(predmodels$se2), "\n"), startCol = 1, startRow = 4)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x =  paste("p-value (wilcoxon) =", wilcox_class), startCol = 1, startRow = 5) #print(wilcox_class)

writeData(wb = wb, sheet = "Deceased AccuracyDescr", x = "AUC", startCol = 1, startRow = 7)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x =  paste("National Classification:", auc(roc_n), "\n"), startCol = 1, startRow = 8)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x =  paste("ECDC-based Classification:", auc(roc_eu), "\n"), startCol = 1, startRow = 9)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x =  paste("p-value (DeLong) = ", roctest_class$p.value, "\n"), startCol = 1, startRow = 10)

writeData(wb = wb, sheet = "Deceased AccuracyDescr", x = "Sens, Spec, PPV, NPV", startCol = 1, startRow = 12)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x =  paste("National Classification:"), startCol = 1, startRow = 13)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x = "Sens", startCol = 1, startRow = 14)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x = "Spec", startCol = 1, startRow = 15)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x = "PPV", startCol = 1, startRow = 16)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x = "NPV", startCol = 1, startRow = 17)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x =  conf_n$byClass %>% head(4), startCol = 2, startRow = 14)

writeData(wb = wb, sheet = "Deceased AccuracyDescr", x =  paste("ECDC-based Classification:"), startCol = 1, startRow = 13)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x = "Sens", startCol = 4, startRow = 14)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x = "Spec", startCol = 4, startRow = 15)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x = "PPV", startCol = 4, startRow = 16)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x = "NPV", startCol = 4, startRow = 17)
writeData(wb = wb, sheet = "Deceased AccuracyDescr", x =  conf_eu$byClass %>% head(4), startCol = 5, startRow = 14)


# Supplement #### 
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
                                                                                                    ifelse(name=="NLMed_nier", "Kidney disease (MR)", 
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
                                                                                                                                                                                                                           ifelse(name=="ECDC_ren", "Renal disease (MR)", 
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

### Upset plot Deceased population - NL
upset_data = mort  %>%
  select(RINPERSOON, ECDCriskgroup, NLriskgroup,
         contains(c("NLHoog_", "NLMed_")))  %>% 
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
  ungroup() %>% 
  select(-RINPERSOON) 
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data),
              keep.order=F, 
              order.by = "freq", 
              set_size.show = T, #show.numbers = "no",
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10, mb.ratio = c(0.3, 0.7), text.scale = c(1,1,1,1,1,0.85),
              set_size.scale_max = 900)   
plot + grid.text(label = "The Netherlands, National classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNL_NL = grid.grab()

### Discordance between classifications - ECDC
upset_data = mort  %>%
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("ECDC_")))  %>% 
  mutate(ECDC_neur = ifelse(ECDC_cva==1, 1, ECDC_neur)) %>% select(-ECDC_cva) %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), names_to="name", values_to = "value") %>% 
  filter(value==1)%>%   select(-ECDCriskgroup, -NLriskgroup) %>%
  disease_names() %>% distinct() %>% 
  filter(!name=="Tuberculosis (MR)") %>%
  mutate(name = pad_right(name)) %>% 
  group_by(RINPERSOON) %>%   pivot_wider(names_from = name, values_from = value, values_fill = list(value=0)) %>% 
  ungroup() %>%  select(-RINPERSOON) 
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data),
              keep.order=F, order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "", #show.numbers = "no",
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10, mb.ratio = c(0.3, 0.7),
              set_size.scale_max = 900) 
plot + grid.text(label = "The Netherlands, ECDC-based classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNL_EU = grid.grab()

UPSETNL = cowplot::plot_grid(UpsetNL_NL, UpsetNL_EU, ncol=1, align = 'v', labels=c("A", "C")); UPSETNL
ggsave("Results/Suppl. Fig 5 mort population.pdf", UPSETNL, width = 18, height = 20, units = "cm", dpi = 320, limitsize = FALSE)

### Save related numbers in excel file 
Populationsize = mort  %>% summarise(n()); Populationsize
ECDC_overview = mort %>%
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("ECDC_")))  %>% 
  mutate(ECDC_neur = ifelse(ECDC_cva==1, 1, ECDC_neur)) %>% select(-ECDC_cva) %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), names_to="name", values_to = "value") %>% 
  filter(value==1)%>%   select(-ECDCriskgroup, -NLriskgroup) %>%  disease_names()  %>% 
  group_by(name) %>% summarise(n=n(), Prop =  as.numeric(n()/Populationsize*100)) %>% as.data.frame()
NL_overview = mort  %>% 
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("NLHoog_", "NLMed_")))  %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), names_to="name", values_to = "value") %>% 
  filter(value==1)%>%   select(-ECDCriskgroup, -NLriskgroup) %>%
  disease_names() %>% distinct() %>% 
  filter(!(grepl("NLMed_beentrans|NLHoog_med|NLMed_med", name))) %>% 
  group_by(name) %>% summarise(n=n(), Prop =  as.numeric(n()/Populationsize*100)) %>% as.data.frame()


# Add worksheet (=tabblad)
addWorksheet(wb = wb, sheetName = "Sfig 2 Upset Deceased")
# Write commentary about the output.
text <- "Sfig 2 Overview of chronic conditions in Deceased population; Dutch and ECDC-based classification"
writeData(wb = wb, sheet = "Sfig 2 Upset Deceased", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Sfig 2 Upset Deceased", x = "Total n population = ", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "Sfig 2 Upset Deceased", x = Populationsize$`n()`, startCol = 2, startRow = 2)
writeData(wb = wb, sheet = "Sfig 2 Upset Deceased", x = "Dutch risk classification", startCol = 1, startRow = 4)
writeData(wb = wb, sheet = "Sfig 2 Upset Deceased", x = NL_overview, startCol = 1, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "Sfig 2 Upset Deceased", x = "ECDC risk classification", startCol = 1, startRow = 22)
writeData(wb = wb, sheet = "Sfig 2 Upset Deceased", x = ECDC_overview, startCol = 1, startRow = 23, colNames = T)# Save the workbook.





### Upset plot Discordant Deceased population - NL  
upset_data = mort  %>% filter(ECDCriskgroup != NLriskgroup) %>%
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("NLHoog_", "NLMed_")))  %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), names_to="name", values_to = "value") %>% 
  filter(value==1 & !name=="NLHoog_dial")%>%   select(-ECDCriskgroup, -NLriskgroup) %>%
  disease_names() %>% distinct() %>% 
  filter(!(grepl("Neurological disorder|HIV|Kidney disease (HR)", name))) %>% 
  mutate(name = pad_right(name)) %>% 
  group_by(RINPERSOON) %>%   pivot_wider(names_from = name, values_from = value, values_fill = list(value=0)) %>% 
  ungroup() %>%  select(-RINPERSOON) 
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data),
              keep.order=F, order.by = "freq", set_size.show = T, #show.numbers = "no",
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "",
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10, mb.ratio = c(0.3, 0.7), text.scale = c(1,1,1,1,1,0.85),
              set_size.scale_max = 600)   
plot + grid.text(label = "The Netherlands, National classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNL_NL = grid.grab()

### Discordance between classifications - ECDC
upset_data = mort  %>% filter(ECDCriskgroup != NLriskgroup) %>%
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("ECDC_")))  %>% 
  mutate(ECDC_neur = ifelse(ECDC_cva==1, 1, ECDC_neur)) %>% select(-ECDC_cva) %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), names_to="name", values_to = "value") %>% 
  filter(value==1)%>%   select(-ECDCriskgroup, -NLriskgroup) %>%
  disease_names() %>% distinct() %>% 
  filter(!(grepl("Tuber|Immunodef", name))) %>% 
  mutate(name = pad_right(name)) %>% 
  group_by(RINPERSOON) %>%   pivot_wider(names_from = name, values_from = value, values_fill = list(value=0)) %>% 
  ungroup() %>%  select(-RINPERSOON) 
upset_data = as.data.frame(upset_data)
UpSetR::upset(upset_data, sets = colnames(upset_data),
              keep.order=F, order.by = "freq", set_size.show = T,
              mainbar.y.label = "Combinations of\nchronic conditions", sets.x.label = "", #show.numbers = "no",
              #     sets.bar.color = c(), # "darkorange2" for high risk,"darkblue" for moderate risk)
              nintersects = 10, mb.ratio = c(0.3, 0.7),
          set_size.scale_max = 900) 
plot + grid.text(label = "The Netherlands, ECDC-based classification", x = 0.06, y = .965, just = "left", gp = gpar(fontsize = 8))
grid.edit('arrange', name = 'arrange2'); UpsetNL_EU = grid.grab()

UPSETNL = cowplot::plot_grid(UpsetNL_NL, UpsetNL_EU, ncol=1, align = 'v', labels=c("A", "C")); UPSETNL
ggsave("Results/Suppl. Fig 5 Discordant mort population.pdf", UPSETNL, width = 18, height = 20, units = "cm", dpi = 320, limitsize = FALSE)

### Save related numbers in excel file 
Populationsize = mort  %>% filter(ECDCriskgroup != NLriskgroup) %>% summarise(n()); Populationsize
ECDC_overview = mort  %>% filter(ECDCriskgroup != NLriskgroup) %>%
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("ECDC_")))  %>% 
  mutate(ECDC_neur = ifelse(ECDC_cva==1, 1, ECDC_neur)) %>% select(-ECDC_cva) %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), names_to="name", values_to = "value") %>% 
  filter(value==1)%>%   select(-ECDCriskgroup, -NLriskgroup) %>%  disease_names()  %>% 
  group_by(name) %>% summarise(n=n(), Prop =  as.numeric(n()/Populationsize*100)) %>% as.data.frame()
NL_overview = mort  %>% filter(ECDCriskgroup != NLriskgroup) %>%
  select(RINPERSOON, ECDCriskgroup, NLriskgroup, contains(c("NLHoog_", "NLMed_")))  %>% 
  pivot_longer(!c(RINPERSOON, ECDCriskgroup, NLriskgroup), names_to="name", values_to = "value") %>% 
  filter(value==1)%>%   select(-ECDCriskgroup, -NLriskgroup) %>%
  disease_names() %>% distinct() %>% 
  filter(!(grepl("NLMed_beentrans|NLHoog_med|NLMed_med", name))) %>% 
  group_by(name) %>% summarise(n=n(), Prop =  as.numeric(n()/Populationsize*100)) %>% as.data.frame()


# Add worksheet (=tabblad)
addWorksheet(wb = wb, sheetName = "Sfig 3 Disc deceased")
# Write commentary about the output.
text <- "Overview of chronic conditions in Deceased population with discordance between Dutch and ECDC-based classification"
writeData(wb = wb, sheet = "Sfig 3 Disc deceased", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Sfig 3 Disc deceased", x = "Total n population = ", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "Sfig 3 Disc deceased", x = Populationsize$`n()`, startCol = 2, startRow = 2)
writeData(wb = wb, sheet = "Sfig 3 Disc deceased", x = "Dutch risk classification", startCol = 1, startRow = 4)
writeData(wb = wb, sheet = "Sfig 3 Disc deceased", x = NL_overview, startCol = 1, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "Sfig 3 Disc deceased", x = "ECDC risk classification", startCol = 1, startRow = 22)
writeData(wb = wb, sheet = "Sfig 3 Disc deceased", x = ECDC_overview, startCol = 1, startRow = 23, colNames = T)# Save the workbook.

# Supplementary Figure 4.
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
Heatmap2020_Sfig4 <- mort %>% 
  group_by(fac_NLriskgroup, fac_NOriskgroup) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_NLriskgroup, fac_NOriskgroup, fill = list(n = 0))


#Supplementary Table 5
#Supplementary Table 5: Performance of national COVID-19 classifications for 
# severe COVID-19 within the Netherlands and Norway. P-values were adjusted for 
# multiple testing using the Bonferroni-correction. Values of p<0.0125 were 
# considered statistically significant. 
Mort <- mort %>% arrange(opndat) %>% distinct(RINPERSOON, .keep_all=T) %>% select(RINPERSOON, opndat)
BaselineMort = left_join(pop2020, Mort, by="RINPERSOON") %>%
  mutate(Mort = ifelse(is.na(as.numeric(opndat)), 0, 1),
         NLriskgroup = factor(as.character(NLriskgroup), levels=c("laag", "medium", "hoog")),
         NOriskgroup = factor(as.character(NOriskgroup), levels=c("laag", "medium", "hoog")))

model1 <- glm(Mort ~ NLriskgroup, data=BaselineMort)
model2 <- glm(Mort ~ NOriskgroup, data=BaselineMort)

predmodel1 <- predict(model1, type="response", newdata=BaselineMort)
predmodel2 <- predict(model2, type="response", newdata=BaselineMort)
predmodels = cbind(BaselineMort, predmodel1, predmodel2)

predmodels = predmodels %>%
  mutate(Mort = as.numeric(Mort), 
         brier1 = ((predmodels$predmodel1 - predmodels$Mort)^2),
         brier2 = ((predmodels$predmodel2 - predmodels$Mort)^2))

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
roc_nl <- pROC::roc(BaselineMort$Mort, predict(model1, type="response"))
roc_no <- pROC::roc(BaselineMort$Mort, predict(model2, type="response"))
roctest_class = roc.test(roc_nl, roc_no, method="delong")


crosstableclass = BaselineMort %>%
  mutate(Morbidity_NL_HM = as.factor(ifelse(NLriskgroup=="hoog" | NLriskgroup=="medium", "Positive", "Negative")),
         Morbidity_NO_HM = as.factor(ifelse(NOriskgroup=="hoog" | NOriskgroup=="medium", "Positive", "Negative")),
         Mort = as.factor(ifelse(Mort==1, "Positive", "Negative")))
conf_nl = caret::confusionMatrix(data=crosstableclass$Morbidity_NL_HM, reference=crosstableclass$Mort, positive="Positive")
conf_no = caret::confusionMatrix(data=crosstableclass$Morbidity_NO_HM, reference=crosstableclass$Mort, positive="Positive")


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


# Supplementary Figure 6. Discordance in assigning risk status to individuals
# between the ECDC-based and national classifications in the A-B) general 
# population, C-D) hospitalized population, and E-F) deceased population using 
# a 5-year look-back period (sensitivity analyses). The discordance between the 
# ECDC-based and each national classification was calculated as the proportion of 
# the general populations with a different risk status (off-diagonal elements). 
# Concordance is the proportion of the population classified into the same risk 
# group (diagonal elements). Since every individual belongs to one of the risk 
# groups, the elements of the matrix plots add up to 100%. 

mort <- fread("Data/RiskGroups_Covidmort_sens5YP.csv")
mort <- mort %>% select(RINPERSOON, age, agecat, contains(c("dat", "ECDC_", "NLHoog_", "NLMed_", "riskgroup"))) %>%
  mutate(agecat = ifelse(age>= 80, "[80,Inf)", agecat ))%>%
  mutate(agecat = ifelse(age<10, "[0,10)", agecat ))

## Information about mean/sd and median/IQR age in population.
Age_info_mean <- mean(mort$age)
Age_info_sd <- sd(mort$age)
Age_info_median <- median(mort$age)
Age_info_iqr1 <- quantile(mort$age, 1/4)
Age_info_iqr3 <- quantile(mort$age, 3/4)

# Make agecat a factor and order the levels.
mort[, fac_agecat := factor(agecat, levels = c("[0,10)", "[10,20)", "[20,30)", "[30,40)", "[40,50)", "[50,60)", "[60,70)", "[70,80)", "[80,Inf)"))]
mort[, fac_NLriskgroup := factor(NLriskgroup, levels = c("hoog", "medium", "laag"))]
mort[, fac_ECDCriskgroup := factor(ECDCriskgroup, levels = c("hoog", "medium", "laag"))]

# Create tables underlying of figures for Stratification population for age and risk group.
NLriskgroups2020 <- mort %>% 
  group_by(fac_NLriskgroup, fac_agecat) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_NLriskgroup, fac_agecat, fill = list(n = 0))

NLriskgroups2020_1 <- NLriskgroups2020 %>% 
  pivot_wider(id_cols = fac_agecat, names_from = fac_NLriskgroup, values_from = n)

ECDCriskgroups2020 <- mort %>% 
  group_by(fac_ECDCriskgroup, fac_agecat) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_ECDCriskgroup, fac_agecat, fill = list(n = 0))

ECDCriskgroups2020_1 <- ECDCriskgroups2020 %>% 
  pivot_wider(id_cols = fac_agecat, names_from = fac_ECDCriskgroup, values_from = n)

# Create output underlying heatmaps.
Heatmap2020 <- mort %>% 
  group_by(fac_NLriskgroup, fac_ECDCriskgroup) %>% 
  summarise(n=n(), .groups = "drop") %>% 
  complete(fac_NLriskgroup, fac_ECDCriskgroup, fill = list(n = 0))

# Add worksheet (=tabblad)
addWorksheet(wb = wb, sheetName = "Mortality_sens")
# Write commentary about the output.
text <- "Sfig 6 Stratification COVID-19 mortality for COVID-19 risk based on chronic conditions"
writeData(wb = wb, sheet = "Mortality_sens", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Mortality_sens", x = "Mean age", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "Mortality_sens", x = Age_info_mean, startCol = 2, startRow = 2)
writeData(wb = wb, sheet = "Mortality_sens", x = "Standard Deviation age", startCol = 3, startRow = 2)
writeData(wb = wb, sheet = "Mortality_sens", x = Age_info_sd, startCol = 4, startRow = 2)
writeData(wb = wb, sheet = "Mortality_sens", x = "Median age", startCol = 5, startRow = 2)
writeData(wb = wb, sheet = "Mortality_sens", x = Age_info_median, startCol = 6, startRow = 2)
writeData(wb = wb, sheet = "Mortality_sens", x = "IQR1 age", startCol = 7, startRow = 2)
writeData(wb = wb, sheet = "Mortality_sens", x = Age_info_iqr1, startCol = 8, startRow = 2)
writeData(wb = wb, sheet = "Mortality_sens", x = "IQR3 age", startCol = 9, startRow = 2)
writeData(wb = wb, sheet = "Mortality_sens", x = Age_info_iqr3, startCol = 10, startRow = 2)
writeData(wb = wb, sheet = "Mortality_sens", x = "Total Deceased", startCol = 11, startRow = 2)
writeData(wb = wb, sheet = "Mortality_sens", x = nrow(mort), startCol = 12, startRow = 2)
writeData(wb = wb, sheet = "Mortality_sens", x = "Dutch risk classification", startCol = 1, startRow = 4)
writeData(wb = wb, sheet = "Mortality_sens", x = "ECDC risk classification", startCol = 6, startRow = 4)
writeData(wb = wb, sheet = "Mortality_sens", x = "Heatmap Dutch/ECDC classification", startCol = 11, startRow = 4)
# Add output with hospitalizations to workbook.
writeData(wb = wb, sheet = "Mortality_sens", x = NLriskgroups2020_1, startCol = 1, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "Mortality_sens", x = ECDCriskgroups2020_1, startCol = 6, startRow = 5, colNames = T)
writeData(wb = wb, sheet = "Mortality_sens", x = Heatmap2020, startCol = 11, startRow = 5, colNames = T)




### Compare performance classification in predicting severe COVID-19
pop2020 <- fread("H:/9520/Data/RiskGroups2020MED_sens2YP.csv") %>% select(RINPERSOON, contains("riskgroup"))

Mort <- mort %>% arrange(opndat) %>% select(RINPERSOON, opndat)
BaselineMort = right_join(pop2020, Mort, by="RINPERSOON") 

## Cumulative incidence
addWorksheet(wb = wb, sheetName = "Cumm Incidence Deceased_sens")
text <- "Overview deaths due to COVID-19. Defined at january 1, 2020. Only first event."
writeData(wb = wb, sheet = "Cumm Incidence Deceased_sens", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Cumm Incidence Deceased_sens", x = "Cumm incidence Cumm Incidence Deceased_sens - National classification", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "Cumm Incidence Deceased_sens", x =  addmargins(table(BaselineMort$NLriskgroup)), startCol = 1, startRow = 3)
writeData(wb = wb, sheet = "Cumm Incidence Deceased_sens", x = "Cumm incidence Hospitalized - EU classification", startCol = 1, startRow = 9)
writeData(wb = wb, sheet = "Cumm Incidence Deceased_sens", x = addmargins(table(BaselineMort$ECDCriskgroup)), startCol = 1, startRow = 10, colNames = T)

## Accuracy and discrimination power of classifications 
Mort <- mort %>% arrange(opndat) %>% distinct(RINPERSOON, .keep_all=T) %>% select(RINPERSOON, opndat)
BaselineMort = left_join(pop2020, Mort, by="RINPERSOON") %>%
  mutate(Mort = ifelse(is.na(as.numeric(opndat)), 0, 1),
         NLriskgroup = factor(as.character(NLriskgroup), levels=c("laag", "medium", "hoog")),
         ECDCriskgroup = factor(as.character(ECDCriskgroup), levels=c("laag", "medium", "hoog")))

model1 <- glm(Mort ~ NLriskgroup, data=BaselineMort)
model2 <- glm(Mort ~ ECDCriskgroup, data=BaselineMort)

predmodel1 <- predict(model1, type="response", newdata=BaselineMort)
predmodel2 <- predict(model2, type="response", newdata=BaselineMort)
predmodels = cbind(BaselineMort, predmodel1, predmodel2)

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

#AUC
library(pROC)
roc_n <- pROC::roc(BaselineMort$Mort, predict(model1, type="response"))
roc_eu <- pROC::roc(BaselineMort$Mort, predict(model2, type="response"))
roctest_class = roc.test(roc_n, roc_eu, method="delong")


crosstableclass = BaselineMort %>%
  mutate(Morbidity_NL_HM = as.factor(ifelse(NLriskgroup=="hoog" | NLriskgroup=="medium", "Positive", "Negative")),
         Morbidity_EU_HM = as.factor(ifelse(ECDCriskgroup=="hoog" | ECDCriskgroup=="medium", "Positive", "Negative")),
         Mort = as.factor(ifelse(Mort==1, "Positive", "Negative")))
conf_n = caret::confusionMatrix(data=crosstableclass$Morbidity_NL_HM, reference=crosstableclass$Mort, positive="Positive")
conf_eu = caret::confusionMatrix(data=crosstableclass$Morbidity_EU_HM, reference=crosstableclass$Mort, positive="Positive")



addWorksheet(wb = wb, sheetName = "Deceased AccuracyDescr_sens")
text <- "Tab 2 Overview accuracy and descrimination power - Deceased due to COVID-19."
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x = text, startCol = 1, startRow = 1)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x = "Brier score / MSE (SD) ", startCol = 1, startRow = 2)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x =  paste("National Classification:", mean(predmodels$se1), "; SD:", sd(predmodels$se1), "\n"), startCol = 1, startRow = 3)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x =  paste("ECDC-based Classification:", mean(predmodels$se2), "; SD:", sd(predmodels$se2), "\n"), startCol = 1, startRow = 4)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x =  paste("p-value (wilcoxon) =", wilcox_class), startCol = 1, startRow = 5) #print(wilcox_class)

writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x = "AUC", startCol = 1, startRow = 7)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x =  paste("National Classification:", auc(roc_n), "\n"), startCol = 1, startRow = 8)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x =  paste("ECDC-based Classification:", auc(roc_eu), "\n"), startCol = 1, startRow = 9)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x =  paste("p-value (DeLong) = ", roctest_class$p.value, "\n"), startCol = 1, startRow = 10)

writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x = "Sens, Spec, PPV, NPV", startCol = 1, startRow = 12)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x =  paste("National Classification:"), startCol = 1, startRow = 13)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x = "Sens", startCol = 1, startRow = 14)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x = "Spec", startCol = 1, startRow = 15)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x = "PPV", startCol = 1, startRow = 16)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x = "NPV", startCol = 1, startRow = 17)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x =  conf_n$byClass %>% head(4), startCol = 2, startRow = 14)

writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x =  paste("ECDC-based Classification:"), startCol = 1, startRow = 13)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x = "Sens", startCol = 4, startRow = 14)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x = "Spec", startCol = 4, startRow = 15)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x = "PPV", startCol = 4, startRow = 16)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x = "NPV", startCol = 4, startRow = 17)
writeData(wb = wb, sheet = "Deceased AccuracyDescr_sens", x =  conf_eu$byClass %>% head(4), startCol = 5, startRow = 14)

saveWorkbook(wb, "Results/Results Deceased 2020.xlsx", overwrite = T)