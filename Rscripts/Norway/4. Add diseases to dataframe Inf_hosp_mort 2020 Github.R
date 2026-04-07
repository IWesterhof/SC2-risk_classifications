################################################

# Project:  Describe COVID-19 disease burden in Norway
# Title:    Add diseases to dataframe
# Author:   Ilse Westerhof

################################################
### Clean enviroment and memory
rm(list=ls()); gc()

### 1. Load packages
library(haven); library(dplyr); library(readxl); library(readr); library(tidyr); library(data.table); library(stringr); library(ggplot2)

### 2. Set work directory
setwd("N:/durable/Ilse/2023")

### 3. Set directory for temp files
tempdir()
Sys.setenv(TMPDIR = "N:\\durable\\Ilse\\2023\\temp")
unlink(tempdir(), recursive = TRUE)
tempdir(check = TRUE)
tempdir()

### Inf_hosp_mort
# filter hosp and mort in 2020
load("N:/durable/Ilse/2023/1. Data_Classifications/Inf_hosp_mort.RData")
Inf_hosp_mort = Inf_hosp_mort %>% filter(ReferenceDate < "2021-01-01" & !(is.na(Hospitalization_start) & is.na(Mortality_Date)))  %>% 
  select(id, Age, ReferenceDate, Hospitalization_start, Mortality_Date); gc() 
Inf_hosp_mortdf = Inf_hosp_mort %>% mutate(Inf_hosp_mort2020 = "Yes") %>% distinct()

load("1. Data_Classifications/DiseasesPPbydiseasewithcodes.RData"); gc()
DiseasesPP = DiseasesPP %>% filter(date<"2021-01-01")
Inf_hosp_mortDiseases <- merge(Inf_hosp_mort, DiseasesPP, by.x="id", by.y="PASIENTLOPENUMMER", all.x=T); gc()

Inf_hosp_mortDiseases$ReferenceDateMIN7 =  as.Date(Inf_hosp_mortDiseases$ReferenceDate)-7; gc() 
Inf_hosp_mortDiseases = Inf_hosp_mortDiseases %>% # remove diseases after 7 days before infection (-1 wk)
  mutate(beforeREFmin7 = ifelse(date<=ReferenceDateMIN7, "Yes", "No")) %>% 
  mutate(beforeREFmin7 = ifelse(is.na(beforeREFmin7), "Keep", beforeREFmin7)) %>% filter(!beforeREFmin7=="No") %>%
  select(-ReferenceDateMIN7, -beforeREFmin7); gc() 

# Step 1: remove all comorbidity records after confirmation infection
Inf_hosp_mortDiseases <- Inf_hosp_mortDiseases %>% 
  mutate(BeforeInfection = ifelse(date<=ReferenceDate, "Yes", "No")) %>%
  filter(BeforeInfection=="Yes" | is.na(BeforeInfection)); gc()

# Step 2: remove all comorbidity recodes more than 5 years before confirmation infection
Inf_hosp_mortDiseasesCancer <- Inf_hosp_mortDiseases %>% 
  mutate(ToolongbeforeInfection = ifelse(as.Date(ReferenceDate)-1825 >= as.Date(date), "Yes", "No")) %>% 
  filter(Morbidity_FHI_HeamatologicalCancer==1) %>%  filter(ToolongbeforeInfection=="No")

# Step 3: Remove all comorbidity recodes more than 1 years before confirmation infection, except for other cancer which should be in the last 6 months (NO class)
Inf_hosp_mortDiseaseslstyear <- Inf_hosp_mortDiseases %>% 
  mutate(ToolongbeforeInfection = ifelse(as.Date(ReferenceDate)-(365+7) >= as.Date(date), "Yes", "No")) %>%
  filter(ToolongbeforeInfection=="No" & is.na(Morbidity_FHI_OtherCancer))

# Step 4: Cancer treatment in past 6 months (NO classification)
Inf_hosp_mortDiseasesCancerless6 <- Inf_hosp_mortDiseases %>% 
  mutate(ToolongbeforeInfection = ifelse(as.Date(ReferenceDate)- (183+7) >= as.Date(date), "Yes", "No")) %>% 
  filter(ToolongbeforeInfection=="No" &  !is.na(Morbidity_FHI_OtherCancer))
Inf_hosp_mortDiseases = bind_rows(Inf_hosp_mortDiseasesCancer, Inf_hosp_mortDiseaseslstyear, Inf_hosp_mortDiseasesCancerless6)

# Step 5: Create one row 
setDT(Inf_hosp_mortDiseases)
morbidity_cols <- grep("^Morbidity_", names(Inf_hosp_mortDiseases), value = TRUE)


# Loop over each "Morbidity_" column and apply the transformation
for (col in morbidity_cols) {
  Inf_hosp_mortDiseases[, (col) := get(col)[!is.na(get(col))][1L], by = .(id, ReferenceDate)]
  gc()  # Run garbage collection
}

Inf_hosp_mortDiseases <- Inf_hosp_mortDiseases %>% select(id, ReferenceDate, contains("Morbidity_")) %>% distinct() 
Inf_hosp_mortDiseases$Morbidity_FHI_CardiovascularDiseases_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_CardiovascularDiseases_MR ==1| Inf_hosp_mortDiseases$Morbidity_FHI_CardiovascularDiseases_MR ==1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_Diabetes_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_Diabetes_MR ==1| Inf_hosp_mortDiseases$Morbidity_FHI_Diabetes_MR ==1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_Obesity_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_Obesity_MR ==1| Inf_hosp_mortDiseases$Morbidity_FHI_Obesity_MR ==1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_ChronicPulmonaryDiseases_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_ChronicPulmonaryDiseases_MR ==1| Inf_hosp_mortDiseases$Morbidity_FHI_ChronicPulmonaryDiseases_MR ==1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_Dementia_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_Dementia_MR ==1| Inf_hosp_mortDiseases$Morbidity_FHI_Dementia_MR ==1] <- 1
Inf_hosp_mortDiseases = Inf_hosp_mortDiseases %>% select(-c(Morbidity_FHI_ICD10_CardiovascularDiseases_MR, Morbidity_FHI_ICD10_Diabetes_MR, Morbidity_FHI_ICD10_Obesity_MR,
                                                            Morbidity_FHI_ICD10_ChronicPulmonaryDiseases_MR, Morbidity_FHI_ICD10_Dementia_MR))


Inf_hosp_mortDiseases <- merge(Inf_hosp_mortdf, Inf_hosp_mortDiseases, by=c("id", "ReferenceDate"), all=T) %>%
  filter(!is.na(Inf_hosp_mort2020)) %>% select(-Inf_hosp_mort2020)

# replace NA with 0
morbidity_cols <- grep("^Morbidity_", names(Inf_hosp_mortDiseases), value = TRUE)
Inf_hosp_mortDiseases[morbidity_cols] <- lapply(Inf_hosp_mortDiseases[morbidity_cols], function(x) { 
  x[is.na(x)] <- 0
  return(x)
})


Inf_hosp_mortDiseases = Inf_hosp_mortDiseases %>% select(-contains(c("Delivery", "preg_", "Infection", "Vacc[1:9]", "Neuromuscular_Mandatory_Additional",
                 "Morbidity_ECDC_Tuberculosis_Optional", "Morbidity_ECDC_LungDisease_Mandatory_OtherRespiratoryDisorders", "Morbidity_ECDC_Renal_Optional_Renal_dialysis",                                  
                 "Morbidity_ECDC_Hypertension_Mandatory_Hypertensivechronickidneydisease", "Morbidity_ECDC_Other disorders of arteries and arterioles" )))
Inf_hosp_mortDiseases <- Inf_hosp_mortDiseases  %>% 
  mutate(Morbidity_FHI_COVIDcat =  ifelse(if_any(ends_with("_HR"), ~ . == 1) | Morbidity_FHI_OtherCancer == 1  | Morbidity_FHI_HeamatologicalCancer == 1, "High risk",
                                          ifelse(if_any(ends_with("_MR"), ~ . == 1) , "Moderate risk", "Low risk"))) %>%  
  mutate(Morbidity_FHI_COVIDcat = factor(Morbidity_FHI_COVIDcat, levels=c("High risk", "Moderate risk", "Low risk")))  %>% 
  mutate(Morbidity_ECDC_COVIDcat =  ifelse(if_any(ends_with("_Mandatory"), ~ . == 1), "High risk",
                                     ifelse(if_any(ends_with("_Optional"), ~ . == 1) , "Moderate risk", "Low risk"))) %>%  
  mutate(Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat, levels=c("High risk", "Moderate risk", "Low risk"))); gc()



Inf_hosp_mortDiseases$Morbidity_FHI_ChronicPulmonaryDiseases_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_ChronicPulmonaryDiseases_MR == 1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_Diabetes_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_Diabetes_MR == 1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_CardiovascularDiseases_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_CardiovascularDiseases_MR == 1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_Obesity_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_Obesity_MR == 1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_Dementia_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_Dementia_MR == 1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_DownSyndrome_HR[Inf_hosp_mortDiseases$Morbidity_FHI_Morbidity_FHI_ICD10_DownSyndrome_HR  == 1] <- 1

Inf_hosp_mort <- Inf_hosp_mortDiseases[, !names(Inf_hosp_mortDiseases) %in% 
                                         c("Morbidity_FHI_ICD10_ChronicPulmonaryDiseases_MR", "Morbidity_FHI_ICD10_Diabetes_MR",
                                           "Morbidity_FHI_ICD10_CardiovascularDiseases_MR", "Morbidity_FHI_ICD10_Obesity_MR",
                                           "Morbidity_FHI_ICD10_Dementia_MR", "Morbidity_FHI_Morbidity_FHI_ICD10_DownSyndrome_HR")]

save(Inf_hosp_mort,   file="N:/durable/Ilse/2023/1. Data_Classifications/Inf_hosp_mortDiseases2020.RData")





### Inf_hosp_mort - sensitiviteitsanalyse 5y look back
### Clean enviroment and memory
rm(list=ls()); gc()
load("N:/durable/Ilse/2023/1. Data_Classifications/Inf_hosp_mort.RData")
# filter hosp and mort in 2020
Inf_hosp_mort = Inf_hosp_mort %>% filter(ReferenceDate < "2021-01-01" & !(is.na(Hospitalization_start) & is.na(Mortality_Date)))  %>% 
  select(id, Age, ReferenceDate, Hospitalization_start, Mortality_Date); gc() 
Inf_hosp_mortdf = Inf_hosp_mort %>% mutate(Inf_hosp_mort2020 = "Yes") %>% distinct()

load("1. Data_Classifications/DiseasesPPbydiseasewithcodes.RData"); gc()
DiseasesPP = DiseasesPP %>% filter(date<"2021-01-01")
Inf_hosp_mortDiseases <- merge(Inf_hosp_mort, DiseasesPP, by.x="id", by.y="PASIENTLOPENUMMER", all.x=T); gc()


# Step 1: remove all comorbidity records after confirmation infection/refdate
Inf_hosp_mortDiseases$ReferenceDateMIN7 =  as.Date(Inf_hosp_mortDiseases$ReferenceDate)-7; gc() 
Inf_hosp_mortDiseases = Inf_hosp_mortDiseases %>% # remove diseases after 7 days before infection (-1 wk)
  mutate(beforeREFmin7 = ifelse(date<=ReferenceDateMIN7, "Yes", "No")) %>% 
  mutate(beforeREFmin7 = ifelse(is.na(beforeREFmin7), "Keep", beforeREFmin7)) %>% filter(!beforeREFmin7=="No") %>%
  select(-ReferenceDateMIN7, -beforeREFmin7); gc() 


# Step 2: remove all comorbidity recodes more than 2 years before confirmation infection
Inf_hosp_mortDiseases <- Inf_hosp_mortDiseases %>% 
  mutate(ToolongbeforeInfection = ifelse(as.Date(ReferenceDate-1825) >= as.Date(date), "Yes", "No")) %>%
  filter(ToolongbeforeInfection=="No")

# Step 3: Create one row 
setDT(Inf_hosp_mortDiseases)
morbidity_cols <- grep("^Morbidity_", names(Inf_hosp_mortDiseases), value = TRUE)

# Loop over each "Morbidity_" column and apply the transformation
for (col in morbidity_cols) {
  Inf_hosp_mortDiseases[, (col) := get(col)[!is.na(get(col))][1L], by = .(id, ReferenceDate)]
  gc()  # Run garbage collection
}

Inf_hosp_mortDiseases <- Inf_hosp_mortDiseases %>% select(id, ReferenceDate, contains("Morbidity_")) %>% distinct() 
Inf_hosp_mortDiseases$Morbidity_FHI_CardiovascularDiseases_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_CardiovascularDiseases_MR ==1| Inf_hosp_mortDiseases$Morbidity_FHI_CardiovascularDiseases_MR ==1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_Diabetes_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_Diabetes_MR ==1| Inf_hosp_mortDiseases$Morbidity_FHI_Diabetes_MR ==1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_Obesity_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_Obesity_MR ==1| Inf_hosp_mortDiseases$Morbidity_FHI_Obesity_MR ==1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_ChronicPulmonaryDiseases_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_ChronicPulmonaryDiseases_MR ==1| Inf_hosp_mortDiseases$Morbidity_FHI_ChronicPulmonaryDiseases_MR ==1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_Dementia_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_Dementia_MR ==1| Inf_hosp_mortDiseases$Morbidity_FHI_Dementia_MR ==1] <- 1
Inf_hosp_mortDiseases = Inf_hosp_mortDiseases %>% select(-c(Morbidity_FHI_ICD10_CardiovascularDiseases_MR, Morbidity_FHI_ICD10_Diabetes_MR, Morbidity_FHI_ICD10_Obesity_MR,
                                                            Morbidity_FHI_ICD10_ChronicPulmonaryDiseases_MR, Morbidity_FHI_ICD10_Dementia_MR))


Inf_hosp_mortDiseases <- merge(Inf_hosp_mortdf, Inf_hosp_mortDiseases, by=c("id", "ReferenceDate"), all=T) %>% filter(!is.na(Inf_hosp_mort2020)) %>% select(-Inf_hosp_mort2020)

# replace NA with 0
morbidity_cols <- grep("^Morbidity_", names(Inf_hosp_mortDiseases), value = TRUE)
Inf_hosp_mortDiseases[morbidity_cols] <- lapply(Inf_hosp_mortDiseases[morbidity_cols], function(x) { 
  x[is.na(x)] <- 0
  return(x)
})


Inf_hosp_mortDiseases = Inf_hosp_mortDiseases %>% select(-contains(c("Delivery", "preg_", "Infection", "Vacc[1:9]", "Neuromuscular_Mandatory_Additional",
                                                                     "Morbidity_ECDC_Tuberculosis_Optional", "Morbidity_ECDC_LungDisease_Mandatory_OtherRespiratoryDisorders", "Morbidity_ECDC_Renal_Optional_Renal_dialysis",                                  
                                                                     "Morbidity_ECDC_Hypertension_Mandatory_Hypertensivechronickidneydisease", "Morbidity_ECDC_Other disorders of arteries and arterioles" )))
Inf_hosp_mortDiseases <- Inf_hosp_mortDiseases  %>% 
  mutate(Morbidity_FHI_COVIDcat =  ifelse(if_any(ends_with("_HR"), ~ . == 1) | Morbidity_FHI_OtherCancer == 1  | Morbidity_FHI_HeamatologicalCancer == 1, "High risk",
                                          ifelse(if_any(ends_with("_MR"), ~ . == 1) , "Moderate risk", "Low risk"))) %>%  
  mutate(Morbidity_FHI_COVIDcat = factor(Morbidity_FHI_COVIDcat, levels=c("High risk", "Moderate risk", "Low risk")))  %>% 
  mutate(Morbidity_ECDC_COVIDcat =  ifelse(if_any(ends_with("_Mandatory"), ~ . == 1), "High risk",
                                           ifelse(if_any(ends_with("_Optional"), ~ . == 1) , "Moderate risk", "Low risk"))) %>%  
  mutate(Morbidity_ECDC_COVIDcat = factor(Morbidity_ECDC_COVIDcat, levels=c("High risk", "Moderate risk", "Low risk"))); gc()



Inf_hosp_mortDiseases$Morbidity_FHI_ChronicPulmonaryDiseases_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_ChronicPulmonaryDiseases_MR == 1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_Diabetes_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_Diabetes_MR == 1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_CardiovascularDiseases_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_CardiovascularDiseases_MR == 1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_Obesity_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_Obesity_MR == 1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_Dementia_MR[Inf_hosp_mortDiseases$Morbidity_FHI_ICD10_Dementia_MR == 1] <- 1
Inf_hosp_mortDiseases$Morbidity_FHI_DownSyndrome_HR[Inf_hosp_mortDiseases$Morbidity_FHI_Morbidity_FHI_ICD10_DownSyndrome_HR  == 1] <- 1

Inf_hosp_mort <- Inf_hosp_mortDiseases[, !names(Inf_hosp_mortDiseases) %in% 
                                                       c("Morbidity_FHI_ICD10_ChronicPulmonaryDiseases_MR", "Morbidity_FHI_ICD10_Diabetes_MR",
                                                         "Morbidity_FHI_ICD10_CardiovascularDiseases_MR", "Morbidity_FHI_ICD10_Obesity_MR",
                                                         "Morbidity_FHI_ICD10_Dementia_MR", "Morbidity_FHI_Morbidity_FHI_ICD10_DownSyndrome_HR")]



save(Inf_hosp_mort,   file= "N:/durable/Ilse/2023/1. Data_Classifications/Inf_hosp_mortDiseases2020_5YP.RData")
