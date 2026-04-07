## Combine infections, hospitalizations and mortality datasets
rm(list=ls())

### 1. Load packages
library(haven); library(dplyr); library(readxl); library(readr); library(tidyr); library(data.table); library(ggplot2)

### 3. Set directory for temp files
Sys.setenv(TMPDIR = "N:\\durable\\Ilse\\2023\\temp")
unlink(tempdir(), recursive = TRUE)
tempdir()

# Load data
load("N:/durable/Ilse/2023/1. Data_Classifications/Infections.RData")
load("N:/durable/Ilse/2023/1. Data_Classifications/COVlopenrHospitalization.RData")
load("N:/durable/Ilse/2023/1. Data_Classifications/Mortality.RData")
TestingandSequencePPdate <- MSIS %>% rename(Datetest = Collection_date)  %>% select(id, Datetest)


## Merge infection date to COVIDHospitalization 
DFHospitalization <- merge(COVlopenrHospitalization, TestingandSequencePPdate, by.x="lopenr", by.y="id", all=T)%>% filter(!is.na(first_inn_dato))
DFHospitalization <- DFHospitalization %>% mutate(diff_infhospstart = first_inn_dato-Datetest, diff_infhospend = last_ut_dato-Datetest)
DFHospitalization <- DFHospitalization %>% rename(id=lopenr) %>%
  mutate(Datetest = ifelse((diff_infhospend>90 & diff_infhospstart>90) | (diff_infhospend<90 & diff_infhospstart<=-91), NA, Datetest)) %>% 
  mutate(diff_infhospend  = ifelse((diff_infhospend>90 & diff_infhospstart>90) | (diff_infhospend<90 & diff_infhospstart<=-91), NA, diff_infhospend))  %>% 
  mutate(diff_infhospstart  = ifelse(is.na(diff_infhospend) & (diff_infhospstart>90 | diff_infhospstart<=-91), NA, diff_infhospstart)) %>% 
  arrange(desc(Datetest)) %>% distinct(id, first_inn_dato, .keep_all=T) %>% mutate(Datetest = as.Date(Datetest, origin='1970-01-01')) %>%
  select(-contains("diff")) %>% rename(start = first_inn_dato , end = last_ut_dato ) 
colnames(DFHospitalization) <- paste("Hospitalization", colnames(DFHospitalization), sep = "_")
DFHospitalization <- DFHospitalization %>% rename(Datetest = Hospitalization_Datetest, id = Hospitalization_id )


## Merge infection date to Mortality df
DFMortality <- merge(DAR, TestingandSequencePPdate, by.x="LOPENR", by.y="id", all=T) %>% filter(!is.na(Dod_dato))
DFMortality <- DFMortality %>% arrange(desc(Datetest)) %>% rename(id=LOPENR, Date=Dod_dato) %>% distinct(id, .keep_all=T) 
DFMortality <- DFMortality %>% mutate(diff_InfMort = Date-Datetest) %>% mutate(Datetest = as.Date(Datetest, origin='1970-01-01')) %>%
  select(id, Date, Datetest)
colnames(DFMortality) <- paste("Mortality", colnames(DFMortality), sep = "_")
DFMortality <- DFMortality %>% rename(Datetest = Mortality_Datetest, id = Mortality_id )


## Combine infections, hospitalizations and mortality datasets
Inf_hosp_mort <- merge(TestingandSequencePPdate, DFHospitalization, by=c("id", "Datetest"), all=T)
Inf_hosp_mort <- merge(Inf_hosp_mort, DFMortality, by=c("id", "Datetest"), all=T)
rm(COVIDHospitalization, DFHospitalization, DFMortality, TestingandSequencePPdate, TestingandSequencePP, Mortality)
Inf_hosp_mort <- Inf_hosp_mort %>% 
  mutate(ReferenceDate = Datetest) %>% mutate(ReferenceDate = ifelse(is.na(ReferenceDate), Hospitalization_start, ReferenceDate)) %>% mutate(ReferenceDate = ifelse(is.na(ReferenceDate), Mortality_Date, ReferenceDate)) %>%
  mutate(ReferenceDate = as.Date(ReferenceDate, origin='1970-01-01')) 

Inf_hosp_mort1 <- Inf_hosp_mort %>%  select(id, ReferenceDate) %>% mutate(PositiveTest = "Yes") %>% distinct()
rm(DAR, COVlopenrHospitalization, MSIS, PopulationDetails)

load("N:/durable/Ilse/2023/1. Data_Classifications/PopulationDetails.RData")
BirthDate = PopulationDetails %>% select(id, DateOfBirth)
Inf_hosp_mort <- merge(Inf_hosp_mort, BirthDate, by=c("id"), all=T) %>%
  mutate(Age = floor(as.numeric(ReferenceDate - DateOfBirth)/365)) %>% 
  select(-DateOfBirth)#, -DeliveryDate)


Inf_hosp_mort <- Inf_hosp_mort %>% mutate(Hospitalization_start = ifelse(Hospitalization_Duration==0, NA, Hospitalization_start),
                                          Hospitalization_end = ifelse(Hospitalization_Duration==0, NA, Hospitalization_end),
                                          Hospitalization_Duration = ifelse(Hospitalization_Duration==0, NA, Hospitalization_Duration)) %>% 
  arrange(id, Hospitalization_start) %>% distinct(id, ReferenceDate, .keep_all=T) %>% 
  filter(ReferenceDate>"2019-12-01" & (Hospitalization_Duration>=1 | !is.na(Mortality_Date)))
save(Inf_hosp_mort, file="1. Data_Classifications/Inf_hosp_mort2.RData")

################# End ################# 