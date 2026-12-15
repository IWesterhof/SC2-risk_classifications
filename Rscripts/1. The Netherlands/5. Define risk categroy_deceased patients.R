###############################################################################
# Manuscript:  Medical risk classification for severe COVID-19 based on chronic 
#           medical conditions: comparative analysis of classifications, 
#           by I. Westerhof et al.
# Code:     Define risk categories for COVID-19, for all deceased patients 
# Author:   A.R. de Boer and I. Westerhof 
# R-version: 4.4.3
###############################################################################

# 1. Load data cohort
pop2020 <- fread("H:/9520/Data/RiskGroups_Covidhosp.csv") #RiskGroups2020MED.csv"
setkey(pop2020, RINPERSOON)

hosp <- fread("H:/9520/Data/Covidhosp_age.csv")
setkey(hosp, RINPERSOON)

hosp<- as.data.table(hosp)
pop2020_hosp <- hosp[pop2020]
rm(hosp, pop2020)


# Choose the most recent GBAoverlijdentab data (in this case 2022) to ensure that all deaths are recorded.
death <- fread("G:/Bevolking/GBAOVERLIJDENTAB/2024/GBAOVERLIJDEN2024TABV1.csv")


# Change date to right format.
death[, datedeath := as.IDate(as.character(GBADatumOverlijden), format = "%Y%m%d")]

# Remove unnecessary columns.
death[, RINPERSOONS := NULL]
death[, GBADatumOverlijden := NULL]


# Merge pop2000 with hospitalization data. Keeping only those hospitalized due to covid 19
mort <- merge(pop2020_hosp, death, by="RINPERSOON")
mort = mort %>% arrange(desc(opndat)) %>% distinct(RINPERSOON, .keep_all = T)

mort = as.data.table(mort) 
mort[, status := 0][is.na(opndat)==F, status := 1]
mort[, status := 0][is.na(opndat) == F & datedeath < (as.Date(ontslagdat) + days(7)), status := 1]

mort <- mort %>% filter(status==1)
mort <- mort %>% filter(datedeath<"2021-01-01")
mort[, status := NULL]
fwrite(mort, file = "H:/9520/Data/RiskGroups_Covidmort.csv")


table(mort$ECDCriskgroup) 
table(mort$NLriskgroup)


#--- Sensitivity analyses 5yp
pop2020 <- fread("H:/9520/Data/RiskGroups_Covidhosp_sens5YP.csv") 
setkey(pop2020, RINPERSOON)

hosp <- fread("H:/9520/Data/Covidhosp_age.csv")
setkey(hosp, RINPERSOON)

hosp<- as.data.table(hosp)
pop2020_hosp <- hosp[pop2020]

# Choose the most recent GBAoverlijdentab data (in this case 2022) to ensure that all deaths are recorded.
death <- fread("G:/Bevolking/GBAOVERLIJDENTAB/2024/GBAOVERLIJDEN2024TABV1.csv")


# Change date to right format.
death[, datedeath := as.IDate(as.character(GBADatumOverlijden), format = "%Y%m%d")]

# Remove unnecessary columns.
death[, RINPERSOONS := NULL]
death[, GBADatumOverlijden := NULL]


# Merge pop2000 with hospitalization data. Keeping only those hospitalized due to covid 19
mort <- merge(pop2020_hosp, death, by="RINPERSOON")
mort = mort %>% arrange(desc(opndat)) %>% distinct(RINPERSOON, .keep_all = T)

mort = as.data.table(mort) 
mort[, status := 0][is.na(opndat)==F, status := 1]
mort[, status := 0][is.na(opndat) == F & datedeath < (as.Date(ontslagdat) + days(7)), status := 1]

mort <- mort %>% filter(status==1)
mort <- mort %>% filter(datedeath<"2021-01-01")
mort[, status := NULL]

fwrite(mort, file = "H:/9520/Data/RiskGroups_Covidmort_sens5YP.csv")

table(mort$ECDCriskgroup) 
table(mort$NLriskgroup)
