###############################################################################
# Manuscript:  Medical risk classification for severe COVID-19 based on chronic 
#           medical conditions: comparative analysis of classifications, 
#           by I. Westerhof et al.
# Code:     Select COVID-19 hospitalizations
# Author:   A.R. de Boer and I. Westerhof 
# R-version: 4.4.3
###############################################################################

# 1. Load packages ###
#####################
library(data.table)
library(haven)
library(eeptools)
library(lubridate)

# 2. Add data 
hosp <- fread("H:/9520/Data/Covidhosp20202021.csv")
setkey(hosp, RINPERSOON, opndat)

# Keep only those:
# COVID-19 hospitalization was defined the admission to the hospital longer than 24 hours (indicated by LBZZorgtype = klinische opname) by date of admission with COVID-19 as A)
# the primary diagnosis with ICD-10 codes U071, U072, U109, or B) a secondary cause combined with respiratory illness (ICD-10 J codes).

hosp[LBZZorgtype == "K" & LBZIcd10diag %ilike% "U071|U072|U109" & LBZPrimdiag == 1, covidprim := 2]
hosp[LBZZorgtype == "K" & LBZIcd10diag %ilike% "U071|U072|U109" & LBZPrimdiag == 0, covidprim := 1]
hosp[LBZIcd10diag %ilike% paste0("J", formatC(0:99, width=2, flag="0"), sep = "", collapse = "|"), resp := 1]

# Collaps all by RINPERSOON, opndat and ontslagdat, covidprim, resp.
hosp2 <- hosp[, c("RINPERSOON", "opndat", "ontslagdat", "covidprim", "resp")]
setnafill(hosp2, fill = 0, cols = c("covidprim", "resp"))

hosp3 <- hosp2[, lapply(.SD, max, na.rm = T), by = .(RINPERSOON, opndat, ontslagdat)]

# Keep only COVID-19 hospitalizations.
hosp4 <- hosp3[covidprim == 2 | (covidprim == 1 & resp == 1), ]

# Change from long to wide.
hosp4[, number := paste0("var", seq_len(.N)), by = .(RINPERSOON)]
hosp5 <- dcast(hosp4, RINPERSOON ~ number, value.var =  c("opndat", "ontslagdat", "covidprim", "resp"))

# If an opnamedatum is > than the previous opnamedatum, but the ontslagdatum is < than the previous ontslagdatum. This should be changed.
hosp5[opndat_var2 >= opndat_var1 & ontslagdat_var2 < ontslagdat_var1, ontslagdat_var2 := ontslagdat_var1]
hosp5[opndat_var3 >= opndat_var1 & ontslagdat_var3 < ontslagdat_var1, ontslagdat_var3 := ontslagdat_var1]
hosp5[opndat_var4 >= opndat_var1 & ontslagdat_var4 < ontslagdat_var1, ontslagdat_var4 := ontslagdat_var1]
hosp5[opndat_var5 >= opndat_var1 & ontslagdat_var5 < ontslagdat_var1, ontslagdat_var5 := ontslagdat_var1]
hosp5[opndat_var6 >= opndat_var1 & ontslagdat_var6 < ontslagdat_var1, ontslagdat_var6 := ontslagdat_var1]

hosp5[opndat_var3 >= opndat_var2 & ontslagdat_var3 < ontslagdat_var2, ontslagdat_var3 := ontslagdat_var2]
hosp5[opndat_var4 >= opndat_var2 & ontslagdat_var4 < ontslagdat_var2, ontslagdat_var4 := ontslagdat_var2]
hosp5[opndat_var5 >= opndat_var2 & ontslagdat_var5 < ontslagdat_var2, ontslagdat_var5 := ontslagdat_var2]
hosp5[opndat_var6 >= opndat_var2 & ontslagdat_var6 < ontslagdat_var2, ontslagdat_var6 := ontslagdat_var2]

hosp5[opndat_var4 >= opndat_var3 & ontslagdat_var4 < ontslagdat_var3, ontslagdat_var4 := ontslagdat_var3]
hosp5[opndat_var5 >= opndat_var3 & ontslagdat_var5 < ontslagdat_var3, ontslagdat_var5 := ontslagdat_var3]
hosp5[opndat_var6 >= opndat_var3 & ontslagdat_var6 < ontslagdat_var3, ontslagdat_var6 := ontslagdat_var3]

hosp5[opndat_var5 >= opndat_var4 & ontslagdat_var5 < ontslagdat_var4, ontslagdat_var5 := ontslagdat_var4]
hosp5[opndat_var6 >= opndat_var4 & ontslagdat_var6 < ontslagdat_var4, ontslagdat_var6 := ontslagdat_var4]

hosp5[opndat_var6 >= opndat_var5 & ontslagdat_var6 < ontslagdat_var5, ontslagdat_var6 := ontslagdat_var5]

# Indicate whether admissions are the same.
hosp5[opndat_var2 <= ontslagdat_var1 | opndat_var2 <= as.Date(ontslagdat_var1)+days(1), same2 := 1]
hosp5[opndat_var3 <= ontslagdat_var2 | opndat_var3 <= as.Date(ontslagdat_var2)+days(1), same3 := 1]
hosp5[opndat_var4 <= ontslagdat_var3 | opndat_var4 <= as.Date(ontslagdat_var3)+days(1), same4 := 1]
hosp5[opndat_var5 <= ontslagdat_var4 | opndat_var5 <= as.Date(ontslagdat_var4)+days(1), same5 := 1]
hosp5[opndat_var6 <= ontslagdat_var5 | opndat_var6 <= as.Date(ontslagdat_var5)+days(1), same6 := 1]

# Indicate which opndat to choose.
hosp5[is.na(same2) == T, keepopndat2 := opndat_var2]
hosp5[is.na(same3) == T, keepopndat3 := opndat_var3]
hosp5[is.na(same4) == T, keepopndat4 := opndat_var4]
hosp5[is.na(same5) == T, keepopndat5 := opndat_var5]
hosp5[is.na(same6) == T, keepopndat6 := opndat_var6]

# Indicate which ontslagdat to choose.
hosp5[is.na(same2) == T, keepontslag1 := ontslagdat_var1]

hosp5[is.na(same2) == T & is.na(same3) == T, keepontslag2 := ontslagdat_var2]
hosp5[same2 == 1 & is.na(same3) == T, keepontslag2 := ontslagdat_var2]

hosp5[is.na(same3) == T & is.na(same4) == T, keepontslag3 := ontslagdat_var3]
hosp5[same3 == 1 & is.na(same4) == T, keepontslag3 := ontslagdat_var3]

hosp5[is.na(same4) == T & is.na(same5) == T, keepontslag4 := ontslagdat_var4]
hosp5[same4 == 1 & is.na(same5) == T, keepontslag4 := ontslagdat_var4]

hosp5[is.na(same5) == T & is.na(same6) == T, keepontslag5 := ontslagdat_var5]
hosp5[same5 == 1 & is.na(same6) == T, keepontslag5 := ontslagdat_var5]

hosp5[,keepontslag6 := ontslagdat_var6]

# Keep only the relevant dates.
hosp5[, trueopndat1 := opndat_var1]

hosp5[, trueontslag1 := keepontslag1][is.na(keepontslag1)== T, trueontslag1 := keepontslag2][is.na(keepontslag1)== T & is.na(keepontslag2)== T, trueontslag1 := keepontslag3][
  is.na(keepontslag1)== T & is.na(keepontslag2)== T & is.na(keepontslag3)== T, trueontslag1 := keepontslag4][is.na(keepontslag1)== T & is.na(keepontslag2)== T & is.na(keepontslag3)== T & is.na(keepontslag4)== T, trueontslag1 := keepontslag5][
    is.na(keepontslag1)== T & is.na(keepontslag2)== T & is.na(keepontslag3)== T & is.na(keepontslag4)== T & is.na(keepontslag5)== T, trueontslag1 := keepontslag6]

hosp5[, trueopndat2 := keepopndat2]

hosp5[is.na(trueopndat2)==F, trueontslag2 := keepontslag2][is.na(trueopndat2)==F & is.na(keepontslag2)== T, trueontslag2 := keepontslag3][is.na(trueopndat2)==F & is.na(keepontslag2)== T & is.na(keepontslag3)== T, trueontslag2 := keepontslag4][
  is.na(trueopndat2)==F & is.na(keepontslag2)== T & is.na(keepontslag3)== T & is.na(keepontslag4)== T, trueontslag2 := keepontslag5][is.na(trueopndat2)==F & is.na(keepontslag2)== T & is.na(keepontslag3)== T & is.na(keepontslag4)== T & is.na(keepontslag5)== T, trueontslag2 := keepontslag6]

hosp5[, trueopndat3 := keepopndat3]
hosp5[is.na(trueopndat3)==F, trueontslag3 := keepontslag3][is.na(trueopndat3)==F & is.na(keepontslag3)== T, trueontslag3 := keepontslag4][is.na(trueopndat3)==F & is.na(keepontslag3)== T & is.na(keepontslag4)== T, trueontslag3 := keepontslag5][
  is.na(trueopndat3)==F & is.na(keepontslag3)== T & is.na(keepontslag4)== T & is.na(keepontslag5)== T, trueontslag3 := keepontslag6]

hosp5[, trueopndat4 := keepopndat4]
hosp5[is.na(trueopndat4)==F, trueontslag4 := keepontslag4][is.na(trueopndat4)==F & is.na(keepontslag4)== T, trueontslag4 := keepontslag5][is.na(trueopndat4)==F & is.na(keepontslag4)== T & is.na(keepontslag5)== T, trueontslag4 := keepontslag6]

hosp5[, trueopndat5 := keepopndat5]
hosp5[is.na(trueopndat5)==F, trueontslag5 := keepontslag5][is.na(trueopndat5)==F & is.na(keepontslag5)== T, trueontslag5 := keepontslag6]

hosp5[, trueopndat6 := keepopndat6]
hosp5[is.na(trueopndat6)==F, trueontslag6 := keepontslag6]

# Keep only relevant columns.
keep <- c("RINPERSOON", "trueopndat1", "trueontslag1", "trueopndat2", 
          "trueontslag2", "trueopndat3", "trueontslag3", "trueopndat4", 
          "trueontslag4", "trueopndat5", "trueontslag5", "trueopndat6", 
          "trueontslag6")

hosp6 <- hosp5[, ..keep]

# Change from wide to long.
colA <- paste0("trueopndat", 1:6)
colB <- paste0("trueontslag", 1:6)
hosp7 <- melt(hosp6, measure = list(colA, colB), value.name = c("opndat", "ontslagdat"), id.vars = c("RINPERSOON"))

hosp8 <- hosp7[is.na(opndat)==F,]
hosp8[, variable := NULL]

setkey(hosp8, "RINPERSOON")

# Count unique individuals
length(unique(hosp6$RINPERSOON)) #87164 

rm(hosp, hosp2, hosp3, hosp4, hosp5, hosp6, hosp7)

# Add age.
# Load GBA (date of birth)
gba2021 <- read_sav("G:/Bevolking/GBAPERSOONKTAB/GBAPERSOONKTAB2021V1.sav")
gba2021 <- zap_formats(zap_labels(zap_label(zap_widths(gba2021))))
setDT(gba2021)
gba2021[, datebirth1 := paste0(GBAGEBOORTEJAAR, GBAGEBOORTEMAAND, GBAGEBOORTEDAG)]
gba2021[, datebirth := as.IDate(datebirth1, format = "%Y%m%d" )]
gba2021[, c("GBAGESLACHT", "GBAGEBOORTEJAAR", "GBAGEBOORTEMAAND", "GBAGEBOORTEDAG", "datebirth1") := NULL]
gba2021[, RINPERSOON := as.integer(RINPERSOON)]
setkey(gba2021, "RINPERSOON")

# Link data to gba.
covidhosp_age <- gba2021[hosp8]
setkey(covidhosp_age, "RINPERSOON")

rm(gba2021, hosp8)

# Create age-categories.
# First, calculate age.
covidhosp_age[, age := floor(age_calc(datebirth, opndat, units = "years"))]
# Second, create age categories.
breaks <- c(0,10,20,30,40,50,60,70,80,Inf)
covidhosp_age[, agecat := cut(age, breaks=breaks, right = F)]

# Save datafile as .csv.
fwrite(covidhosp_age, file = "H:/9520/Data/Covidhosp_age.csv")

# SAve only Rin-numbers as .csv.
rins <- covidhosp_age[, c("RINPERSOON")]
fwrite(rins, file = "H:/9520/Data/RINCovidhosp_age.csv")
