###############################################################################
# Manuscript:  Medical risk classification for severe COVID-19 based on chronic 
#           medical conditions: comparative analysis of classifications, 
#           by I. Westerhof et al.
# Code:     Define risk categories for COVID-19, for all hospitalized patients 
# Author:   A.R. de Boer and I. Westerhof 
# R-version: 4.4.3
###############################################################################

# 1. Load data cohort 
hosp1 <- fread("H:/9520/Data/MedicalHistoryCovidhosp.csv")
setkey(hosp1, RINPERSOON)

age <- fread("H:/9520/Data/Covidhosp_age.csv")
setkey(age, RINPERSOON)

# 2. Define categories in Risk classification: NL Medische Hoogrisicogroep 
# Define indexdate from which we define the riskgroup history (= 7 days before COVID-19 hospitalization).
age[, indexdate := as.IDate(as.Date(opndat) - days(7))]
age[, num := seq_len(.N), by = .(RINPERSOON, opndat)]
table(age$num)

#remove readmission <14days
age=age %>%  group_by(RINPERSOON) %>% arrange(RINPERSOON, opndat) %>% 
  mutate(prevdat = lag(opndat), diff = as.numeric(opndat) - as.numeric(prevdat)) %>%
  filter(diff>=14 | is.na(diff)) %>% select(-prevdat, -diff) %>% ungroup()
table(age$num)

age1  = as.data.table(age)
age1 <- age1[, .(RINPERSOON, indexdate, age)]
setkey(age1, RINPERSOON)

hosp2 <- hosp1[age1, allow.cartesian = T]


# Also we don't need admissions after the indexdate, remove these.
hosp3 <- hosp2[!opndat >= as.IDate(as.Date(indexdate)),]
rm(hosp1, age, age1)

# Netherlands high risk group
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "C8[1-6]|C88|C9[0-6]", NLHoog_hemmal := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "D57[0-2]", NLHoog_sikkel := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "N185", NLHoog_dial := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "Z94[0-4]|Z948", NLHoog_trans := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "D83[0-2]|D83[8-9]|D81|D800", NLHoog_aanaf := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "C[0-6]|C7[0-5]", NLHoog_kank := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "Q90", NLHoog_down := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "E66", NLHoog_obes := 1]

R06 = hosp3 %>% filter(opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "R06") %>% select(RINPERSOON, LBZIdopname) %>% mutate(NLHoog_R06 = 1) %>% distinct()
hosp3 = merge(hosp3, R06, all=T, by=c("RINPERSOON", "LBZIdopname"))
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & NLHoog_R06 == 1 & LBZIcd10diag %ilike% "G", NLHoog_neur := 1]
hosp3$NLHoog_R06 <- NULL

# Netherlands medium risk group
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "Z950|I0[0-2]|I0[5-9]|D511|D213|Q2[0-8]|P293|I0[0-2]|I2[0-5]|I[3-4]|I5[0-2]", NLMed_cvd := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "E[10:14]", NLMed_DM := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "B[20:24]", NLMed_HIV := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "B170|B18[0-1]|D[5-8]|E2[4-7]|K5[0-1]|K7[0-7]|M0|M1[0-4]|M353", NLMed_verwee := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "N[0-3]", NLMed_nier := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "A1[5-9]|D86|E84|J|Q3[0-4]", NLMed_lucht := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "G|I6", NLMed_neur := 1]
hosp3[age < 60 & opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "F106|F03|F0[0-1]", NLMed_demen := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "Z962", NLMed_coch := 1]

# ECDC high risk group
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "A5201|B376|B5881|I0[5-9]|I11|I13|I2[0-5]|I269|I27|I[3-4]|I5[0-1]|I97[0-1]|R001|Q2[0-4]|Q25[1-2]|Q26[0-1]|Q268|Q874|R011|R02", ECDC_cvd := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "C[0-8]|C9[0-6]", ECDC_kank := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "E1[0-1]", ECDC_DM := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "I10|I15|I973|I270", ECDC_hyp := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "B20|D8[0-4]|D89[8-9]|Z21|Z94", ECDC_immu := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "A15|J182|J4[0-7]|J[6-8]|J9[0-4]|J96|J99|M3481|M0510", ECDC_lung := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "E6601|E662|E669", ECDC_obe := 1]

# ECDC medium risk group
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "D5|D6[0-4]", ECDC_anaemia := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "Q8901|Q206|Z9081", ECDC_asplenia := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "K70|K7[2-4]|K754|K769", ECDC_liver := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "F01|F03|F05|G3[0-1]|G91|G94", ECDC_dem := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "G70|G737", ECDC_neur := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "M1030|N200|N289|N[0-1]", ECDC_ren := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "M3[0-4]|M355|M35[8-9]|M0[5-6]|M08|M1200", ECDC_reu := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "G93|I6783|I69", ECDC_cva := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "A1[5-9]", ECDC_tbc := 1]

# Norway high risk group 
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "C8[1-9]|C9[0-6]|D45|D47", FHIHigh_hemmal :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "Z94[0-4]|Z948", FHIHigh_Organtranspl :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "G1|G2[0-1]|G2[3-4]|G405|G610|G7[0-3]|G800|G80[2-3]|F84[0-1]|Q05[0-6]", FHIHigh_NeurologicalMusculoskeletalDisorders :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "K704|K72", FHIHigh_ChronicLiverDisease :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "D8[0-4]", FHIHigh_Immunodeficiency :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "C[0-7]|C80", FHIHigh_OtherCancer :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "N18[3-5]", FHIHigh_ChronicKidneyLiverDisease_HR :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "Q90", FHIHigh_Morbidity_FHI_ICD10_DownSyndrome :=1]

# Norway medium risk group 
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "E1[0-4]", FHIMed_Diabetes_MR :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "J4[1-7]|J84|J98|E84", FHIMed_ChronicPulmonaryDiseases :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "E66", FHIMed_Obesity :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "I0[5-9]|I2|I3[1-2]|I3[4-7]|I39|I4[0-3]|I46|I4[8-9]|I50", FHIMed_CardiovascularDiseases :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "I6[0-4]|I69[0-4]|I698", FHIMed_Stroke :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "F0|G3[0-1]", FHIMed_Dementia :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - months(6)) & LBZIcd10diag %ilike% "G35|M0[5-9]|M1[3-4]|K5[0-1]", FHIMed_CompromisedImmuneFunction :=1]


# Collaps hosp per RINPERSOON.
hosp3 <- hosp3[, !c("opndat", "LBZIdopname", "LBZIcd10diag", "age")]
# Change NA's to zero's.
setnafill(hosp3, fill = 0)
hosp3 <- hosp3[, lapply(.SD, max, na.rm = T), by = RINPERSOON]
setkey(hosp3, RINPERSOON)
length(unique(hosp3$RINPERSOON))

# Merge hospcol en hospwide
hosp4 <- hosp3
setkey(hosp4, RINPERSOON, indexdate)
rm(hosp3)

# Merge hospital information to the base dataset.
popcovhosp <- fread("H:/9520/Data/Covidhosp_age.csv")
popcovhosp[, indexdate := as.IDate(as.Date(opndat) - days(7))]
setkey(popcovhosp, RINPERSOON, indexdate)

pop_final <- hosp4[popcovhosp]

rm(hosp4, popcovhosp)

# Create variables for risk categories.
pop_final[, NLHoog := 0][NLHoog_hemmal == 1 | NLHoog_sikkel == 1 | NLHoog_dial == 1 | NLHoog_trans == 1 | 
                           NLHoog_aanaf == 1 | NLHoog_kank == 1 | NLHoog_down == 1 | NLHoog_obes == 1 | NLHoog_neur == 1 , NLHoog := 1]
pop_final[NLMed_cvd == 1 | NLMed_DM == 1 | NLMed_HIV == 1 |
            NLMed_verwee == 1 | NLMed_nier == 1 | NLMed_lucht == 1 | NLMed_neur == 1 | NLMed_demen == 1 | NLMed_coch == 1, NLMed := 1][
              is.na(NLMed) == T, NLMed := 0]
pop_final[, NLLaag := 1][NLHoog == 1 | NLMed == 1, NLLaag := 0]
pop_final[NLLaag == 1, NLriskgroup := "laag"][NLMed == 1, NLriskgroup := "medium"][NLHoog == 1, NLriskgroup := "hoog"]

# Second, using the ECDC classification.
pop_final[, ECDCHoog := 0][ECDC_immu == 1 | ECDC_kank == 1 | ECDC_DM == 1 |
                             ECDC_cvd == 1 | ECDC_hyp == 1 | ECDC_lung == 1 | ECDC_obe == 1, ECDCHoog := 1]
pop_final[ECDC_anaemia == 1 | ECDC_asplenia == 1 | ECDC_liver == 1 | ECDC_dem == 1 |
            ECDC_neur == 1 | ECDC_ren == 1 | ECDC_reu == 1 | ECDC_cva == 1 | ECDC_tbc == 1, ECDCMed := 1][
              is.na(ECDCMed) == T, ECDCMed := 0]
pop_final[, ECDCLaag := 1][ECDCHoog == 1 | ECDCMed == 1, ECDCLaag := 0]
pop_final[ECDCLaag == 1, ECDCriskgroup := "laag"][ECDCMed == 1, ECDCriskgroup := "medium"][ECDCHoog == 1, ECDCriskgroup := "hoog"]

# Third, using the FHI (Norwegian) classification.
pop_final[, FHIHoog := 0][FHIHigh_hemmal == 1 | FHIHigh_Organtranspl == 1 | FHIHigh_NeurologicalMusculoskeletalDisorders == 1 |
                             FHIHigh_ChronicLiverDisease == 1 | FHIHigh_Immunodeficiency == 1 | FHIHigh_OtherCancer == 1 | 
                             FHIHigh_ChronicKidneyLiverDisease_HR == 1 | FHIHigh_Morbidity_FHI_ICD10_DownSyndrome ==1, FHIHoog := 1]
pop_final[FHIMed_Diabetes_MR == 1 | FHIMed_ChronicPulmonaryDiseases == 1 | FHIMed_Dementia == 1 | FHIMed_Obesity == 1 |
            FHIMed_CardiovascularDiseases == 1 | FHIMed_Stroke == 1 | FHIMed_CompromisedImmuneFunction == 1, FHIMed := 1][
              is.na(FHIMed) == T, FHIMed := 0]
pop_final[, FHILaag := 1][FHIHoog == 1 | FHIMed == 1, FHILaag := 0]
pop_final[FHILaag == 1, NOriskgroup := "laag"][FHIMed == 1, ECDCriskgroup := "medium"][FHIHoog == 1, NOriskgroup := "hoog"]


table(pop_final$ECDCriskgroup)
table(pop_final$NLriskgroup)
table(pop_final$NOriskgroup)

# Save datafile as .csv.
fwrite(pop_final, file = "H:/9520/Data/RiskGroups_Covidhosp.csv")



# ---- Sensitivity 5 year look back period

# 1. Load data cohort 
hosp1 <- fread("H:/9520/Data/MedicalHistoryCovidhosp.csv")
setkey(hosp1, RINPERSOON)

age <- fread("H:/9520/Data/Covidhosp_age.csv")
setkey(age, RINPERSOON)

# 2.  Define categories in Risk classification: NL Medische Hoogrisicogroep 
# Define indexdate from which we define the riskgroup history (= 7 days before COVID-19 hospitalization).
age[, indexdate := as.IDate(as.Date(opndat) - days(7))]
age[, num := seq_len(.N), by = .(RINPERSOON, opndat)]
table(age$num)

#remove readmission <14days
age=age %>%  group_by(RINPERSOON) %>% arrange(RINPERSOON, opndat) %>% 
  mutate(prevdat = lag(opndat), diff = as.numeric(opndat) - as.numeric(prevdat)) %>%
  filter(diff>=14 | is.na(diff)) %>% select(-prevdat, -diff) %>% ungroup()
table(age$num)

age1  = as.data.table(age)
age1 <- age1[, .(RINPERSOON, indexdate, age)]
setkey(age1, RINPERSOON)

hosp2 <- hosp1[age1, allow.cartesian = T]

rm(hosp1, age, age1)
# Also we don't need admissions after the indexdate, remove these.
hosp3 <- hosp2[!opndat >= as.IDate(as.Date(indexdate)),]
rm(hosp2)

# Netherlands high risk group
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "C8[1-6]|C88|C9[0-6]", NLHoog_hemmal := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "D57[0-2]", NLHoog_sikkel := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "N185", NLHoog_dial := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "Z94[0-4]|Z948", NLHoog_trans := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "D83[0-2]|D83[8-9]|D81|D800", NLHoog_aanaf := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "C[0-6]|C7[0-5]", NLHoog_kank := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "Q90", NLHoog_down := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "E66", NLHoog_obes := 1]

R06 = hosp3 %>% filter(opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "R06") %>% select(RINPERSOON, LBZIdopname) %>% mutate(NLHoog_R06 = 1) %>% distinct()
hosp3 = merge(hosp3, R06, all=T, by=c("RINPERSOON", "LBZIdopname"))
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & NLHoog_R06 == 1 & LBZIcd10diag %ilike% "G", NLHoog_neur := 1]
hosp3$NLHoog_R06 <- NULL

# Netherlands medium risk group
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "Z950|I0[0-2]|I0[5-9]|D511|D213|Q2[0-8]|P293|I0[0-2]|I2[0-5]|I[3-4]|I5[0-2]", NLMed_cvd := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "E[10:14]", NLMed_DM := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "B[20:24]", NLMed_HIV := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "B170|B18[0-1]|D[5-8]|E2[4-7]|K5[0-1]|K7[0-7]|M0|M1[0-4]|M353", NLMed_verwee := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "N[0-3]", NLMed_nier := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "A1[5-9]|C3[0-4]|C39|D86|E84|J|Q3[0-4]", NLMed_lucht := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "G|I6", NLMed_neur := 1]
hosp3[age < 60 & opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "F106|F03|F0[0-1]", NLMed_demen := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "Z962", NLMed_coch := 1]

# ECDC high risk group
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "A5201|B376|B5881|I0[5-9]|I11|I13|I2[0-5]|I269|I27|I[3-4]|I5[0-1]|I97[0-1]|R001|Q2[0-4]|Q25[1-2]|Q26[0-1]|Q268|Q874|R011|R02", ECDC_cvd := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "C[0-8]|C9[0-6]", ECDC_kank := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "E1[0-1]", ECDC_DM := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "I10|I15|I973|I270", ECDC_hyp := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "B20|D8[0-4]|D89[8-9]|Z21|Z94", ECDC_immu := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "A15|J182|J4[0-7]|J[6-8]|J9[0-4]|J96|J99|M3481|M0510", ECDC_lung := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "E6601|E662|E669", ECDC_obe := 1]

# ECDC medium risk group
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "D5|D6[0-4]", ECDC_anaemia := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "Q8901|Q206|Z9081", ECDC_asplenia := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "K70|K7[2-4]|K754|K769", ECDC_liver := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "F01|F03|F05|G3[0-1]|G91|G94", ECDC_dem := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "G70|G737", ECDC_neur := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "M1030|N200|N289|N[0-1]", ECDC_ren := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "M3[0-4]|M355|M35[8-9]|M0[5-6]|M08|M1200", ECDC_reu := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "G93|I6783|I69", ECDC_cva := 1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "A1[5-9]", ECDC_tbc := 1]

# Norway high risk group 
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "C8[1-9]|C9[0-6]|D45|D47", FHIHigh_hemmal :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "Z94[0-4]|Z948", FHIHigh_Organtranspl :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "G1|G2[0-1]|G2[3-4]|G405|G610|G7[0-3]|G800|G80[2-3]|F84[0-1]|Q05[0-6]", FHIHigh_NeurologicalMusculoskeletalDisorders :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "K704|K72", FHIHigh_ChronicLiverDisease :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "D8[0-4]", FHIHigh_Immunodeficiency :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "C[0-7]|C80", FHIHigh_OtherCancer :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "N18[3-5]", FHIHigh_ChronicKidneyLiverDisease_HR :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "Q90", FHIHigh_Morbidity_FHI_ICD10_DownSyndrome :=1]

# Norway medium risk group 
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "E1[0-4]", FHIMed_Diabetes_MR :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "J4[1-7]|J84|J98|E84", FHIMed_ChronicPulmonaryDiseases :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "E66", FHIMed_Obesity :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "I0[5-9]|I2|I3[1-2]|I3[4-7]|I39|I4[0-3]|I46|I4[8-9]|I50", FHIMed_CardiovascularDiseases :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "I6[0-4]|I69[0-4]|I698", FHIMed_Stroke :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "F0|G3[0-1]", FHIMed_Dementia :=1]
hosp3[opndat >= as.IDate(as.Date(indexdate) - years(5)) & LBZIcd10diag %ilike% "G35|M0[5-9]|M1[3-4]|K5[0-1]", FHIMed_CompromisedImmuneFunction :=1]


# Collaps hosp per RINPERSOON.
hosp3 <- hosp3[, !c("opndat", "LBZIdopname", "LBZIcd10diag", "age")]
# Change NA's to zero's.
setnafill(hosp3, fill = 0)
hosp3 <- hosp3[, lapply(.SD, max, na.rm = T), by = RINPERSOON]
setkey(hosp3, RINPERSOON)
length(unique(hosp3$RINPERSOON))
setnafill(hosp3, fill = 0)
setkey(hosp3, RINPERSOON)

# Merge hospital information to the base dataset.
popcovhosp <- fread("H:/9520/Data/Covidhosp_age.csv")
popcovhosp[, indexdate := as.IDate(as.Date(opndat) - days(7))]
setkey(popcovhosp, RINPERSOON, indexdate)
pop_final <- hosp3[popcovhosp]
rm(hosp3, popcovhosp)


# Create variables for risk categories.
pop_final[, NLHoog := 0][NLHoog_hemmal == 1 | NLHoog_sikkel == 1 | NLHoog_dial == 1 | NLHoog_trans == 1 | 
                           NLHoog_aanaf == 1 | NLHoog_kank == 1 | NLHoog_down == 1 | NLHoog_obes == 1 | NLHoog_neur == 1 , NLHoog := 1]
pop_final[NLMed_cvd == 1 | NLMed_DM == 1 | NLMed_HIV == 1 |
            NLMed_verwee == 1 | NLMed_nier == 1 | NLMed_lucht == 1 | NLMed_neur == 1 | NLMed_demen == 1 | NLMed_coch == 1, NLMed := 1][
              is.na(NLMed) == T, NLMed := 0]
pop_final[, NLLaag := 1][NLHoog == 1 | NLMed == 1, NLLaag := 0]
pop_final[NLLaag == 1, NLriskgroup := "laag"][NLMed == 1, NLriskgroup := "medium"][NLHoog == 1, NLriskgroup := "hoog"]

# Second, using the ECDC classification.
pop_final[, ECDCHoog := 0][ECDC_immu == 1 | ECDC_kank == 1 | ECDC_DM == 1 |
                             ECDC_cvd == 1 | ECDC_hyp == 1 | ECDC_lung == 1 | ECDC_obe == 1, ECDCHoog := 1]
pop_final[ECDC_anaemia == 1 | ECDC_asplenia == 1 | ECDC_liver == 1 | ECDC_dem == 1 |
            ECDC_neur == 1 | ECDC_ren == 1 | ECDC_reu == 1 | ECDC_cva == 1 | ECDC_tbc == 1, ECDCMed := 1][
              is.na(ECDCMed) == T, ECDCMed := 0]
pop_final[, ECDCLaag := 1][ECDCHoog == 1 | ECDCMed == 1, ECDCLaag := 0]
pop_final[ECDCLaag == 1, ECDCriskgroup := "laag"][ECDCMed == 1, ECDCriskgroup := "medium"][ECDCHoog == 1, ECDCriskgroup := "hoog"]

# Third, using the FHI (Norwegian) classification.
pop_final[, FHIHoog := 0][FHIHigh_hemmal == 1 | FHIHigh_Organtranspl == 1 | FHIHigh_NeurologicalMusculoskeletalDisorders == 1 |
                            FHIHigh_ChronicLiverDisease == 1 | FHIHigh_Immunodeficiency == 1 | FHIHigh_OtherCancer == 1 | 
                            FHIHigh_ChronicKidneyLiverDisease_HR == 1 | FHIHigh_Morbidity_FHI_ICD10_DownSyndrome ==1, FHIHoog := 1]
pop_final[FHIMed_Diabetes_MR == 1 | FHIMed_ChronicPulmonaryDiseases == 1 | FHIMed_Dementia == 1 | FHIMed_Obesity == 1 |
            FHIMed_CardiovascularDiseases == 1 | FHIMed_Stroke == 1 | FHIMed_CompromisedImmuneFunction == 1, FHIMed := 1][
              is.na(FHIMed) == T, FHIMed := 0]
pop_final[, FHILaag := 1][FHIHoog == 1 | FHIMed == 1, FHILaag := 0]
pop_final[FHILaag == 1, NOriskgroup := "laag"][FHIMed == 1, ECDCriskgroup := "medium"][FHIHoog == 1, NOriskgroup := "hoog"]

table(pop_final$ECDCriskgroup)
table(pop_final$NLriskgroup)
table(pop_final$NOriskgroup)

# Save datafile as .csv.
fwrite(pop_final, file = "H:/9520/Data/RiskGroups_Covidhosp_sens5YP.csv")
