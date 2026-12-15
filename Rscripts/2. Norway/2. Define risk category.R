###############################################################################
# Manuscript:  Medical risk classification for severe COVID-19 based on chronic 
#           medical conditions: comparative analysis of classifications, 
#           by I. Westerhof et al.
# Code:     Create RData of diseases per person
# Author:   Ilse Westerhof
# R-version: 4.2.3
###############################################################################


################        Create function with comorbidity/risk group definitions        ################
### Overview Codes w explanations
#ICD-10 codes: https://www.icd10data.com/ICD10CM/Codes
#ICPC-2 codes: https://www.icgp.ie/speck/properties/asset/asset.cfm?type=Document&id=82773A16-10B1-4160-8DC42D8F5509EFA2&property=document&filename=ICPC2.pdf&revision=tip&mimetype=application%2Fpdf&app=icgp&disposition=inline
#ICPC-2 code number 70-99 applies to disease diagnoses; code number 1-29 applies to symptoms and complaints

RiskgroupDefinitions <- function(DiseaseOverview, mutation) { DiseaseOverview %>%
    
    mutate(diagnosekodeverk = ifelse(grepl("ICPC-2", diagnosekodeverk), "ICPC-2", diagnosekodeverk)) %>%
    mutate(Codeletter = substr(Code, 1, 1)) %>%  mutate(Codenr = substr(Code, 2, 3)) %>% mutate(Codenr = as.numeric(Codenr)) %>% 
    
# Norway definition FHI definition FHI march 2021
    mutate(Morbidity_FHI_ICD10 = ifelse(diagnosekodeverk=="ICD-10"  & (grepl("Z940|Z941|Z942|Z943|Z944|Z948", diagnose)), "Organtranspl_HR", NA)) %>%     # Organtranspl_HR (Organtransplantasjon)
    mutate(Morbidity_FHI_ICD10 = ifelse(diagnosekodeverk=="ICD-10"  & grepl("G1|G20|G21|G23|G24|G405|G610|G70|G71|F72|F73|G800|G802|G803|F840|F841|Q050|Q051|Q052|Q053|Q054|Q055|Q056", diagnose), "NeurologicalMusculoskeletalDisorders_HR", Morbidity_FHI_ICD10)) %>% 
    mutate(Morbidity_FHI_ICD10 = ifelse(diagnosekodeverk=="ICD-10"  & grepl("K704|K72", diagnose), "ChronicLiverDisease_HR", Morbidity_FHI_ICD10)) %>%     # ChronicLiverDisease_HR (Leversvikt)
    mutate(Morbidity_FHI_ICD10 = ifelse(diagnosekodeverk=="ICD-10"  & grepl ("E10|E11|E12|E13|E14", diagnose), "Diabetes_MR", Morbidity_FHI_ICD10)) %>% 
    mutate(Morbidity_FHI_ICD10 = ifelse(diagnosekodeverk=="ICD-10"  & grepl("J41|J42|J43|J44|J45|J46|J47|J84|J98|E84", diagnose), "ChronicPulmonaryDiseases_MR", Morbidity_FHI_ICD10)) %>% 
    mutate(Morbidity_FHI_ICD10 = ifelse(diagnosekodeverk=="ICD-10"  & Code=="E66", "Obesity_MR", Morbidity_FHI_ICD10))  %>%    # Obesity_MR (Fedme)
    mutate(Morbidity_FHI_ICD10 = ifelse(diagnosekodeverk=="ICD-10"  & grepl("C81|C82|C83|C84|C85|C86|C87|C88|C89|C90|C91|C92|C93|C94|C95|C96|D45|D47", diagnose),   "HeamatologicalCancer", Morbidity_FHI_ICD10)) %>%    # HeamatologicalCancer (HematologiskKreft)
    mutate(Morbidity_FHI_ICD10 = ifelse(diagnosekodeverk=="ICD-10"  & grepl ("D80|D81|D82|D83|D84", diagnose), "Immunodeficiency_HR", Morbidity_FHI_ICD10)) %>%     # Immunodeficiency_HR (Immunsviktsykdommer)
    mutate(Morbidity_FHI_ICD10 = ifelse(diagnosekodeverk=="ICD-10"  & grepl("I05|I06|I07|I08|I09|I2|I31|I32|I34|I35|I36|I37|I39|I40|I41|I42|I43|I46|I48|I49|I50", diagnose), "CardiovascularDiseases_MR", Morbidity_FHI_ICD10)) %>% 
    mutate(Morbidity_FHI_ICD10 = ifelse(diagnosekodeverk=="ICD-10"  & grepl ("I60|I61|I62|I63|I64|I691|I692|I693|I694|I698|I690", diagnose), "Stroke_MR", Morbidity_FHI_ICD10)) %>%     # Stroke_MR (Hjerneslag)
    mutate(Morbidity_FHI_ICD10 = ifelse(diagnosekodeverk=="ICD-10"  & grepl("F0|G30|G31", diagnose), "Dementia_MR", Morbidity_FHI_ICD10)) %>%    # Dementia_MR (Demens)
    mutate(Morbidity_FHI_ICD10 = ifelse(diagnosekodeverk=="ICD-10"  & grepl("C0|C1|C2|C3|C4|C5|C6|C7|C80", diagnose), "OtherCancer", Morbidity_FHI_ICD10)) %>%    # OtherCancer (AnnenAktivKreftsykdom), no icpc-2 codes used for this definition
    mutate(Morbidity_FHI_ICD10 = ifelse(diagnosekodeverk=="ICD-10"  & grepl("N183|N184|N185", diagnose), "ChronicKidneyLiverDisease_HR", Morbidity_FHI_ICD10)) %>%     # ChronicKidneyDisease_HR (Nyresvikt)
    mutate(Morbidity_FHI_ICD10 = ifelse(diagnosekodeverk=="ICD-10"  & grepl("G35|M05|M08|M06|M07|M09|M13|M14|K50|K51", diagnose), "CompromisedImmuneFunction_MR", Morbidity_FHI_ICD10)) %>%     # CompromisedImmuneFunction_MR (NedsattImmunforsvar), no icpc-2 codes used for this definition
    mutate(Morbidity_FHI_ICD10 = ifelse(diagnosekodeverk=="ICD-10"  & grepl("Q90", diagnose), "Morbidity_FHI_ICD10_DownSyndrome_HR", Morbidity_FHI_ICD10)) %>% 
  
 # Norway definition FHI definition FHI march 2021 - ICPC-2
    mutate(Morbidity_FHI_ICPC2 = ifelse(diagnosekodeverk=="ICPC-2"  & grepl("T89|T90", diagnose), "Diabetes_MR", NA)) %>% 
    mutate(Morbidity_FHI_ICPC2 = ifelse(diagnosekodeverk=="ICPC-2"  & grepl("R95|R96", diagnose), "ChronicPulmonaryDiseases_MR", Morbidity_FHI_ICPC2)) %>% 
    mutate(Morbidity_FHI_ICPC2 = ifelse(diagnosekodeverk=="ICPC-2"  & Code=="T82", "Obesity_MR", Morbidity_FHI_ICPC2))  %>%    # Obesity_MR (Fedme)
    mutate(Morbidity_FHI_ICPC2 = ifelse(diagnosekodeverk=="ICPC-2"  & grepl ("K74|K75|K76|K77|K78|K82|K83|K87", diagnose), "CardiovascularDiseases_MR", Morbidity_FHI_ICPC2)) %>% 
    mutate(Morbidity_FHI_ICPC2 = ifelse(diagnosekodeverk=="ICPC-2"  & grepl("K90","K91", diagnose), "Stroke_MR", Morbidity_FHI_ICPC2)) %>%     # Stroke_MR (Hjerneslag)
    mutate(Morbidity_FHI_ICPC2 = ifelse(diagnosekodeverk=="ICPC-2"  & Code=="P70", "Dementia_MR", Morbidity_FHI_ICPC2)) %>%  

 # ECDC definition - ICD10
    mutate(Morbidity_ECDC_ICD10 = ifelse((diagnosekodeverk=="ICD-10" & Code=="J45"), "Asthma_Mandatory", NA)) %>% 
    mutate(Morbidity_ECDC_ICD10 = ifelse((diagnosekodeverk=="ICD-10" & (Codeletter=="D" & Codenr>=50 & Codenr <=64)), "Anaemia_Optional", Morbidity_ECDC_ICD10)) %>% 
    mutate(Morbidity_ECDC_ICD10 = ifelse(diagnosekodeverk=="ICD-10" & (grepl("Q8901|Q206|Z9081", diagnose)), "Asplenia_Optional", Morbidity_ECDC_ICD10)) %>% 
    mutate(Morbidity_ECDC_ICD10 = ifelse((diagnosekodeverk=="ICD-10" & grepl("K70|K72|K73|K74|K754|K769", diagnose)), "ChronicLiver_Optional", Morbidity_ECDC_ICD10)) %>% 
    mutate(Morbidity_ECDC_ICD10 = ifelse((diagnosekodeverk=="ICD-10" & grepl("I05|I06|I07|I08|I09|I11|I13|I20|I21|I22|I23|I24|I25|I27|Q20|Q21|Q22|Q23|Q24|A5201|B376|B5881|I26|I970|I971|R001|T81718A|T8172XA|T82817A|T82818A|Q251|Q252|Q260|Q261|Q268|Q874|R011|R02", diagnose)  |
                                      (Codeletter=="I" & Codenr>=30 & Codenr <=51)), "CardiovascularDiseases_Mandatory", Morbidity_ECDC_ICD10)) %>%
    mutate(Morbidity_ECDC_ICD10 = ifelse(diagnosekodeverk=="ICD-10" & grepl("E10|E11", diagnose), "Diabetes_Mandatory", Morbidity_ECDC_ICD10)) %>% 
    mutate(Morbidity_ECDC_ICD10 = ifelse((diagnosekodeverk=="ICD-10" & grepl("I10|I15|I973|I270", diagnose)), "Hypertension_Mandatory", Morbidity_ECDC_ICD10)) %>% 
    mutate(Morbidity_ECDC_ICD10 = ifelse((diagnosekodeverk=="ICD-10" & (grepl("E6601|E662|E669", diagnose))), "Obesity_Mandatory", Morbidity_ECDC_ICD10)) %>% 
    mutate(Morbidity_ECDC_ICD10 = ifelse(diagnosekodeverk=="ICD-10" & grepl("B20|D80|D81|D82|D83|D84|Z21|Z94|D898|D899", diagnose), "Immunodeficiency_Mandatory", Morbidity_ECDC_ICD10)) %>%  
    mutate(Morbidity_ECDC_ICD10 = ifelse(diagnosekodeverk=="ICD-10" & grepl("G70|G737", diagnose), "Neuromuscular_Mandatory", Morbidity_ECDC_ICD10)) %>% 
    mutate(Morbidity_ECDC_ICD10 = ifelse((diagnosekodeverk=="ICD-10" & (grepl("M1030|N200|N289", diagnose) | (Codeletter=="N" & Codenr>=00 & Codenr <=19))) , "Renal_Optional", Morbidity_ECDC_ICD10)) %>% 
    mutate(Morbidity_ECDC_ICD10 = ifelse((diagnosekodeverk=="ICD-10" & grepl("F01|F03|F05|G30|G31|G91|G94", diagnose)), "Dementia_Optional", Morbidity_ECDC_ICD10)) %>% 
    mutate(Morbidity_ECDC_ICD10 = ifelse((diagnosekodeverk=="ICD-10" & grepl("G93|I69|I6783", diagnose)), "Stroke_Optional", Morbidity_ECDC_ICD10)) %>% 
    mutate(Morbidity_ECDC_ICD10 = ifelse(diagnosekodeverk=="ICD-10" & ((Codeletter=="M" & (Codenr>=30 & Codenr <=34)) | grepl("M350|M355|M358|M359|M05|M06|M08|M120", diagnose)), "Rheumatologic_Optional", Morbidity_ECDC_ICD10)) %>% 
    mutate(Morbidity_ECDC_ICD10 = ifelse((diagnosekodeverk=="ICD-10" & (Codeletter=="C" & Codenr>=00 & Codenr <=99)), "Cancer_Mandatory", Morbidity_ECDC_ICD10)) %>% 
    mutate(Morbidity_ECDC_ICD10 = ifelse((diagnosekodeverk=="ICD-10" & ((Codeletter=="J" & ((Codenr>=40 & Codenr <=47) | (Codenr>=60 & Codenr <=94))) |
                                                                    grepl("A15|J96|J99|J182|M3481|M0510", diagnose))), "LungDisease_Mandatory", Morbidity_ECDC_ICD10)) %>% 
    mutate(Morbidity_ECDC_ICD10 = ifelse((diagnosekodeverk=="ICD-10" & (Codeletter=="A" & Codenr>=15 & Codenr <=19)), "Tuberculosis_Optional", Morbidity_ECDC_ICD10))  %>% 
    mutate(Morbidity_ECDC_ICD10 = ifelse(diagnosekodeverk=="ICD-10" & grepl("Q90", diagnose), "DownSyndrome_Optional", Morbidity_ECDC_ICD10)) 
  
  # Dutch definition 
  mutate(Morbidity_RIVM = ifelse(diagnosekodeverk=="ICD-10" & grepl("C8[1-6]|C88|C9[0-6]", diagnose), "NLHoog_hemmal", NA)) %>% 
  mutate(Morbidity_RIVM = ifelse(diagnosekodeverk=="ICD-10" & grepl("D57[0-2]", diagnose), "NLHoog_sikkel", Morbidity_RIVM)) %>% 
  mutate(Morbidity_RIVM = ifelse(diagnosekodeverk=="ICD-10" & grepl("N185", diagnose), "NLHoog_dial", Morbidity_RIVM)) %>% 
  mutate(Morbidity_RIVM = ifelse(diagnosekodeverk=="ICD-10" & grepl("Z94[0-4]|Z948", diagnose), "NLHoog_trans", Morbidity_RIVM)) %>% 
  mutate(Morbidity_RIVM = ifelse(diagnosekodeverk=="ICD-10" & grepl("D83[0-2]|D83[8-9]|D81|D800", diagnose), "NLHoog_aanaf", Morbidity_RIVM)) %>% 
  mutate(Morbidity_RIVM = ifelse(diagnosekodeverk=="ICD-10" & grepl("C[0-6]|C7[0-5]", diagnose), "NLHoog_kank", Morbidity_RIVM)) %>% 
  mutate(Morbidity_RIVM = ifelse(diagnosekodeverk=="ICD-10" & grepl("Q90", diagnose), "NLHoog_down", Morbidity_RIVM)) %>% 
  mutate(Morbidity_RIVM = ifelse(diagnosekodeverk=="ICD-10" & grepl("E66", diagnose), "NLHoog_obes", Morbidity_RIVM)) %>% 
  mutate(Morbidity_RIVM = ifelse(diagnosekodeverk=="ICD-10" & grepl("Z950|I0[0-2]|I0[5-9]|D511|D213|Q2[0-8]|P293|I0[0-2]|I2[0-5]|I[3-4]|I5[0-2]", diagnose), "NLMed_cvd", Morbidity_RIVM)) %>% 
  mutate(Morbidity_RIVM = ifelse(diagnosekodeverk=="ICD-10" & grepl("E[10:14]", diagnose), "NLMed_DM", Morbidity_RIVM)) %>% 
  mutate(Morbidity_RIVM = ifelse(diagnosekodeverk=="ICD-10" & grepl("B[20:24]", diagnose), "NLMed_HIV", Morbidity_RIVM)) %>% 
  mutate(Morbidity_RIVM = ifelse(diagnosekodeverk=="ICD-10" & grepl("B170|B18[0-1]|D[5-8]|E2[4-7]|K5[0-1]|K7[0-7]|M0|M1[0-4]|M353", diagnose), "NLMed_verwee", Morbidity_RIVM)) %>% 
  mutate(Morbidity_RIVM = ifelse(diagnosekodeverk=="ICD-10" & grepl("N[0-3]", diagnose), "NLMed_nier", Morbidity_RIVM)) %>% 
  mutate(Morbidity_RIVM = ifelse(diagnosekodeverk=="ICD-10" & grepl("A1[5-9]|C3[0-4]|C39|D86|E84|J|Q3[0-4]", diagnose), "NLMed_lucht", Morbidity_RIVM)) %>% 
  mutate(Morbidity_RIVM = ifelse(diagnosekodeverk=="ICD-10" & grepl("G|I6", diagnose), "NLMed_neur", Morbidity_RIVM)) %>% 
  mutate(Morbidity_RIVM = ifelse(diagnosekodeverk=="ICD-10" & grepl("F106|F03|F0[0-1]", diagnose), "NLMed_demen", Morbidity_RIVM)) %>% 
  mutate(Morbidity_RIVM = ifelse(diagnosekodeverk=="ICD-10" & grepl("Z962", diagnose), "NLMed_coch", Morbidity_RIVM))
        }

################## KUHR (Primary care); appr 4.2 hours        ################
t1=Sys.time()
table_path <- "N:/durable/VAC4EU datasets/Delivery June-Sep 2024/KUHR/"
folders <- list.dirs(path = table_path, recursive = TRUE, full.names = TRUE) # List all subdirectories
folders <- folders[grepl("201[5-9]|2020", basename(folders))] # Filter to include only folders with years 2018-2024 in their names
files <- unlist(lapply(folders, function(dir) {list.files(path = dir, pattern = "\\.dsv$", full.names = TRUE)}))# List all .dsv files within the selected folders

df <- rbindlist(lapply(files, fread), use.names = TRUE, fill = TRUE); gc() # Read all files and combine into a single data table
                                                                           # create df in appr. 30 min 

# Remove irrelevant columns and rows
df <- df[DIAGNOSEKODEVERK %in% c("ICD-10", "ICPC-2", "ICPC-2B") & !(is.na(DIAGNOSER) |DIAGNOSER=="")]; gc() 
df <- df[, -c(4,7,12:14)]; gc()

# Rename variables
setnames(df, old = c("DIAGNOSER", "DIAGNOSEKODEVERK"), new = c("diagnose", "diagnosekodeverk"))
df[diagnosekodeverk == "ICPC-2B", diagnosekodeverk := "ICPC-2"] 

# add records with multiple diagnosis codes as separate rows
dfmultcodes = df[grepl(",", df$diagnose), ]; gc()  #39,030,652; in appr. 4 min
dfmultcodes <- dfmultcodes %>% separate_rows(diagnose, sep = ", "); gc() #
df = bind_rows(df, dfmultcodes); rm(dfmultcodes); gc() # in appr. 4 min

# format codes and remove irrelevant codes.  
df = df %>%    mutate(Code = substr(diagnose, 1, 3), Codeletter = substr(diagnose, 1, 1), Codenr = substr(diagnose, 2, 3), Codenr = as.numeric(Codenr))
df <- df[!(grepl("ICD-10", diagnosekodeverk) & grepl("S|T|L|O|P|U|R", diagnose))]; gc()
df <- df[!(grepl("ICPC", diagnosekodeverk) & Codenr<70)]; gc() # 265,802,753; appr. 8 min 

## add chronic conditions to codes
df <- RiskgroupDefinitions(df, mutation); gc() # 1 hour, 15 minutes
df <- df[!(is.na(Morbidity_ECDC_ICD10) & is.na(Morbidity_FHI_ICPC2) & is.na(Morbidity_FHI_ICD10) & is.na(Morbidity_RIVM))]; gc() 
df = df %>%     mutate(Morbidity_ECDCValue = ifelse(!is.na(Morbidity_ECDC_ICD10), 1, NA), 
                       Morbidity_FHI_ICPCValue = ifelse(!is.na(Morbidity_FHI_ICPC2), 1, NA), 
                       Morbidity_FHI_ICD10Value = ifelse(!is.na(Morbidity_FHI_ICD10), 1, NA), 
                       Morbidity_RIVMValue = ifelse(!is.na(Morbidity_RIVM), 1, NA)) %>%
  distinct(); gc()

df = df %>%     
  pivot_wider(names_from = Morbidity_FHI_ICD10, values_from = Morbidity_FHI_ICD10Value, names_prefix="Morbidity_FHI_", values_fill = NA) %>%  
  pivot_wider(names_from = Morbidity_FHI_ICPC2, values_from = Morbidity_FHI_ICPCValue, names_prefix="Morbidity_FHI_ICPC2_", values_fill = NA) %>%  
  pivot_wider(names_from = Morbidity_ECDC_ICD10, values_from = Morbidity_ECDCValue, names_prefix="Morbidity_ECDC_", values_fill = NA) %>%  
  pivot_wider(names_from = Morbidity_RIVM, values_from = Morbidity_RIVMValue, names_prefix="Morbidity_RIVM_", values_fill = NA); gc() # remove memory

KUHR = df %>% select(PASIENTLOPENUMMER, DIFFERANSEDAGER, contains("Morbidity_")) %>% select(-ends_with("_NA")); gc()
save(KUHR,   file="1. Data_Classifications/KUHRbydisease.RData");gc()


Sys.time(); Sys.time() - t1

################        NPR (Primary care & hospitalizations)        ################
t1=Sys.time()

Morbiditycodes <- read_delim("N:/durable/VAC4EU datasets/Delivery June-Sep 2024/FHI/NPR/Utleveres/AVTSOMkoder.csv", delim = ";", escape_double = FALSE, trim_ws = TRUE)
dates <- fread("N:/durable/VAC4EU datasets/Delivery June-Sep 2024/FHI/NPR/Utleveres/AVTSOMaktivitet_nokkel.csv",sep = ";",  select = c("lopenr", "nokkel", "aar", "differansedager_inndato"))
NPRAVT <- merge(dates, Morbiditycodes, by=c("lopenr", "nokkel"), all=T); gc();
NPRAVT <- NPRAVT[NPRAVT$aar>=2015]
print("NPRAVT:"); nrow(NPRAVT)
save(NPRAVT,   file="1. Data_Classifications/NPRAVT.RData"); rm(); gc()

Morbiditycodes <- fread("N:/durable/VAC4EU datasets/Delivery June-Sep 2024/FHI/NPR/Utleveres/SOMkoder.csv", sep = ";")
dates <- fread("N:/durable/VAC4EU datasets/Delivery June-Sep 2024/FHI/NPR/Utleveres/SOMaktivitet_nokkel.csv",sep = ";",  select = c("lopenr", "nokkel", "aar", "differansedager_inndato"))
NPRSOM <- merge(dates, Morbiditycodes, by=c("lopenr", "nokkel"), all=T); gc()
NPRSOM <- NPRSOM[NPRSOM$aar>=2015]
print("NPRSOM:"); nrow(NPRSOM)
save(NPRSOM,   file="1. Data_Classifications/NPRSOM.RData"); rm(); gc()

Morbiditycodes <- fread("N:/durable/VAC4EU datasets/Delivery June-Sep 2024/FHI/NPR/Utleveres/TSBkoder.csv", sep = ";")
dates <- fread("N:/durable/VAC4EU datasets/Delivery June-Sep 2024/FHI/NPR/Utleveres/TSBaktivitet_nokkel.csv",sep = ";",  select = c("lopenr", "nokkel", "aar", "differansedager_inndato"))
NPRTSB <- merge(dates, Morbiditycodes, by=c("lopenr", "nokkel"), all=T); gc()
NPRTSB <- NPRTSB[NPRTSB$aar>=2015]
print("NPRTSB:"); nrow(NPRTSB)
save(NPRTSB,   file="1. Data_Classifications/NPRTSB.RData"); rm(); gc()
Sys.time(); Sys.time() - t1

## Load dfs
t1=Sys.time()
load("N:/durable/Ilse/1. Data_Classifications/NPRAVT.RData")
load("N:/durable/Ilse/1. Data_Classifications/NPRSOM.RData")
load("N:/durable/Ilse/1. Data_Classifications/NPRTSB.RData")
NPR = bind_rows(NPRAVT, NPRSOM, NPRTSB); rm(NPRAVT, NPRSOM, NPRTSB); gc()

setnames(NPR, old = c("kodeverdi", "kodenavn"), new = c("diagnose", "diagnosekodeverk"))
  
NPR <- NPR %>%    mutate(Code = substr(diagnose, 1, 3), 
                         Codeletter = substr(diagnose, 1, 1), 
                         Codenr = substr(diagnose, 2, 3), Codenr = as.numeric(Codenr)); gc()
NPR <- RiskgroupDefinitions(NPR, mutation); gc() # 54,324,576, appr. 25 min
NPR <- NPR %>%      
  filter(!(is.na(Morbidity_ECDC_ICD10) & is.na(Morbidity_FHI_ICPC2) & is.na(Morbidity_FHI_ICD10))) %>%
  mutate(Morbidity_ECDCValue = ifelse(!is.na(Morbidity_ECDC_ICD10), 1, NA), 
         Morbidity_FHI_ICPCValue = ifelse(!is.na(Morbidity_FHI_ICPC2), 1, NA), 
         Morbidity_FHI_ICD10Value = ifelse(!is.na(Morbidity_FHI_ICD10), 1, NA)) %>%  
  pivot_wider(names_from = Morbidity_FHI_ICD10, values_from = Morbidity_FHI_ICD10Value, names_prefix="Morbidity_FHI_", values_fill = NA) %>%  
  pivot_wider(names_from = Morbidity_FHI_ICPC2, values_from = Morbidity_FHI_ICPCValue, names_prefix="Morbidity_FHI_ICPC2_", values_fill = NA) %>%  
  pivot_wider(names_from = Morbidity_ECDC_ICD10, values_from = Morbidity_ECDCValue, names_prefix="Morbidity_ECDC_", values_fill = NA) %>%  
  pivot_wider(names_from = Morbidity_RIVM, values_from = Morbidity_RIVMValue, names_prefix="Morbidity_RIVM_", values_fill = NA); gc() 

NPR = NPR %>% rename(PASIENTLOPENUMMER = lopenr, DIFFERANSEDAGER = differansedager_inndato) %>% select(-ends_with("_NA"), -nokkel)# 20631618
save(NPR,   file="N:/durable/Ilse/1. Data_Classifications/NPRbydisease.RData"); gc()
Sys.time(); Sys.time() - t1

### COMBINE KUHR and NPR codes
# Run if there are variables as list
KUHR = KUHR  %>%
      mutate(across(starts_with("Morbidity_"), ~ ifelse(sapply(., function(x) 1 %in% x), 1, NA))) %>%
      mutate(across(everything(), as.numeric)) # appr. 50 min
NPR = NPR  %>%
  mutate(across(starts_with("Morbidity_"), ~ ifelse(sapply(., function(x) 1 %in% x), 1, NA))) %>%
  mutate(across(everything(), as.numeric))

DiseasesPP <- bind_rows(KUHR, NPR); gc() 
rm(KUHR, NPR); gc()
DiseasesPP = DiseasesPP %>% select(-ends_with("_NA"), -all_of(c("aar", "diagnosekodeverk", "kodenr", "diagnose", "Code", "Codeletter", "Codenr"))); gc() 
ref_date <- read_csv("N:/durable/VAC4EU datasets/Delivery June-Sep 2024/Reference_dates_FHI.csv"); gc()
DiseasesPP  = merge(DiseasesPP, ref_date, by.x="PASIENTLOPENUMMER", by.y="lopenr", all.x=T) %>% mutate(date = DIFFERANSEDAGER+ref_date) %>% select(-DIFFERANSEDAGER, -ref_date)


save(DiseasesPP,   file="N:/durable/Ilse/1. Data_Classifications/DiseasesPPbydiseasewithcodes.RData")

##############################################   End   ############################################## 