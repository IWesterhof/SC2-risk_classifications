###############################################################################
# Manuscript:  Medical risk classification for severe COVID-19 based on chronic 
#           medical conditions: comparative analysis of classifications, 
#           by I. Westerhof et al.
# Code:     Run all codes
# Author:   Ilse Westerhof
# R-version: 4.2.3
###############################################################################

rm(list=ls())

### 1. Load packages
library(haven); library(dplyr); library(readxl); library(readr); library(tidyr);
library(data.table); library(ggplot2)

### 2. Set working directory
# this.dir <- dirname(parent.frame(2)$ofile)
setwd("N:/durable/Ilse/")

### 3. Set directory for temp files
Sys.setenv(TMPDIR = "N:\\durable\\Ilse\\temp")
unlink(tempdir(), recursive = TRUE)
tempdir()

### 4. Run codes
source("1. Baseline.R")

source("2. Add hospital data.R")

source("3. Define risk category_full population.R") 

source("4. Define risk category_hosp patients.R") 

source("5. Define risk category_deceased patients.R") 

### 5. Analyses and generate tables and figures
source("6. Results full population.R") 

source("7. Results hosp patients.R") 

source("8. Results deceased patients.R")

##### End #####