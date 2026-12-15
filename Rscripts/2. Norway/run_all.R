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
source("1. Combine infections, hospitalizations and mortality.R")

source("2. Define risk category.R")

source("3. Add diseases to dataframe Baseline.R") 

source("4. Add diseases to dataframe Inf_hosp_mort.R")

### 5. Analyses and generate tables and figures
source("5. Analyses classifications.R")


##### End #####