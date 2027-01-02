# Preample
install.packages("devtools", type = "win.binary")
devtools::install_github("wklimowicz/tidyusoc")

install.packages(c("readr", "readxl", "patchwork", "tidyverse", "tidyusoc", "dplyr", 
                   "stringr", "plm", "fixest", "tsibble", "splines", 
                   "MASS", "OneSampleMR"))

#Install the following packages if missing:
library(readr)
library(readxl)
library(patchwork)
library(tidyverse)
library(tidyusoc)
library(dplyr)
library(stringr)
library(plm)
library(fixest)     
library(tsibble)
library(splines)
library(MASS)
library(OneSampleMR)
library(ivreg2r)
library(parallel)

#Change this to the Data folder's directory C:/.../Data
setwd("C:/Users/tp01040/Downloads/mres_dissertation_roe/Data")

# Compile raw data (run only when adding new variables/data to save compile time)
usoc_convert(
  usoc_directory = "UKDA-6614-spss/spss/spss28",
  new_directory = "rds",
  filter_files = "indresp",
)

rm(list = ls())

custom_mappings <- function(cols) {
  life_sat <- pick_var(c("sclfsato", "lfsato"), cols)
  custom_variables <- tibble::tribble(
    ~usoc_name, ~new_name, ~type,
    "nchild_dv", "numChild", "numeric",
    "aidhh", "aidhh", "factor",
    "sex", "sex", "factor",
    "qfhigh_dv", "qfhigh_dv", "factor",
    "birthy", "birth_year", "numeric",
    "maedqf", "momeduc", "factor",
    "cgwrd_dv", "ability", "factor",
    "nnsib_dv", "numSib", "factor",
    "qfvoc5", "appr", "factor",
    "qfvoc10", "NVQ", "factor",
    "qfvoc12", "ONC", "factor",
    "qfvoc13", "BTEC", "factor",
    "qfvoc14", "SCOTVEC", "factor",
  )
  return(custom_variables)
}

usoc <- usoc_compile(
  directory = "rds",
  extra_mappings = custom_mappings
)

# Clean data (run only when adding new variables/data to save compile time)
source("Code/0_data_cleaning.R")
write_csv(usoc_clean, "C:/Users/tp01040/Downloads/mres_dissertation_roe/Data/usoc_clean.csv")

#Removing everything except for the OG "usoc" dataset
rm(list = setdiff(ls(), c("usoc", "usoc_clean"))) 
gc()

usoc_clean <- read_csv("C:/Users/tp01040/Downloads/mres_dissertation_roe/Data/usoc_clean.csv")

source("Code/1_sample_selection_optimised.R")
source("Code/2_bootstrap_model_lwage.R") # Cohort FE, no year FE
source("Code/2_bootstrap_model_lwage_yearfe.R") #YEar FE, no cohort FE
source("Code/2_bootstrap_model_lwage_pwork.R")
source("Code/plots.R")
source("Code/3_robustness.R")

