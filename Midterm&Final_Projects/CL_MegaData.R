##Attempting to Code for Reporting

#load packages
library(tidyverse)
library(dplyr)
library(lubridate)
library(readr)

#load data
CL_Captures_Raw <- read_csv("CL_Captures_2026_Raw.csv")
View(CL_Captures_Raw)
print(CL_Captures_Raw)
str(CL_Captures_Raw)

#first need to sort out old vs new bands
CL_NRECAP <- CL_Captures_Raw %>%
  filter(Recap == "N") %>%
  mutate(record_id = row_number()) %>%
  relocate(record_id, .before = "Band Num")

str(CL_NRECAP)

#need to get # of AHY/HY captures

#need to get # of NN captures
CL_NNCAP <- CL_Captures_Raw %>%
  filter(Age == "L")
str(CL_NNCAP)

#need to know how many recap from previous years

#need to know how many are SALS + STSP

#need to know sex ratios of SALS + STSP