#Summary of UNH Crew Captures for 2026. If using this code for future years/crews, make sure to update your file names and file paths accordingly

#Packages 
library(readr)
library(dplyr)
library(tidyr)
library(lubridate)

#Before running this script, run LDScript_2026, and load in resulting LDA table

LDA2026<-read_csv("~/Desktop/SHARP/END of Season 2026/EndofSeasonLDA/FinalLDA2026.csv")

#Load capture data and filter for 2026 only
Captures <- read_csv("~/Downloads/Captures 10132026-1157.csv") #imports all captures from SHARP database (edit your file path as needed, this is just from my downloads folder)
Captures2026<-Captures %>%
  mutate('Capture Date'= mdy(`Capture Date`)) %>% #makes date column a DateTime object
  filter(`Capture Date` > mdy("05/01/26")) #selects only captures after 5/1/26

#Load list of sites and other identifying info
Sitelist<-read_csv("~/Desktop/SHARP/END of Season 2026/Sitelist_by_crew_2026.csv")

#Join the LDA species ID to the captures list for 2026

Captures2026<- LDA2026 %>% 
  dplyr::select(Band_Number, LDA_classification) %>%
  dplyr::right_join(
    Captures2026,
    by = dplyr::join_by(Band_Number == `Band Num`),
    relationship = "many-to-many") %>%
  dplyr::mutate(
    LDA_classification = dplyr::coalesce(
      LDA_classification,
      Species))
#Create list of UNH sites (optionally subset by crew, state, etc. Here it is set up for 2026 crews). It is important that you use the SITE CODE exactly as listed in the SHARP demo database, as R is case-sensitive. 
#Do not forget to include demo site (eg CL for Chapmans Landing) and point numbers for Rapid points at each site

NHME<-c("FB", "LU", "DI",
        "37708_P45", "37708_HRC060", "RC", "38101_HRC095", "38101_HRC093", "FB: 38101_HHO489",
        "38101_HHO488", "38101_P20", "38101_HRC094", "208661_P9", "38101_HHO496", "BOURNE", "38101_HHO485", 
        "38101_HRC091","38101_P35")
CL<-c("CL", "CL_RD", "CN", "Chapman's North", "209054_p22")
NHRapid<-c("HN","208662_P27", "209055_P3", "209448_HHA008", "40458_HHA005", "209448_P20", "209448_P22",
           "40851_HHA027", "209055_P22")
MA<-c("PR", "PKR", "210234_P28", "210234_HMI024", "41638_DMA2", "41638_P29", "41638_HMI030", "41638_HSH045", "210234_P34", "41638_HMI032",
      "41638_HPR013", "41638_P47", "42031_P34", "42031_P27", "42031_P29")
Maquoit_Weskeag<-c("33780_P20","31427_P20", "31427_P22", "31427_P24", "31427_HHO154", "31427_HHO156")

#Combining all crew lists to create a big UNH list
UNH <-c(NHME, CL, NHRapid, MA, Maquoit_Weskeag)

#Running this script for NHME Crew Captures Only
#Filter to select only tidal marsh sparrows
NHMECaptures<-Captures2026 %>%
  filter(`Site Code` %in% NHME) %>%
  filter(Species %in% c("SALS", "NESP", "STSP", "SESP"))

#Create a table of total captures across NHME sites 
Captures_Table_NH_caps<-NHMECaptures%>%
  distinct(`Band_Number`, `Site Name`, `Site Code`, `Age`, `Sex`, `LDA_classification`)%>% ##this counts each individual one time per location where they were captured
  group_by(`Site Name`, `Site Code`,  `Sex`, `Age`,`LDA_classification`) %>%
  summarize(Total_Observed = n())

#Create a table of total recaps across NHME sites
Captures_Table_NH_recaps<-NHMECaptures%>%
  filter(Recap == "Y") %>%
  distinct(`Band_Number`, `Site Name`, `Site Code`,  `Sex`, `Age`, `LDA_classification`)%>% ##this counts each individual one time per
  group_by(`Site Name`, `Site Code`,  `Sex`, `Age`, `LDA_classification`) %>%
  summarize(Total_Recap = n())

#Combine the tables above into a singular table by point/site, with total captures by 
#point/species/age/sex in each column, and total recaps for these in parentheses
Captures_Table_NH_all<-Captures_Table_NH_caps %>%
  left_join(Captures_Table_NH_recaps, by = c("Site Name", "Site Code", "Sex", "Age", "LDA_classification")) %>%
  group_by(`Site Name`, `Site Code`,  `Sex`, `Age`,`LDA_classification`) %>%
  mutate(Total_Recap = replace_na(Total_Recap, 0))%>%
  mutate(Total_Captures_All = paste(Total_Observed, "(", Total_Recap, ")", sep = " ")) %>%
  dplyr::select(`Site Name`, `LDA_classification`,  `Sex`, `Total_Captures_All`)%>%
  pivot_wider(names_from = LDA_classification, values_from = Total_Captures_All)

#Combining tables with sitelist for easier subsetting
NH_Captures_Table_With_Site_Info<-Captures_Table_NH_all %>%
  left_join(Sitelist, by="Site Code") %>%
  dplyr::select(State, Crew, `Associated Demo/Larger Site`, `Site Code`, `Site Name`, Purpose, Age, Sex, SALS, NESP, STSP) #This line ensures that the data are all in this order for easy subsetting



write_csv(NH_Captures_Table_With_Site_Info, "~/Desktop/SHARP/END of Season 2026/NHCaptureTotals2026.csv")


#Running this script for All Crew Captures

#Filter to select only tidal marsh sparrows
UNHCaptures<-Captures2026 %>%
  filter(`Site Code` %in% UNH) %>%
  filter(Species %in% c("SALS", "NESP", "STSP", "SESP"))

#Create a table of total captures across NHME sites 
Captures_Table_UNH_caps<-UNHCaptures%>%
  distinct(`Band_Number`, `Site Name`, `Site Code`, `Age`, `Sex`, `LDA_classification`)%>% ##this counts each individual one time per location where they were captured
  group_by(`Site Name`, `Site Code`,  `Sex`, `Age`,`LDA_classification`) %>%
  summarize(Total_Observed = n())

#Create a table of total recaps across NHME sites
Captures_Table_UNH_recaps<-UNHCaptures%>%
  filter(Recap == "Y") %>%
  distinct(`Band_Number`, `Site Name`, `Site Code`,  `Sex`, `Age`, `LDA_classification`)%>% ##this counts each individual one time per
  group_by(`Site Name`, `Site Code`,  `Sex`, `Age`, `LDA_classification`) %>%
  summarize(Total_Recap = n())

#Combine the tables above into a singular table by point/site, with total captures by point/species/age/sex in each column, and total recaps for these in parentheses
Captures_Table_UNH_all<-Captures_Table_UNH_caps %>%
  left_join(Captures_Table_UNH_recaps, by = c("Site Name", "Site Code", "Sex", "Age", "LDA_classification")) %>%
  group_by(`Site Name`, `Site Code`,  `Sex`, `Age`,`LDA_classification`) %>%
  mutate(Total_Recap = replace_na(Total_Recap, 0))%>%
  mutate(Total_Captures_All = paste(Total_Observed, "(", Total_Recap, ")", sep = " ")) %>%
  dplyr::select(`Site Name`, `LDA_classification`,  `Sex`, `Total_Captures_All`)%>%
  pivot_wider(names_from = LDA_classification, values_from = Total_Captures_All)


#Combining tables with sitelist for easier subsetting
Captures_Table_With_Site_Info<-Captures_Table_UNH_all %>%
  right_join(Sitelist, by="Site Code") %>%
  dplyr::select(State, Crew, `Associated Demo/Larger Site`, `Site Code`, `Site Name`, Purpose, Age, Sex, SALS, NESP, STSP) #This line ensures that the data are all in this order for easy subsetting


