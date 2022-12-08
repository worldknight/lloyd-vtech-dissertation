#Hate Crime as Attacks on Peoplehood
#Jonathan A. LLoyd
#Virginia Tech Department of Sociology
#Last Updated: 12.07.2022

#Setup
require(tidyverse)
require(tidycensus)
require(dplyr)
require(tigris)
require(readr)
##tidycensus::census_api_key("YOUR KEY", install = T)
setwd("~/GitHub/hate-crime-peoplehood/hate_group/")

#Data Import
hate_groups <- read_csv("splc-hate-groups-2020.csv")
hate_crime <- read_csv("~/GitHub/hate-crime-peoplehood/hate_crime.csv")

#Removing groups with no city
hate_groups_clean <- hate_groups %>% filter(!is.na(hate_groups$City))

#HG: Removing unnecessary columns and converting to data frame.
hate_groups_clean <- hate_groups_clean %>% select(-c("Statewide", "Year", "Group", "Headquarters"))
hate_groups_clean <- as.data.frame(hate_groups_clean)

#Stratifying Virginia Hate Groups
VA_Hate_Groups <- hate_groups_clean %>% filter(., State == "Virginia")

#Frequency Distribution for Cities
va_hg_freq <- VA_Hate_Groups %>% group_by(., City) %>% summarize(Count=n())
write.csv(va_hg_freq, "hate_group_cities_va.csv", row.names = F)

#Stratifying HC Data to 2020
hate_crime_clean <- hate_crime %>% filter(., DATA_YEAR == 2020)

#Stratifying Virginia Hate Crimes
hate_crime_clean <- hate_crime_clean %>% filter(., STATE_ABBR == 'VA')

#HC: Removing unnecessary columns and converting to data frame.
hate_crime_clean <- hate_crime_clean %>% select(-c(1:3, 5, 7:12, 14:20, 23, 27:28))
hate_crime_clean <- as.data.frame(hate_crime_clean)

#HC: Removing 'Anti-White' Offenses
hate_crime_clean <- hate_crime_clean %>% filter(., BIAS_DESC != 'Anti-White')