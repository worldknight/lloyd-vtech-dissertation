#Hate Crime as Attacks on Peoplehood
#Jonathan A. LLoyd
#Virginia Tech Department of Sociology
#Last Updated: 01.12.2023

#Setup
require(tidyverse)
require(tidycensus)
require(segregation)
require(tigris)

##tidycensus::census_api_key("put_your_key_here", install = T)
setwd("~/GitHub/hate-crime-peoplehood/data_wrangling/")
states <- unique(fips_codes$state_code)[1:51]

#Defining Racial Groups
racegroups = c(
	white = "B03002_003",
	black = "B03002_004",
	american_indian_alaska_native = "B03002_005",
	asian = "B03002_006",
	native_hawaiian_pacific_islander = "B03002_007",
	multi_racial = "B03002_008",
	latinx = "B03002_012")

#Defining Areas and Pulling from Census API
acs_data <- get_acs(geography = "county", variables = racegroups, state = states, geometry = F, year = 2020, survey = "acs5", output = "tidy")

#Getting Dissimilarity Measures
diss_index_list <-data.frame(GEOID=character(), racial_group=character(), diss_index=numeric())
for (race in acs_data$variable[acs_data$variable != "white"]){
  group_data <- acs_data %>% filter(variable %in% c("white", race)) %>% group_by(GEOID) 
  diss_index <- data.frame(GEOID=group_data$GEOID, racial_group=race, diss_index=
  dissimilarity(group_data, group="variable", unit="GEOID", weight = "estimate"))
  diss_index_list <- rbind(diss_index_list, diss_index)
  diss_index_list <- unique(diss_index_list)}

diss_index_list <- diss_index_list %>% rename(variable = racial_group)

merged.data <- left_join(acs_data, diss_index_list, by = c("GEOID", "variable")) %>% select(-c("estimate", "moe", "diss_index.stat")) %>% rename(dissimilarity = diss_index.est) %>% filter(variable != "white")

#Printing Results to Table
write.csv(merged.data, "dissimilarity.csv", row.names = F)
