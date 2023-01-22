#Hate Crime as Attacks on Peoplehood
#Jonathan A. LLoyd
#Virginia Tech Department of Sociology
#Last Updated: 01.12.2023

#Setup
require(tidyverse)
require(tidycensus)

##tidycensus::census_api_key("put_your_key_here", install = T)
setwd("~/GitHub/hate-crime-peoplehood/data_wrangling/")
states <- unique(fips_codes$state_code)[1:51]

#Defining Census Variables
census_vars = c(
	white = "B03002_003",
	black = "B03002_004",
	american_indian_alaska_native = "B03002_005",
	asian = "B03002_006",
	native_hawaiian_pacific_islander = "B03002_007",
	multi_racial = "B03002_008",
	latinx = "B03002_012",
	rich_1 = "B19001_014",
	rich_2 = "B19001_015",
	rich_3 = "B19001_016",
	rich_4 = "B19001_017",
	poor = "B19001_002",
	total_population = "B03001_001"
	)

#Defining Areas and Pulling Data from Census API
acs_data <- get_acs(geography = "county", variables = census_vars, state = states, geometry = F, year = 2020, survey = "acs5", output = "wide") %>% select(-c(ends_with("M")))

#Cleaning Data  
colnames(acs_data)[3:10] <- gsub(pattern = "E", "", colnames(acs_data)[3:10])

acs_data <- acs_data %>% (mutate(rich = rich_1 + rich_2 + rich_3 + rich_4))



#Define measures of Social Control
#Inequality
acs_data<- acs_data %>% mutate(inequality = 1 - ((rich^2 + poor^2)/total_population^2))

#Vertical Segmentation

#Social Distance
acs_data<- acs_data %>% mutate(social_distance = 1 - ((white^2 + black^2 + american_indian_alaska_native^2 + asian^2 + native_hawaiian_pacific_islander^2 + multi_racial^2 + latinx^2)/total_population^2))

#Functional Unity
##This will be measured by the prison population divided by the total population.

#Immobility