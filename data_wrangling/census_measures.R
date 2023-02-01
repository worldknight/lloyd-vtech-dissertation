#Hate Crime as Attacks on Peoplehood
#Jonathan A. LLoyd
#Virginia Tech Department of Sociology
#Last Updated: 01.30.2023

#Setup
setwd("~/GitHub/hate-crime-peoplehood/data_wrangling/")
require(tidyverse)
require(tidycensus)
#tidycensus::census_api_key("put_your_key_here", install = T)
states <- unique(fips_codes$state)[1:51]

#Load in Annual Survey of Jails & Census of State and Federal Adult Correctional Facilities

load("38408-0001-Data.rda")
jail_data <- as.data.frame(da38408.0001)
prison_data <- read_csv("prison_data.csv")

#Defining Census Variables
census_vars = c(
	white = "B03002_003",
	black = "B03002_004",
	american_indian_alaska_native = "B03002_005",
	asian = "B03002_006",
	native_hawaiian_pacific_islander = "B03002_007",
	other = "B03002_008",
	multi_racial = "B03002_009",
	latinx = "B03002_012",
	gini = "B19083_001",
	total_population = "B03001_001"
	)

#Defining Areas and Pulling Data from Census API
acs_data <- get_acs(geography = "county", variables = census_vars, state = states, geometry = F, year = 2020, survey = "acs5", output = "wide") %>% select(-c(ends_with("M")))

education <- get_acs(geography = "county", table = "B15003", state = states, geometry = F, year = 2020, survey = "acs5", output = "wide") %>% select(-c(ends_with("M"))) 
education <- education %>% mutate(low_education = rowSums(education[4:20])) %>% mutate(high_education = rowSums(education[21:27])) %>% select(c("GEOID", "low_education","high_education"))
acs_data <- left_join(acs_data, education, by = "GEOID")

moved_data <- get_acs(geography = "county", table = "B25026", state = states, geometry = F, year = 2020, survey = "acs5", output = "wide") %>% select(-c(ends_with("M"))) 
moved_data <- moved_data %>% mutate(last_five_years = rowSums(across(c("B25026_003E", "B25026_004E", "B25026_010E", "B25026_011E")))) %>% select(c("GEOID", "last_five_years"))
acs_data <- acs_data %>% left_join(moved_data, by = "GEOID")

#Cleaning Data
colnames(acs_data)[3:12] <- gsub(pattern = "E", "", colnames(acs_data)[3:12])
acs_data <- acs_data %>% separate(NAME, into = c("county_name", "state_name"), sep = ", ")
acs_data$county_name <- gsub("County", "", acs_data$county_name)

#Define measures of Social Control
#Inequality is measured by the Gini Index and is included in the ACS data.
acs_data <- acs_data %>% rename("inequality" = "gini") %>% relocate ("inequality", .after = "last_five_years")

#Vertical Segmentation
acs_data <- acs_data %>% mutate(vertical_segmentation = 1 - ((high_education^2 + low_education^2)/(total_population)^2))

#Social Distance
counts_racial <- acs_data[4:11]
calc_blau <- function(x, N){
  N <- sum(x)
  return(1 - sum(x^2)/(N^2));}

acs_data$social_distance <- apply(counts_racial, 1, calc_blau)

#Functional Unity
##This will be measured by an index of the prison and jail populations divided by the total population.
#Merge jail data
jail_data <- jail_data %>% select(c("CNTYFIPS", "TOTPOP")) %>% rename ("GEOID" = "CNTYFIPS", "jail_pop" = "TOTPOP")
jail_data <- jail_data %>% group_by(GEOID) %>% summarise(total_jail_population = sum(jail_pop))
acs_data <- left_join(acs_data, jail_data, by = "GEOID")
acs_data["total_jail_population"][is.na(acs_data["total_jail_population"])] <- 0

##Merge prison data
state_join <- fips_codes %>% select(c('state', 'state_name')) %>% unique()
state_join$state <- tolower(state_join$state)
prison_data <- prison_data %>% left_join(state_join, by = 'state')
prison_data <- prison_data %>% group_by(county_name, state_name) %>% summarize(total_prison_pop = sum(prison_pop))
acs_data <- acs_data %>% left_join(prison_data, by = c('county_name', 'state_name'))
acs_data["total_prison_pop"][is.na(acs_data["total_prison_pop"])] <- 0

##Functional Unity Measure
acs_data$functional_unity = (acs_data$total_jail_population + acs_data$total_prison_pop)/acs_data$total_population
acs_data <- acs_data %>% relocate("functional_unity", .after = "social_distance") %>% relocate("county_name", .after="GEOID") %>% relocate("state_name", .after = "county_name")

#Social Immobility
acs_data$social_immobility = 1 - (acs_data$last_five_years/acs_data$total_population)
acs_data <- acs_data %>% relocate("social_immobility", .after="functional_unity")

##Write to CSV for analytics
write.csv(acs_data, "census_measures.csv", row.names = F)
