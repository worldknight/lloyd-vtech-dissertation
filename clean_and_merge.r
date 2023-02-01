#Hate Crime as Attacks on Peoplehood
#Jonathan A. LLoyd
#Virginia Tech Department of Sociology
#Last Updated: 01.30.2023

#Setup
require(tidyverse)
require(tigris)
require(ggplot2)
setwd("~/GitHub/hate-crime-peoplehood/")
hg_data <- read_csv("./data_wrangling/hg_data.csv")
hc_data <- read_csv("./data_wrangling/hc_data.csv")
census <- read_csv("./data_wrangling/census_measures.csv")

#Summarize & Merge HC and HG data
state_join <- fips_codes %>% select(c('state', 'state_name')) %>% unique()
hc_data <- hc_data %>% rename("state" = "state_id")
hc_data$county_name = gsub("County Police Department", "", hc_data$county_name)
hc_data$county_name = gsub("Public Safety", "", hc_data$county_name)
hc_data <- hc_data %>% left_join(state_join, by = "state")

hc_data_county <- hc_data %>% group_by(county_name, state_name) %>% summarise(total_hc = sum(n()))
hc_data_county$state_name <- tolower(hc_data_county$state_name)
hc_data_county$county_name <- tolower(hc_data_county$county_name)

hg_data_county <- hg_data %>% group_by(county_name, state_name) %>% summarise(total_hg = sum(n()))

hg_hc_data <- hc_data_county %>% full_join(hg_data_county, by =c( "state_name", "county_name"))
hg_hc_data <- hg_hc_data %>% replace(is.na(.), 0)
hg_hc_data$county_name <- str_trim(hg_hc_data$county_name, side = "right" )

#Standardize Census Data
##Some counties have special characters that don't work with the tolower command.
census$county_name[census$GEOID == 35013] <- 'Dona Ana'
census$county_name <- tolower(census$county_name)
census$state_name <- tolower(census$state_name)

##Standardize Alaskan boroughs, municipalities, and census areas and Louisianan parishes
census$county_name <- gsub(" city and borough", "", census$county_name)
census$county_name <- gsub(" borough", "", census$county_name)
census$county_name <- gsub(" municipality", "", census$county_name)
census$county_name <- gsub (" census area", "", census$county_name)
census$county_name <- gsub(" parish", "", census$county_name)
census <- as.data.frame(census)

##Note Virginian Independent Citites
hg_hc_data <- as.data.frame(hg_hc_data)
hg_hc_data$county_name[777] = "alexandria city"
hg_hc_data$county_name[811] = "danville city"
hg_hc_data$county_name[833] = "harrisonburg city"
hg_hc_data$county_name[861] = "lynchburg city"
hg_hc_data$county_name[866] = "martinsville city"
hg_hc_data$county_name[874] = "newport news city"
hg_hc_data$county_name[876] = "norfolk city"
hg_hc_data$county_name[907] = "virginia beach city"
hg_hc_data$county_name[889] = "roanoke city"

#Merge Data
df <- census %>% full_join(hg_hc_data, by = c("state_name", "county_name"))
df <- df %>% replace(is.na(.), 0)
write.csv(df, "data.csv", row.names = F)

