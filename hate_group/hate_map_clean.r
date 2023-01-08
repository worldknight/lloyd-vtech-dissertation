#Hate Crime as Attacks on Peoplehood
#Jonathan A. LLoyd
#Virginia Tech Department of Sociology
#Last Updated: 12.07.2022

#Setup
require(tidyverse)
require(tigris)
require(tidycensus)
require(readr)
require(stringr)

##tidycensus::census_api_key("YOUR KEY", install = T)
setwd("~/GitHub/hate-crime-peoplehood/hate_group/")
states <- unique(fips_codes$state_name)[1:51]

#Data Import
hate_groups <- read_csv("splc-hate-groups-2020.csv")

#Removing groups with no city
hate_groups_clean <- hate_groups %>% filter(!is.na(hate_groups$City))
hate_groups_clean <- as.data.frame(hate_groups_clean)


#Removing unnecessary columns and converting to data frame.
hate_groups_clean <- hate_groups_clean %>% select(-c("Statewide", "Year", "Group", "Headquarters"))
hate_groups_clean <- as.data.frame(hate_groups_clean)
names(hate_groups_clean) <- tolower(names(hate_groups_clean))
colnames(hate_groups_clean)[c(3)] <- c("state_name")
hate_groups_clean <- hate_groups_clean[hate_groups_clean$state_name %in% states,]

#Mapping Cities to Counties
##Get dictionary file 
US <- read_csv("~/Github/hate-crime-peoplehood/county_map.csv")
US_mapping <- US %>% select(., c("city", "state_name", "county_name"))
US_mapping <- US_mapping[US_mapping$state_name %in% states,]


##Find counties
hg_data <- split(hate_groups_clean, hate_groups_clean$state_name)
county_mapping <- split(US_mapping, US_mapping$state_name)
state_names <- names(hg_data)

for (state in state_names) {
  hg_state <- hg_data[[state]]
  mapping_state <- county_mapping[[state]]
  hg_state$city <- str_trim(hg_state$city)
  hg_state$state_name <- str_trim(hg_state$state_name)
  mapping_state$city <- str_trim(mapping_state$city)
  mapping_state$state_name <- str_trim(mapping_state$state_name)
  hg_state$city <- tolower(hg_state$city)
  hg_state$state_name <- tolower(hg_state$state_name)
  mapping_state$city <- tolower(mapping_state$city)
  mapping_state$state_name <- tolower(mapping_state$state_name)
  merged_state <- full_join(hg_state, mapping_state, by=c("city", "state_name"))
  if (state == state_names[1]) {
    merged_all <- merged_state
  } else {
    merged_all <- rbind(merged_all, merged_state)
  }
}
merged_all <- merged_all[!duplicated(merged_all), ]
merged_all <- merged_all %>% drop_na(title)
hate_groups_clean <- hate_groups_clean %>% arrange(., title, city)
merged_all<- merged_all %>% arrange(., title, city)
merged_all <- merged_all[-c(44, 555),]
rownames(merged_all) <- 1:nrow(merged_all)

#Update 36 unassigned counties


#Export
write.csv(merged_all, "hg_data.csv", row.names = F)

