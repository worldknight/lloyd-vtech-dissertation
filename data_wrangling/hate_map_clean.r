#Hate Crime as Attacks on Peoplehood
#Jonathan A. LLoyd
#Virginia Tech Department of Sociology
#Last Updated: 12.08.2022

#Setup
require(tidyverse)
require(tigris)
require(tidycensus)
require(readr)
require(stringr)

##tidycensus::census_api_key("YOUR KEY", install = T)
setwd("~/GitHub/hate-crime-peoplehood/data_wrangling/")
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

#Update 36 unassigned counties using address information
merged_all[2, "county_name"] <- 'Manatee'
merged_all[7, "county_name"] <- 'New Haven'
merged_all[12, "county_name"] <- 'Hillsborough'
merged_all[13, "county_name"] <- 'Middlesex'
merged_all[25, "county_name"] <- 'Los Angeles'
merged_all[26, "county_name"] <- 'Los Angeles'
merged_all[30, "county_name"] <- 'Brevard'
merged_all[34, "county_name"] <- 'Alamance'
merged_all[46, "county_name"] <- 'Los Angeles'
merged_all[53, "county_name"] <- 'Allegheny'
merged_all[68, "county_name"] <- 'Charles'
merged_all[79, "county_name"] <- 'Ventura'
merged_all[89, "county_name"] <- 'Butler'
merged_all[96, "county_name"] <- 'Bowie'
merged_all[104, "county_name"] <- 'Washington'
merged_all[112, "county_name"] <- 'Los Angeles'
merged_all[114, "county_name"] <- 'Monroe'
merged_all[117, "county_name"] <- 'Floyd'
merged_all[138, "county_name"] <- 'San Bernardino'
merged_all[183, "county_name"] <- 'Howard'
merged_all[278, "county_name"] <- 'Delaware'
merged_all[285, "county_name"] <- 'Queens'
merged_all[293, "county_name"] <- 'Berkeley'
merged_all[316, "county_name"] <- 'Caswell'
merged_all[330, "county_name"] <- 'Burlington'
merged_all[352, "county_name"] <- 'Suffolk'
merged_all[399, "county_name"] <- 'Somerset'
merged_all[412, "county_name"] <- 'Burlington'
merged_all[450, "county_name"] <- 'Travis'
merged_all[471, "county_name"] <- 'Suffolk'
merged_all[498, "county_name"] <- 'Dutchess'
merged_all[521, "county_name"] <- 'Cheshire'
merged_all[540, "county_name"] <- 'Washington'
merged_all[559, "county_name"] <- 'Los Angeles'
merged_all[570, "county_name"] <- 'Wilkes'
merged_all <- merged_all[-137,]
merged_all$county_name <- tolower(merged_all$county_name)

#Export
write.csv(merged_all, "hg_data.csv", row.names = F)