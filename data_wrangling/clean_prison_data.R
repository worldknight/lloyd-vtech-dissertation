##Cleaning the Census of State and Federal Adult Correctional Facilities data

#Setup
require(tidyverse)
require(tidycensus)
require(crosstable)
states <- unique(fips_codes$state)[1:51]
load("38325-0001-Data.rda")
prison_data <- as.data.frame(da38325.0001)

#Load county mapping file
US <- read_csv("county_map.csv")
US <- as.data.frame(US)
US_mapping <- US %>% select(., c("city", "state_id", "county_name"))
US_mapping <- US_mapping %>% rename ("state_name" = "state_id")
US_mapping <- US_mapping[US_mapping$state %in% states,]
county_mapping <- split(US_mapping, US_mapping$state)

#Upcode prison population to county level
prison_counts <- prison_data %>% select(c("V007", "V008", "V074")) %>% rename ("city" = "V007", "state_name" = "V008", "prison_pop" = "V074")
prison_counts <- as.data.frame(prison_counts)
prison_counts <- na.omit(prison_counts)
prison_data <- split(prison_counts, prison_counts$state)
state_names <- names(prison_data) 
state_names <- state_names[-1]
for (state in state_names) {
  prison_state <- prison_data[[state]]
  mapping_state <- county_mapping[[state]]
  prison_state$city <- str_trim(prison_state$city)
  prison_state$state_name <- str_trim(prison_state$state_name)
  mapping_state$city <- str_trim(mapping_state$city)
  mapping_state$state_name <- str_trim(mapping_state$state_name)
  prison_state$city <- tolower(prison_state$city)
  prison_state$state_name <- tolower(prison_state$state_name)
  mapping_state$city <- tolower(mapping_state$city)
  mapping_state$state_name <- tolower(mapping_state$state_name)
  merged_state <- full_join(prison_state, mapping_state, by=c("city", "state_name"))
  if (state == state_names[1]) {
    merged_all <- merged_state
  } else {
    merged_all <- rbind(merged_all, merged_state)
  }
}
prison_data <- merged_all %>% distinct()
prison_data <- prison_data %>% drop_na(prison_pop)
to_clean <- prison_data[is.na(prison_data$county_name),]
prison_data_a <- prison_data %>% drop_na(county_name)

#Substituting County Names
##Alaska
to_clean[1, "county_name"] <- 'Anchorage'
##Alabama
to_clean[2, "county_name"] <- 'Mobile'
to_clean[3, "county_name"] <- 'Tallapoosa'
##Arkansas
to_clean[4:5, "county_name"] <- 'Jefferson'
##California
to_clean[6, "county_name"] <- 'Los Angeles'
to_clean[7, "county_name"] <- 'Riverside'
to_clean[8, "county_name"] <- 'Los Angeles'
to_clean[9:10, "county_name"] <- 'Sacramento'
to_clean[11, "county_name"] <- 'San Luis Obispo'
to_clean[12, "county_name"] <- 'Marin'
##Colorado
to_clean[13, "county_name"] <- 'Adams'
to_clean[14, "county_name"] <- 'El Paso'
to_clean[20, "county_name"] <- 'El Paso'
to_clean[15:16, "county_name"] <-'Fremont'
to_clean[18:19, "county_name"] <-'Fremont'
to_clean[21:23, "county_name"] <- 'Fremont'
to_clean[17, "county_name"] <- 'Las Animas'
to_clean[24, "county_name"] <- 'Crowley'
##Connecticut
to_clean[25:27, "county_name"] <- 'New London'
to_clean[28, "county_name"] <- 'Hartford'
to_clean[29, "county_name"] <- 'Tolland'
to_clean[30, "county_name"] <- 'New Haven'
to_clean[31, "county_name"] <- 'Windham'
to_clean[32, "county_name"] <- 'Fairfield'
to_clean[33, "county_name"] <- 'New London'
to_clean[34, "county_name"] <- 'Hartford'
to_clean[35, "county_name"] <- 'New Haven'
to_clean[36, "county_name"] <-'Tolland'
to_clean[37:38, "county_name"] <- 'Hartford'
#Florida
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-
to_clean[2, "county_name"] <-