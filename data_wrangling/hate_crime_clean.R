#Hate Crime as Attacks on Peoplehood
#Jonathan A. LLoyd
#Virginia Tech Department of Sociology
#Last Updated: 01.08.2023

#Setup
#install.pakages("devtools)
#devtools::install_github("ldurazo/kaggler")
require(tidyverse)
require(tidycensus)
require(readr)
require(kaggler)

setwd("~/GitHub/hate-crime-peoplehood/data_wrangling/")
kgl_auth(creds_file = 'kaggle.json')
response <- kgl_datasets_download_all(owner_dataset = "sergejnuss/united-states-cities-database")
hate_crime <- read_csv("hate_crime.csv")
states <- unique(fips_codes$state)[1:51]


#Stratifying & Cleaning HC Data
hate_crime_clean <- hate_crime %>% filter(., DATA_YEAR == 2020)
hate_crime_clean <- hate_crime_clean %>% select(-c(1:3, 8:12, 14:20, 23, 27:28))
hate_crime_clean <- as.data.frame(hate_crime_clean)
hate_crime_clean <- hate_crime_clean %>% filter(., BIAS_DESC != 'Anti-White')
hate_crime_clean <- hate_crime_clean[hate_crime_clean$STATE_ABBR %in% states,]


#Mapping Cities to Counties
##Get and clean dictionary file 
download.file(response[["url"]], "archive.zip", mode = "wb")
unzip_result <- unzip("archive.zip", overwrite = T)
US <- read.csv("./uscities.csv")
US <- US %>% select(c("city", "state_name", "state_id", "county_name"))
write.csv(US, "county_map.csv", row.names = F)
US_mapping <- US %>% select(-c("state_name"))


##Match columns
### Note: Both federal cases included were FBI led.
city_cases <-  hate_crime_clean %>% filter(., AGENCY_TYPE_NAME == 'City') %>% select(., -c("PUB_AGENCY_UNIT"))
colnames(city_cases)[c(1, 3)] <- c("city", "state_id")

##Find counties
county_mapping <- US_mapping %>% group_split(state_id)
hc_data <- city_cases %>% group_split(state_id)

##Thank you ChatGPT for helping with this loop.
for (i in seq_along(hc_data)) {
  hc_state <- hc_data[[i]]
  mapping_state <- county_mapping[[i]]
  merged_state <- merge(hc_state, mapping_state, by =c("city", "state_id"))
    if (i == 1){
      merged_cities <- merged_state
    } else {
        merged_cities <- rbind(merged_cities, merged_state)
    }
  }
#Adding County-level and federal-level cases
federal_cases <- hate_crime_clean %>% filter(., AGENCY_TYPE_NAME == 'Federal') %>% select(., -c("PUB_AGENCY_NAME"))
colnames(federal_cases)[c(1,3)] <- c("city", "state_id")
federal_cases$county_name <- 'Maricopa'
merged_fed_cities <- rbind(merged_cities, federal_cases)

county_cases <- hate_crime_clean %>% filter(., AGENCY_TYPE_NAME == 'County') %>% select(., -c("PUB_AGENCY_UNIT"))
colnames(county_cases)[c(1, 3)] <- c("county_name", "state_id")
county_cases$city <- 'None'
merged_cities_and_counties= rbind(merged_fed_cities, county_cases)
names(merged_cities_and_counties) <- tolower(names(merged_cities_and_counties))
merged_cities_and_counties <- merged_cities_and_counties[!duplicated(merged_cities_and_counties),]
merged_cities_and_counties <- merged_cities_and_counties[order(merged_cities_and_counties$city, merged_cities_and_counties$state, decreasing =  T),]

#Export
write.csv(merged_cities_and_counties, "hc_data.csv")