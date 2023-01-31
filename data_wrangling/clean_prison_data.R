##Cleaning the Census of State and Federal Adult Correctional Facilities data

#Setup
require(tidyverse)
require(tidycensus)
setwd("~/GitHub/hate-crime-peoplehood/data_wrangling/")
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
##Florida
to_clean[39, "county_name"] <- 'Palm Beach'
to_clean[40, "county_name"] <-'Pinellas'
to_clean[41:42, "county_name"] <-'Palm Beach'
to_clean[43, "county_name"] <- 'Broward'
to_clean[44, "county_name"] <- 'Pinellas'
to_clean[45, "county_name"] <- 'Miami-Dade'
to_clean[46, "county_name"] <- 'Broward'
to_clean[47, "county_name"] <- 'Pinellas'
to_clean[48, "county_name"] <- 'Walron'
to_clean[49, "county_name"] <- 'Marion'
to_clean[50, "county_name"] <- 'Baker'
to_clean[51, "county_name"] <- 'Hardee'
to_clean[52:53, "county_name"] <- 'Baker'
to_clean[54, "county_name"] <- 'Walron'
to_clean[55:56, "county_name"] <- 'Sumter'
to_clean[57, "county_name"] <- 'Marion'
to_clean[58:59, "county_name"] <- 'Sumter'
##Georgia
to_clean[60, "county_name"] <-'Montgomery'
to_clean[61, "county_name"] <-'Walker'
to_clean[62, "county_name"] <-'Telfair'
to_clean[63, "county_name"] <-'Telfair'
##Iowa
to_clean[64, "county_name"] <-'Pottawattamie'
to_clean[65, "county_name"] <-'Marshall'
to_clean[66, "county_name"] <-'Pottawattamie'
to_clean[67, "county_name"] <-'Henry'
##Idaho
to_clean[68, "county_name"] <-'Fremont'
##Illinois
to_clean[69, "county_name"] <-'St. Clair'
to_clean[70, "county_name"] <-'Brown'
to_clean[71, "county_name"] <-'Randolph'
##Indiana
to_clean[72, "county_name"] <-'Perry'
##Kentucky
to_clean[73, "county_name"] <-'Knott'
to_clean[74, "county_name"] <-'Pike'
to_clean[75, "county_name"] <-'Oldham'
##Louisiana
to_clean[76, "county_name"] <-'Iberville'
to_clean[77, "county_name"] <-'West Feliciana'
##Massachusetts
to_clean[78:79, "county_name"] <-'Suffolk'
to_clean[80, "county_name"] <-'Norfolk'
to_clean[81:82, "county_name"] <-'Middlesex'
to_clean[83, "county_name"] <-'Norfolk'
to_clean[84:86, "county_name"] <-'Middlesex'
to_clean[87, "county_name"] <-'Norfolk'
##Maryland
to_clean[88, "county_name"] <-"St. Mary's"
to_clean[89:90, "county_name"] <-'Somerset'
##Maine
to_clean[91, "county_name"] <-'Cumberland'
to_clean[92, "county_name"] <-'Knox'
to_clean[93, "county_name"] <-'Penobscot'
to_clean[94, "county_name"] <-'Cumberland'
to_clean[95, "county_name"] <-'Knox'
##Michigan
to_clean[96, "county_name"] <-'Gratiot'
to_clean[97, "county_name"] <-'Muskegon'
to_clean[98, "county_name"] <-'Macomb'
to_clean[99:100, "county_name"] <-'Chippewa'
to_clean[101, "county_name"] <-'Gratiot'
##Minnesota
to_clean[102, "county_name"] <-'Itasca'
to_clean[103, "county_name"] <-'Sherburne'
##Misssouri
to_clean[104:106, "county_name"] <-'St. Louis'
to_clean[107, "county_name"] <-'Cole'
to_clean[108, "county_name"] <-'Buchanan'
to_clean[109, "county_name"] <-'Cole'
##Mississippi
to_clean[110, "county_name"] <-'Sunflower'
##Montana
to_clean[111:112, "county_name"] <-'Deer Lodge'
##North Carolina
to_clean[113, "county_name"] <-'Forsyth'
to_clean[114, "county_name"] <-'Wilkes'
to_clean[115, "county_name"] <-'Buncombe'
to_clean[116:117, "county_name"] <-'Caswell'
to_clean[118, "county_name"] <-'Warren'
to_clean[119, "county_name"] <-'Pasquotank'
to_clean[120, "county_name"] <-'Halifax'
##New Jersey
to_clean[121, "county_name"] <-'Passaic'
to_clean[122, "county_name"] <-'Middlesex'
to_clean[123, "county_name"] <-'Mercer'
to_clean[124, "county_name"] <-'Hunterdon'
to_clean[125:126, "county_name"] <-'Burlington'
to_clean[127:128, "county_name"] <-'Cumberland'
to_clean[129, "county_name"] <-'Burlington'
##Nevada
to_clean[130:134, "county_name"] <-'Clark'
#New York
to_clean[135, "county_name"] <-'Essex'
to_clean[136, "county_name"] <-'Seneca'
to_clean[137, "county_name"] <-'Queens'
to_clean[138, "county_name"] <-'Chemung'
to_clean[139, "county_name"] <-'Clinton'
to_clean[140, "county_name"] <-'Sullivan'
to_clean[141:142, "county_name"] <-'Orange'
to_clean[143, "county_name"] <-'Essex'
to_clean[144, "county_name"] <-'Greene'
to_clean[145, "county_name"] <-'Erie'
to_clean[146, "county_name"] <-'Sullivan'
to_clean[147, "county_name"] <-'Jefferson'
to_clean[148, "county_name"] <-'Franklin'
to_clean[149, "county_name"] <-'Washington'
to_clean[150, "county_name"] <-'St. Lawrence'
to_clean[151, "county_name"] <-'Cayuga'
to_clean[152, "county_name"] <-'Dutchess'
to_clean[153, "county_name"] <-'Livingston'
to_clean[154, "county_name"] <-'Erie'
to_clean[155, "county_name"] <-'Oneida'
to_clean[156, "county_name"] <-'Seneca'
to_clean[157, "county_name"] <-'Wyoming'
to_clean[158:159, "county_name"] <-'Franklin'
to_clean[160, "county_name"] <-'Washington'
to_clean[161, "county_name"] <-'Oneida'
to_clean[162, "county_name"] <-'Westchester'
to_clean[163, "county_name"] <-'Greene'
to_clean[164, "county_name"] <-'Dutchess'
to_clean[165, "county_name"] <-'Wyoming'
to_clean[166, "county_name"] <-'Clinton'
##Ohio
to_clean[167, "county_name"] <-'Belmont'
##Oklahoma
to_clean[168, "county_name"] <-'Le Flore'
##Pennsylvania
to_clean[169, "county_name"] <-'Clearfield'
to_clean[170, "county_name"] <-'Luzerne'
to_clean[171, "county_name"] <-'Union'
to_clean[172, "county_name"] <-'Crawford'
to_clean[173, "county_name"] <-'Fayette'
to_clean[174, "county_name"] <-'Luzerne'
to_clean[175, "county_name"] <-'Northumberland'
##South Carolina
to_clean[176, "county_name"] <-'Charleston'
to_clean[177, "county_name"] <-'McCormick'
to_clean[178, "county_name"] <-'Clarendon'
to_clean[179, "county_name"] <-'Williamsburg'
##Tennessee
to_clean[180, "county_name"] <-'Hickman'
##Texas
to_clean[181, "county_name"] <-'Nueces'
to_clean[182, "county_name"] <-'Travis'
to_clean[183, "county_name"] <-'Nueces'
to_clean[184, "county_name"] <-'Tarrant'
to_clean[185, "county_name"] <-'Travis'
to_clean[186:189, "county_name"] <-'Anderson'
##Utah
to_clean[190:194, "county_name"] <-'Salt Lake'
#Virginia
to_clean[195, "county_name"] <-'Stafford'
to_clean[196, "county_name"] <-'Rockingham'
to_clean[197, "county_name"] <-'Richmond'
to_clean[198, "county_name"] <-'Chesterfield'
to_clean[199, "county_name"] <-'Goochland'
to_clean[200, "county_name"] <-'Chesterfield'
to_clean[201, "county_name"] <-'Powhatan'
to_clean[202, "county_name"] <-'Mecklenburg'
to_clean[203, "county_name"] <-'Powhatan'
to_clean[204, "county_name"] <-'Buchanan'
to_clean[205, "county_name"] <-'Richmond'
to_clean[206, "county_name"] <-'Culpeper'
to_clean[207, "county_name"] <-'Fluvanna'
to_clean[208:209, "county_name"] <-'Prince George'
##Vermont
to_clean[210, "county_name"] <-'Chittenden'
to_clean[211, "county_name"] <-'Caledonia'
to_clean[212, "county_name"] <-'Franklin'
to_clean[213, "county_name"] <-'Windsor'
##Washington
to_clean[214, "county_name"] <-'Thurston'
##Wisconsin
to_clean[215, "county_name"] <-'Outagamie'
to_clean[216, "county_name"] <-'Jackson'
to_clean[217:219, "county_name"] <-'Winnebago'
to_clean[220, "county_name"] <-'Chippewa'
to_clean[221, "county_name"] <-'Crawford'
to_clean[222, "county_name"] <-'Jackson'
##West Virginia
to_clean[223, "county_name"] <-'Kanawha'
to_clean[224, "county_name"] <-'Fayette'
to_clean[225, "county_name"] <-'Harrison'
to_clean[226, "county_name"] <-'Mason'
to_clean[227, "county_name"] <-'Pleasants'
to_clean[228, "county_name"] <-'Fayette'
to_clean[229:230, "county_name"] <-'Preston'

#Re-Merge
prison_data <- prison_data_a %>% full_join(to_clean)
prison_data <- prison_data %>% rename("state" = "state_name")
write.csv(prison_data, "prison_data.csv", row.names = F)
