#Hate Crime as Attacks on Peoplehood
#Jonathan A. LLoyd
#Virginia Tech Department of Sociology
#Last Updated: 08.12.2022

#Note: Looping functions are not currently supported with census block data. 

#Setup
require(tidyverse)
require(dplyr)
require(tidycensus)
require(tigris)
require(segregation)
require(sf)
require(ggplot2)
require(data.table)

##tidycensus::census_api_key("YOUR KEY", install = T)
setwd("~/GitHub/hate-crime-peoplehood/census_measures/")

#Defining Racial Groups
racegroups = c(
	white = "B03002_003",
	black = "B03002_004",
	american_indian_alaska_native = "B03002_005",
	asian = "B03002_006",
	native_hawaiian_pacific_islander = "B03002_007",
	multi_racial = "B03002_008",
	latinx = "B03002_012",
	total = "B03002_001")

#Defining Area and Pulling from Census API
va_acs_data <- get_acs(
	geography = "block group",
	variables = racegroups,
	state = "VA",
	geometry = F,
	year = 2020,
	survey = "acs5",
	output = "tidy"
	)

va_acs_data <- va_acs_data %>%
	mutate(
		county_code = substr(
			GEOID, 1, 5)) 

#Getting Dissimilarity Measures

##White-Black

wb_data <- va_acs_data %>%
  filter(variable %in% c("white", "black")) %>%
	group_by(county_code) %>%
	group_modify(~
	   dissimilarity(.x,
	     group = "variable",
	     unit = "GEOID",
	     weight = "estimate"
	   )) %>% arrange(desc(est))

va_acs_data <- merge(va_acs_data, 
                     wb_data[, c ("est", "county_code")], 
                     by = "county_code")
va_acs_data <- rename(va_acs_data, wb = est)


##White- American Indian
waman_data <- va_acs_data %>%
  filter(variable %in% c("white", "american_indian_alaska_native")) %>%
  group_by(county_code) %>%
  group_modify(~
                 dissimilarity(.x,
                               group = "variable",
                               unit = "GEOID",
                               weight = "estimate"
                 )) %>% arrange(desc(est))

va_acs_data <- merge(va_acs_data, 
                     waman_data[, c ("est", "county_code")], 
                     by = "county_code")
va_acs_data <- rename(va_acs_data, waman = est)

##White-Asian

was_data <- va_acs_data %>%
  filter(variable %in% c("white", "asian")) %>%
  group_by(county_code) %>%
  group_modify(~
                 dissimilarity(.x,
                               group = "variable",
                               unit = "GEOID",
                               weight = "estimate"
                 )) %>% arrange(desc(est))

va_acs_data <- merge(va_acs_data, 
                     was_data[, c ("est", "county_code")], 
                     by = "county_code")
va_acs_data <- rename(va_acs_data, was = est)

##White - Pacific Islander
wnhpi_data <- va_acs_data %>%
  filter(variable %in% c("white", "native_hawaiian_pacific_islander")) %>%
  group_by(county_code) %>%
  group_modify(~
                 dissimilarity(.x,
                               group = "variable",
                               unit = "GEOID",
                               weight = "estimate"
                 )) %>% arrange(desc(est))

va_acs_data <- merge(va_acs_data, 
                     wnhpi_data[, c ("est", "county_code")], 
                     by = "county_code")
va_acs_data <- rename(va_acs_data, wnhpi = est)

#White-Latinx
wl_data <- va_acs_data %>%
  filter(variable %in% c("white", "latinx")) %>%
  group_by(county_code) %>%
  group_modify(~
                 dissimilarity(.x,
                               group = "variable",
                               unit = "GEOID",
                               weight = "estimate"
                 )) %>% arrange(desc(est))

va_acs_data <- merge(va_acs_data, 
                     wl_data[, c ("est", "county_code")], 
                     by = "county_code")
va_acs_data <- rename(va_acs_data, wl = est)

##White-Multi
wm_data <- va_acs_data %>%
  filter(variable %in% c("white", "multi_racial")) %>%
  group_by(county_code) %>%
  group_modify(~
                 dissimilarity(.x,
                               group = "variable",
                               unit = "GEOID",
                               weight = "estimate"
                 )) %>% arrange(desc(est))

va_acs_data <- merge(va_acs_data, 
                     wm_data[, c ("est", "county_code")], 
                     by = "county_code")
va_acs_data <- rename(va_acs_data, wm = est)



#Getting Shape File for Plotting

va_shape = block_groups("VA", cb = TRUE, year = 2020) %>%
  inner_join(va_acs_data, by = "GEOID")

#Printing Results to Table
write.csv(va_acs_data, "virginia_data.csv", row.names = F)

#Plotting 
setwd("~/GitHub/hate-crime-peoplehood/census_api/plots")

#White-Black Dissimilarity
wb_plot <- ggplot(va_shape, aes(fill = wb)) + 
   geom_sf(color = NA) + 
   scale_fill_viridis_c() +
   theme_minimal() +
   labs(title = "White-Black Dissimilarity Index in Virginia",  fill = NULL)
 
ggsave(
   "virginia_wb_dissimilarity.png",
   plot=wb_plot,
   device = png,
   path = NULL,
   scale = 1,
   dpi = 300)
 
#White-American Indian Dissimilarity
waman_plot <- ggplot(va_shape, aes(fill = waman)) + 
  geom_sf(color = NA) + 
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(title = "White-American Indian or Alaska Native Dissimilarity Index in Virginia",  fill = NULL)

ggsave(
  "virginia_waman_dissimilarity.png",
  plot=waman_plot,
  device = png,
  path = NULL,
  scale = 1,
  dpi = 300)
 
#White-Asian Dissimilarity
was_plot <- ggplot(va_shape, aes(fill = was)) + 
  geom_sf(color = NA) + 
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(title = "White-Asian Dissimilarity Index in Virginia",  fill = NULL)

ggsave(
  "virginia_was_dissimilarity.png",
  plot=was_plot,
  device = png,
  path = NULL,
  scale = 1,
  dpi = 300)

#White-Pacific Islander Dissimilarity
wnhpi_plot <- ggplot(va_shape, aes(fill = wnhpi)) + 
  geom_sf(color = NA) + 
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(title = "White-Native Hawaiian or Pacific Islander Dissimilarity Index in Virginia",  fill = NULL)

ggsave(
  "virginia_wnhpi_dissimilarity.png",
  plot=wnhpi_plot,
  device = png,
  path = NULL,
  scale = 1,
  dpi = 300)


#White-Latinx Dissimilarity
wl_plot <- ggplot(va_shape, aes(fill = wl)) + 
  geom_sf(color = NA) + 
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(title = "White-Latinx Dissimilarity Index in Virginia",  fill = NULL)

ggsave(
  "virginia_wl_dissimilarity.png",
  plot=wl_plot,
  device = png,
  path = NULL,
  scale = 1,
  dpi = 300)

#White-Multi Dissimilarity
wm_plot <- ggplot(va_shape, aes(fill = wl)) + 
  geom_sf(color = NA) + 
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(title = "White-Multiracial Dissimilarity Index in Virginia",  fill = NULL)

ggsave(
  "virginia_wm_dissimilarity.png",
  plot=wm_plot,
  device = png,
  path = NULL,
  scale = 1,
  dpi = 300)
