#Setup
require(tidyverse)
require (dplyr)
require(tidycensus)
require(tigris)
require(segregation)
require(sf)
require(ggplot2)

##tidycensus::census_api_key("YOUR KEY", install = T)

#Defining Racial Groups
racegroups = c(
	white = "B03002_003E",
	black = "B03002_004E",
	american_indian_alaska_native = "B03002_005E",
	asian = "B03002_006E",
	native_hawaiian_pacific_islander = "B03002_007E",
	multi_racial = "B03002_008E",
	latinx = "B03002_012E",
	total = "B03002_001E")

#Defining Area and Pulling from Census API
va_acs_data <- get_acs(
	geography = "block group",
	variables = racegroups,
	state = "VA",
	geometry = F,
	year = 2020,
	survey = "acs5",
	output = "wide"
	)

va_acs_data <- va_acs_data %>%
	mutate(
		county_code = substr(
			GEOID, 1, 5)) 

county_data <- va_acs_data %>%
	group_by(county_code) %>%
	summarise (co_total = sum(total),
		co_white=sum(white),
		co_black = sum(black),
		co_aman = sum(american_indian_alaska_native),
		co_asian = sum(asian),
		co_nhpi = sum(native_hawaiian_pacific_islander),
		co_multi = sum(multi_racial),
		co_latinx = sum(latinx),
		co_total = sum(total))

#Merge county data back to census block group data
va_county_data <- left_join(
	x = va_acs_data,
	y= county_data,
	by = "county_code")


#Index of Dissimilarity Measures
#White-Black Dissimilarity
wb.dis <- va_county_data %>% 
	mutate(d.wb = abs(white/co_white - black/co_black)) %>%
	group_by(county_code) %>%
	summarise (white_black_dissimilarity = round(.5*sum(d.wb, na.rm = T), 1))

#Getting Shape File for Plotting
va_county_data <- va_county_data %>% left_join(wb.dis, by = "county_code")
va_shape_wb = block_groups("VA", cb = TRUE, year = 2020) %>%
  left_join(va_county_data, by = "GEOID")

#Plotting
setwd("~/GitHub/hate-crime-peoplehood/census_api/plots")

wb_plot <- ggplot(va_shape_wb, aes(fill = white_black_dissimilarity)) + 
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
 
 
