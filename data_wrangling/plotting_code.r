#Plotting Dissimilarity Index
require(tidyverse)
require(tigris)
require(readr)
setwd("~/GitHub/hate-crime-peoplehood/data_wrangling")
df <- read_csv("dissimilarity.csv")
setwd("~/GitHub/hate-crime-peoplehood/data_wrangling/plots")
states <- unique(fips_codes$state_code)[1:51]


states_shape = tigris::counties(states, cb = TRUE, year = 2020) %>% inner_join(df, by = "GEOID") %>% select(-c(2:12))

for(var in unique(states_shape$variable)){
  dev.new()
  print(ggplot(states_shape[states_shape$variable == var,], aes(fill = dissimilarity)) + geom_sf(color = NA) + scale_fill_viridis_c() +  theme_minimal() + labs(title = paste(var, "Dissimilarity Index in US"), fill = NULL))}


