#Hate Crime as Attacks on Peoplehood
#Jonathan A. LLoyd
#Virginia Tech Department of Sociology
#Last Updated: 02.06.2023

#Setup
require(tidyverse)
require(lubridate)
require(ggplot2)
setwd("~/GitHub/hate-crime-peoplehood/analytics/")
#Data
hc_data <- read_csv("../data_wrangling/hc_data.csv")
hc_data$incident_date<-dmy(hc_data$incident_date)
hc_data$month <- floor_date(hc_data$incident_date, "month")
hc_month <- hc_data %>% group_by(month) %>% summarise(freq = n())
#Plot
time_plot <- ggplot(hc_month, aes(x=month, y = freq)) + geom_line(color = "red") + geom_point(color = "red") + theme_light() + labs(title = "Hate Crime in 2020", subtitle = "Incident Level Data", caption = "*Anti-White crimes removed") + xlab("Month") + ylab("Incident Count")
print(time_plot)
ggsave("hate_crime_2020.png", time_plot, width=10.5, height = 6.0625, dpi = 600)
