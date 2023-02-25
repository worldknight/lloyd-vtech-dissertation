#Hate Crime as Attacks on Peoplehood
#Jonathan A. LLoyd
#Virginia Tech Department of Sociology
#Last Updated: 02.13.2023
#Setup
require(tidyverse)
require(table1)
require(flextable)
require(ggplot2)
require(usmap)
require(huxtable)

require(jtools)
setwd("~/GitHub/hate-crime-peoplehood/analytics/")
df <- read_csv("../data.csv")

#Filtering Data to Relevant Stats
df <- df %>% select(c("GEOID", "county_name", "state_name", "inequality", "vertical_segmentation", "social_distance", "functional_unity", "social_immobility", "total_hc", "total_hg"))
df$id <- paste(df$county_name, ",", df$state_name)
df$hg <- ifelse(df$total_hg <=0, FALSE, TRUE)
df <- df %>% rename("fips" = "GEOID")
df$hc_cat = cut(df$total_hc, breaks = c(0, 1, 40, 70, 110, Inf), labels = c("None","1-39", "40-69", "70-110", "Over 110"), include.lowest = TRUE, right = T)
df$hc_rep <- if_else(df$total_hc >= 1, TRUE, FALSE)

#Label data columns
table1::label(df$inequality) <- "Inequality"
table1::label(df$vertical_segmentation) <- "Vertical Segmentation"
table1::label(df$social_distance) <- "Social Distance"
table1::label(df$functional_unity) <- "Functional Unity"
table1::label(df$social_immobility) <- "Social Immobility"
table1::label(df$total_hc) <- "Total Hate Crime"
table1::label(df$hg) <- "Hate Group Present?"
table1::label(df$hc_cat) <- "Hate Crime Level"
table1::label(df$hc_rep) <- "Hate Crime Reported?"


#Descriptive Statistics
descrip_stats <- table1(~inequality + vertical_segmentation + social_distance + functional_unity + social_immobility + hg + total_hc + hc_cat, data = df)

#Run Regressions
self_help_regression <- lm(hc_rep ~ hg +inequality + vertical_segmentation + social_distance + functional_unity + social_immobility, data = df)

#Save Summaries
descrip_stats <- t1flex(descrip_stats, tablefn = c("flextable"))
save_as_docx(descrip_stats, path = "descriptives.docx", align = "center")

reg.sum <- summ(self_help_regression)
export_summs(reg.sum, ci_level = 0.95, to.file = "Word", file.name = "regression.docx")

sink(file = "anova.txt")
print(hg_anova)
sink()

#Plots
##Regression Effects
self_help <- list("hg", "inequality", "vertical_segmentation", "social_distance", "functional_unity", "social_immobility")
plot_x <- lapply(self_help, function(i){
  
  print(i)
  
  sh.x <- effect_plot(self_help_regression, pred = !!rlang::sym(i))
  
  ggsave(filename = paste((i), "regression_effect.png", sep ="_"), plot = sh.x, width=10.5, height = 6.0625, dpi = 600)
                        }
  )

##Maps
###I ran these separately insteap of in a loop because I wanted to use unique colors for each.
discrete_pallettes <- list(c("snow", "red2"))
hg_map <- plot_usmap(regions = 'counties',data = df,values="hg") + labs(title= "Hate Groups by County (2020)") + theme(panel.background = element_rect(colour = "black")) + scale_fill_discrete(type=discrete_pallettes, name = "Hate Group Present", labels = c("No Hate Group Present", "Hate Group Present")) + theme(legend.position = "right")

hc_map <- plot_usmap(regions = 'counties',data = df,values="hc_cat", color = "gray") + labs(title= "Hate Crimes by County (2020)") + theme(panel.background = element_rect(colour = "black")) + scale_fill_discrete(type = c("snow", "lightskyblue", "midnightblue", "yellow", "red2"), name = "Hate Crime Level") + theme(legend.position =  "right")

inequality_map <- plot_usmap(regions = 'counties',data = df,values="inequality", color = "black") + labs(title= "Economic Inequality by County (2020)") + theme(panel.background = element_rect(colour = "black")) + scale_fill_continuous(name = "Inequality", label = scales::comma, low = "white", high = "red") + theme(legend.position =  "right")

vs_map <- plot_usmap(regions = 'counties',data = df,values="vertical_segmentation", color = "black") + labs(title= "Vertical Segmentation by County (2020)") + theme(panel.background = element_rect(colour = "black")) + scale_fill_continuous(name = "VS", label = scales::comma, low = "white", high = "black") + theme(legend.position =  "right")

sd_map <- plot_usmap(regions = 'counties',data = df,values="social_distance", color = "black") + labs(title= "Social Distance by County (2020)") + theme(panel.background = element_rect(colour = "black")) + scale_fill_continuous(name = "SD", label = scales::comma, low = "ivory", high = "midnightblue") + theme(legend.position =  "right")

funity_map <- plot_usmap(regions = 'counties',data = df,values="functional_unity", color = "black") + labs(title= "Functional Unity by County (2020)") + theme(panel.background = element_rect(colour = "black")) + scale_fill_continuous(name = "Functional Unity", label = scales::comma, low = "slategray2", high = "maroon") + theme(legend.position =  "right")

si_map <- plot_usmap(regions = 'counties',data = df,values="social_immobility", color = "black") + labs(title= "Social Immobility by County (2020)") + theme(panel.background = element_rect(colour = "black")) + scale_fill_continuous(name = "SI", label = scales::comma, low = "violetred", high = "black") + theme(legend.position =  "right")

##Save Plots
ggsave("hg_distribution_2020.png", plot = hg_map, width=10.5, height = 6.0625, dpi = 600)
ggsave("hc_distribution_2020.png", plot= hc_map, width = 10.5, height = 6.0625, dpi = 600)
ggsave("inequality_distribution_2020.png", plot = inequality_map, width=10.5, height = 6.0625, dpi = 600)
ggsave("vs_distribution_2020.png", plot = vs_map, width = 10.5, height = 6.0624, dpi = 600)
ggsave("sd_distribution_2020.png", plot = sd_map, width = 10.5, height = 6.0624, dpi = 600)
ggsave("funity_distribution_2020.png", plot = funity_map, width = 10.5, height = 6.0624, dpi = 600)
ggsave("si_distribution_2020.png", plot = si_map, width = 10.5, height = 6.0624, dpi = 600)
