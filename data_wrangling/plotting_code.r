#Plotting 
setwd("~/GitHub/hate-crime-peoplehood/data_wrangling/plots")

#White-Black Dissimilarity
wb_plot <- ggplot(states_shape, aes(fill = wb)) + 
   geom_sf(color = NA) + 
   scale_fill_viridis_c() +
   theme_minimal() +
   labs(title = "White-Black Dissimilarity Index in US",  fill = NULL)
 
ggsave(
   "US_wb_dissimilarity.png",
   plot=wb_plot,
   device = png,
   path = NULL,
   scale = 1,
   dpi = 300)
 
#White-American Indian Dissimilarity
waman_plot <- ggplot(states_shape, aes(fill = waman)) + 
  geom_sf(color = NA) + 
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(title = "White-American Indian or Alaska Native Dissimilarity Index in US",  fill = NULL)

ggsave(
  "US_waman_dissimilarity.png",
  plot=waman_plot,
  device = png,
  path = NULL,
  scale = 1,
  dpi = 300)
 
#White-Asian Dissimilarity
was_plot <- ggplot(states_shape, aes(fill = was)) + 
  geom_sf(color = NA) + 
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(title = "White-Asian Dissimilarity Index in US",  fill = NULL)

ggsave(
  "US_was_dissimilarity.png",
  plot=was_plot,
  device = png,
  path = NULL,
  scale = 1,
  dpi = 300)

#White-Pacific Islander Dissimilarity
wnhpi_plot <- ggplot(states_shape, aes(fill = wnhpi)) + 
  geom_sf(color = NA) + 
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(title = "White-Native Hawaiian or Pacific Islander Dissimilarity Index in US",  fill = NULL)

ggsave(
  "US_wnhpi_dissimilarity.png",
  plot=wnhpi_plot,
  device = png,
  path = NULL,
  scale = 1,
  dpi = 300)


#White-Latinx Dissimilarity
wl_plot <- ggplot(states_shape, aes(fill = wl)) + 
  geom_sf(color = NA) + 
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(title = "White-Latinx Dissimilarity Index in US",  fill = NULL)

ggsave(
  "US_wl_dissimilarity.png",
  plot=wl_plot,
  device = png,
  path = NULL,
  scale = 1,
  dpi = 300)

#White-Multi Dissimilarity
wm_plot <- ggplot(states_shape, aes(fill = wl)) + 
  geom_sf(color = NA) + 
  scale_fill_viridis_c() +
  theme_minimal() +
  labs(title = "White-Multiracial Dissimilarity Index in US",  fill = NULL)

ggsave(
  "US_wm_dissimilarity.png",
  plot=wm_plot,
  device = png,
  path = NULL,
  scale = 1,
  dpi = 300)
