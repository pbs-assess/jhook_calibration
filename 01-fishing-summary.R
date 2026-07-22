library(tidyverse)
library(sf)
library(ggplot2)
library(here)
library(sp)
#pak::pak('pbs-assess/gfdata')
library(gfdata)

library(dplyr)
library(tidyr)
sf::sf_use_s2(FALSE)


map_data <- rnaturalearth::ne_countries(scale = "large", returnclass = "sf")

bc_coast <- st_crop(
  map_data,
  c(xmin = -125.5, ymin = 48.9, xmax = -123, ymax = 50.5)
)


sets <- readRDS("data-raw/jhook_sets_clean.rds")
samps <- readRDS("data-raw/jhook_samples_clean.rds")

sets$activity_desc

glimpse(sets)
unique(sets$trip_id)
unique(sets$year)
unique(sets$fishing_event_id)

sets |> group_by(year) |>
  distinct(fishing_event_id) |>
  tally()

sets |> group_by(year) |>
  distinct(fishing_event_id, .keep_all = TRUE) |>
  dplyr::select(time_deployed)

sets |>
  group_by(year) |>
  #filter(hooksize_desc == "13/0") |>
  reframe(print(unique(grouping_desc)))

sets |> group_by(year) |>  #locations?
  distinct(fishing_event_id, .keep_all = TRUE) |>
  dplyr::select(grouping_depth_id)

sets |> group_by(year) |>  #locations?
  distinct(fishing_event_id, .keep_all = TRUE) |>
  dplyr::select(depth_m)



#get location names
# overlay data locations with polygons
sites <- st_read("C:/Dogfish_GearComp_TechReport_2024/DogfishGearComp/data-raw", "dogfish_polygons_noproj2")
plot(st_geometry(sites), col = "red")
site_name <- unique(sites$site_name)
df <- data.frame(cbind(site_name, site_gis = c(
  "Ajax Exeter", "Active Pass", "Grants Reef", "Halibut Bank", "Sturgeon Bank",
  "Oyster River", "Epsom Point", "Sinclair Bank", "Porlier Pass", "Cape Mudge", "French Creek",
  "Cape Lazo", "Entrance Island", "Hornby Island"
), site_shortname = c(
  "AE", "AP", "GR", "HB", "SB", "OR", "EP", "SB", "PP", "CM", "FC",
  "CL", "EI", "HI"
)))
df <- df |> mutate(site_legend = paste0(site_shortname, "-", site_gis))
sites <- left_join(sites, df)

p1 <- ggplot() +
  geom_sf(data = bc_coast, fill = "grey90", colour = "grey70") +
  theme_classic()
p1
p2 <- p1 +
  geom_sf(data = sites, aes(fill = site_legend), alpha = 0.5) +
  labs(fill = "Site Name") +
  geom_sf_text(data = sites, aes(label = site_shortname), size = 5, nudge_x = 0.1,  # shift east
               nudge_y = 0.1)
p2 <- p2 + geom_point(data = sets, aes(longitude, latitude, colour = as.factor(year)), size = 3) +
  scale_colour_manual(values = c("red", "black")) +
  guides(colour = guide_legend(title = "Year")) +
  theme(
    axis.text = element_text(size = 15),
      axis.title = element_text(size = 15),
    legend.title = element_text(size = 15),
    legend.text = element_text (size = 15)
  )
p2
ggsave("figures/dogfish-sites-surveyed.png", width = 8, height = 9)

