library(ggplot2)
library(here)
#install.packages("bcmaps")
library(bcmaps)
library(tidyverse)
library(sf)
sf::sf_use_s2(FALSE)
packageVersion("bcmaps")

sets <- readRDS("data-raw/sets_allinsidesurveys.rds")
# pull out jhook sets

available_layers() #bcmaps
bc <- bc_bound_hres()
plot(st_geometry(bc))
bc #projection issue
bc <- st_transform(bc, crs = 4326)

bc_coast_cr <- st_crop(bc,
                        xmin = -125.5,
                        xmax = -122.8,
                        ymin = 48.8,
                        ymax = 50.3)

id_keep <- sets |>
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)

sets_jhook <- filter(sets, fishing_event_id %in% id_keep) |>
  filter(species_common_name == "north pacific spiny dogfish") |>
  arrange(year, fishing_event_id, survey_abbrev) |>
  filter(!year %in% c(1986, 1989))
sort(unique(sets_jhook$year))

sets_jhook |>
  distinct(fishing_event_id, .keep_all = TRUE) |>
  distinct(year, grouping_desc) |>
  print(n=100)

sets_jhook |>
  filter(species_common_name == "north pacific spiny dogfish") |>
  distinct(fishing_event_id, .keep_all = TRUE) |>
  distinct(year, grouping_desc, time_deployed) |>
  print(n=100)



# get location names
# overlay data locations with polygons
sites <- st_read("C:/Dogfish_GearComp_TechReport_2024/DogfishGearComp/data-raw", "dogfish_polygons_noproj2")
site_name <- unique(sites$site_name)
df <- data.frame(cbind(site_name, site_gis = c(
  "Ajax Exeter", "Active Pass", "Grants Reef", "Halibut Bank", "Sturgeon Bank",
  "Oyster River", "Epsom Point", "Sinclair Bank", "Porlier Pass", "Cape Mudge", "French Creek",
  "Cape Lazo", "Entrance Island", "Hornby Island"
), site_shortname = c(
  "AE", "AP", "GR", "HB", "StB", "OR", "EP", "SB", "PP", "CM", "FC",
  "CL", "EI", "HI"
)))
df <- df |> mutate(site_legend = paste0(site_shortname, "-", site_gis))
sites <- left_join(sites, df)

p1 <- ggplot() +
  geom_sf(data = bc_coast_cr, fill = "grey90", colour = "grey70") +
  theme_classic()
p1

p2 <- p1 + geom_point(data = sets_jhook, aes(longitude, latitude, colour = as.factor(year)),
                      alpha = 0.5, size = 3 ) +
  scale_colour_manual(values = c("#3E4A89FF", "#B4DE2CFF", "#26828EFF")) +
  guides(colour = guide_legend(title = "Year")) +
  labs(x = "Longitude") +
  labs(y = "Latitude") +
  theme(
    axis.text = element_text(size = 15),
    axis.title = element_text(size = 15),
    legend.title = element_text(size = 15),
    legend.text = element_text(size = 15)
  )

p2

p2 <- p2 +
  #geom_sf(data = sites, aes(fill = site_legend), alpha = 0.5) +
  geom_sf(data = sites,  alpha = 0.5, fill = NA) +
  labs(colour = "Site Name") +
  geom_sf_text(
    #data = sites, aes(label = site_gis ), size = 5, nudge_x = 0.1, nudge_y = 0.1 # shift east
    data = sites, aes(label = site_gis), size = 3, nudge_y = -0.008 # shift east
  ) +
  scale_fill_grey() +
  theme(plot.margin=unit(c(-0.2,-0.2,-0.2,0), "null"))

p2


ggsave("figures/dogfish-sites-surveyed.png", width = 8, height = 9)
