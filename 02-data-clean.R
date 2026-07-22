


#these datasets include comp with with the HBLL hooks (13/0) - remove them
sets <- readRDS("data-raw/jhook_sets.rds")
samps <- readRDS("data-raw/jhook_samples.rds")
setsall <- readeRDS("data-raw/jhook_sets_allspecies.rds")

#get all species caught on just the j hook work
d <- filter(setsall, survey_series_id == 48)
glimpse(d)
unique(d$year)
d <- filter(d, !year %in% c(2022, 2004, 2019))

#get the fishing event ids from the J hook work and then subset the database
x <- filter(d, hook_desc == "J-HOOK")
unique(x$year)
unique(x$fishing_event_id)

samps2 <- filter(d, fishing_event_id %in% c(unique(x$fishing_event_id)))
saveRDS(samps2, "data-raw/jhook_setsall_clean.rds")



#remove the hbll/dog comp work as that is in a different tech report
d <- filter(sets, survey_series_id == 48)
glimpse(d)
unique(d$year)
d <- filter(d, !year %in% c(2004, 2019))

#get the fishing event ids from the J hook work and then subset the database
x <- filter(d, hook_desc == "J-HOOK")
unique(x$fishing_event_id)

sets2 <- filter(sets, fishing_event_id %in% c(unique(x$fishing_event_id)))
saveRDS(sets2, "data-raw/jhook_sets_clean.rds")

#samps
samps2 <- filter(samps, fishing_event_id %in% c(unique(x$fishing_event_id)))
saveRDS(samps2, "data-raw/jhook_samples_clean.rds")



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

p1 <- ggplot(sites) +
  geom_sf(aes(colour = site_name), fill = NA)
p2 <- p1 + geom_point(data = filter(sets, year == 2023), aes(longitude, latitude, colour = as.factor(year)))
p2
p2 <- p1 + geom_point(data = filter(sets, year == 2024), aes(longitude, latitude, colour = as.factor(year)))
p2


sites <- left_join(sites, df)
finalsp <- sets
coordinates(finalsp) <- c("longitude", "latitude")
proj4string(finalsp) <- CRS("+proj=longlat + datum=WGS84")
finalsp <- st_as_sf(finalsp)
finalsp2 <- finalsp %>%
  mutate(
    latitude = unlist(purrr::map(finalsp$geometry, 2)),
    longitude = unlist(purrr::map(finalsp$geometry, 1))
  )
ptsint <- st_join(sites, finalsp2) # lose the points that dont intersect
ptsint
