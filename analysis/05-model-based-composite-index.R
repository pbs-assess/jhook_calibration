library(dplyr)
library(ggplot2)
library(tidyr)
library(sdmTMB)
library(stringr)


# offset with j hooks requires hooks and soak time as it was variable during the 2004 calibration, 3 hours for 1986 and 1989, and then 2 hours for the remainder
#data to include dogfish survey 2005,2008,2011,2014,2019
#dogfish j hook survey 1986, 1989
#dogfish jhook and circle hook comp 2004, 2023 (dog survey include right hooks), 2023 comp work (include both hooks), 2024 comp work (include both hooks note this was completed during the HBLL survey timing)
#include juian data to capture the variability but also to account for the comp work that was completed during the summer

species = "yelloweye rockfish"
#species <- "north pacific spiny dogfish"
#species <- "quillback rockfish" # very few catches on j hooks across any of the years. be wary of results

d <- readRDS("data-raw/wrangled-hbll-dog-sets.rds")
d <- filter(d, !survey_abbrev %in% c("HBLL INS S", "HBLL INS N"))
unique(d$hooksize_desc)
d <- filter(d, hooksize_desc != "13/0")

jhook_id_keep <- d |>
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)

circle_id_keep <- d |>
  filter(hook_desc == "CIRCLE HOOK") |>
  pull(fishing_event_id)

a <- filter(d, fishing_event_id %in% jhook_id_keep)
b <- filter(d, fishing_event_id %in% circle_id_keep)
d <- bind_rows(a, b)
unique(d$hooksize_desc)
ggplot(d, aes(year, catch_count, colour = hooksize_desc)) + geom_jitter() + facet_wrap(~survey_sep)
d <- d |> mutate(survey = ifelse(hooksize_desc == "12/0", "dog-jhook",
                                 ifelse(hooksize_desc == "14/0", "dog", NA)))
ggplot(d, aes(year, catch_count, colour = hooksize_desc)) + geom_jitter() + facet_wrap(~survey_sep)
ggplot(d, aes(year, catch_count, colour = hooksize_desc)) + geom_jitter() + facet_wrap(~survey)
ggplot(d, aes(year, julian, colour = hooksize_desc)) + geom_jitter() + facet_wrap(~survey)

#2004 dog comp is dog
#2019 dog comp can stay (fished during hbll survey timing)

d$location <- word(d$grouping_desc, 1, sep = "\\,") # note 2024 fishing doesn't have a location

d <- d |>
  arrange(year, fishing_event_id, survey_abbrev) |>
  drop_na(offset_hksoak) |>
  dplyr::select(survey, species_common_name, fishing_event_id, year, hooksize_desc, grouping_depth_id, catch_count, time_deployed, time_begin_retrieval, time_retrieved, lglsp_hook_count, latitude, longitude, depth_m, offset_hksoak, grouping_depth_id, grouping_desc, location, julian) |>
  mutate(month = lubridate::month(time_retrieved)) |>
  mutate(offset = log(offset_hksoak* lglsp_hook_count )) #should include both

d <- d |> mutate(
  grouping_desc2 =
    ifelse(grepl("0 - 55 m", grouping_desc), "SoG Dogfish 0 - 55 m",
           ifelse(grepl("56 - 110 m", grouping_desc), "SoG Dogfish 56 - 110 m",
                  ifelse(grepl("111 - 165 m", grouping_desc), "SoG Dogfish 111 - 165 m",
                         ifelse(grepl("166 - 220 m", grouping_desc), "SoG Dogfish 166 - 220 m", "SoG Dogfish > 200 m")
                  )
           )
    )
)

d <- filter(d, species_common_name == species) |> distinct()

final <- sdmTMB::add_utm_columns(
  d,
  ll_names = c("longitude", "latitude"),
  ll_crs = 4326,
  utm_names = c("UTM.lat", "UTM.lon")
)

ggplot(d, aes(year, catch_count, colour = hooksize_desc)) + geom_jitter() + facet_wrap(~survey)


# all data, intercept only
mesh <- sdmTMB::make_mesh(final, c("UTM.lon", "UTM.lat"), n_knots = 3)
final$fishing_event_id_f <- as.factor(final$fishing_event_id)
final$year_f <- as.factor(final$year)
test <- filter(final, survey == "dog")
ggplot(test, aes(year, catch_count)) + geom_jitter()
range(test$offset)

m <- sdmTMB(
  catch_count ~ 0 + as.factor(survey) + poly(julian,2) + (1|fishing_event_id_f), #to account for paired events?
  mesh = mesh,
  spatial = "on",
  spatiotemporal = "rw",
  time = "year",
  data = final,
  offset = final$offset,
  family = nbinom2(),
  control = sdmTMBcontrol(multiphase = FALSE)
)
sanity(m)
tidy(m)


#save model
saveRDS(m, paste0("output/calibration_model_", species, ".rds"))

# save coeff
saveRDS(tidy(m, ran.pars = TRUE), paste0("output/calibration_coeff_model_", species, ".rds"))


