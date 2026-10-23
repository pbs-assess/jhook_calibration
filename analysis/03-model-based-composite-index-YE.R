library(dplyr)
library(ggplot2)
library(tidyr)
library(sdmTMB)
library(stringr)


# offset with j hooks requires hooks and soak time as it was variable during the 2004 calibration, 3 hours for 1986 and 1989, and then 2 hours for the remainder
# data to include dogfish survey 2005,2008,2011,2014,2019
# dogfish j hook survey 1986, 1989
# dogfish jhook and circle hook comp 2004, 2023 (dog comp surveys with j and circle hooks),
# 2023 comp work (include both hooks),
# 2024 comp work (dont include survey timing during HBLL)

species <- "yelloweye rockfish"

dorig <- readRDS("data-raw/wrangled-hbll-dog-sets.rds") |> filter(species_common_name == species) |> distinct()
d <- dorig |> rename("UTM.lat" = UTM.lon, "UTM.lon" = UTM.lat)
range(d$UTM.lat)
range(d$UTM.lon)

d <- filter(d, !survey_abbrev %in% c("HBLL INS S", "HBLL INS N"))
unique(d$hooksize_desc)
d <- filter(d, hooksize_desc != "13/0")
hbll <- filter(dorig, survey_abbrev %in% c("HBLL INS S", "HBLL INS N"))

jhook_id_keep <- d |>
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)

circle_id_keep <- d |>
  filter(hook_desc == "CIRCLE HOOK") |>
  pull(fishing_event_id)

a <- filter(d, fishing_event_id %in% jhook_id_keep)
b <- filter(d, fishing_event_id %in% circle_id_keep)
d <- bind_rows(a, b)
d <- bind_rows(d, hbll)
# d <- filter(d, year != 2024) #comp work during HBLL survey timing, if including this include julian date
unique(d$hooksize_desc)
sort(unique(d$year))

ggplot(d, aes(year, catch_count, colour = hooksize_desc)) +
  geom_jitter() +
  facet_wrap(~survey_sep)

d <- d |> mutate(survey = ifelse(hooksize_desc == "12/0", "dog-jhook",
  ifelse(hooksize_desc == "14/0", "dog",
         ifelse(hooksize_desc == "13/0", "hbll", NA))))

ggplot(d, aes(year, catch_count, colour = hooksize_desc)) +
  geom_jitter() +
  facet_wrap(~survey_sep)

ggplot(d, aes(year, catch_count, colour = hooksize_desc)) +
  geom_jitter() +
  facet_wrap(~survey)

ggplot(d, aes(year, julian, colour = hooksize_desc)) +
  geom_jitter() +
  facet_wrap(~survey)

d$location <- word(d$grouping_desc, 1, sep = "\\,") # note 2024 fishing doesn't have a location

d <- d |>
  arrange(year, fishing_event_id, survey_abbrev) |>
  drop_na(offset_hksoak) |>
  dplyr::select(survey, species_common_name, fishing_event_id, year, hooksize_desc, grouping_depth_id, catch_count, time_deployed, time_begin_retrieval, time_retrieved, lglsp_hook_count, latitude, longitude, depth_m, offset_hksoak, grouping_depth_id, grouping_desc, location, julian, UTM.lat, UTM.lon) |>
  mutate(month = lubridate::month(time_retrieved)) |>
  mutate(offset = log(offset_hksoak * lglsp_hook_count)) # should include both

range(d$depth_m)

d <- d |> mutate(
  grouping_desc2 =
    ifelse(depth_m > 0 & depth_m < 55, "SoG Dogfish 0 - 55 m",
           ifelse(depth_m >= 55 & depth_m < 110, "SoG Dogfish 56 - 110 m",
                  ifelse(depth_m >= 110 & depth_m < 165, "SoG Dogfish 111 - 165 m",
                         ifelse(depth_m >= 165 & depth_m < 220, "SoG Dogfish 166 - 220 m",
                                ifelse(depth_m >= 220, "SoG Dogfish > 200 m",
                                       NA)
                  )
           )
    )
))

ggplot(d, aes(year, catch_count, colour = hooksize_desc)) +
  geom_jitter() +
  facet_wrap(~survey)

grid_dog <- gfplot::dogfish_grid$grid %>%
  mutate(UTM.lat = X / 1e3, UTM.lon = Y / 1e3) |>
  distinct()

d$fishing_event_id_f <- as.factor(d$fishing_event_id)
d$year_f <- as.factor(d$year)
d$depth_f <- as.factor(d$grouping_desc2)
d$survey_f <- as.factor(d$survey)
d <- d |> mutate(julian_c = julian - mean(julian))
d <- d |> drop_na(catch_count)
d <- within(d, survey_f <- relevel(survey_f, ref = "dog"))  #set the baseline survey

mesh <- sdmTMB::make_mesh(d, c("UTM.lon", "UTM.lat"), cutoff = 10)
nrow(mesh$loc_xy)

ggplot(data = d, aes(depth_f, catch_count)) + geom_jitter() + facet_wrap(~survey_f)

d$catch_prop <- d$catch_count/d$lglsp_hook_count


mnb2 <- sdmTMB(
  catch_count ~ survey_f +  poly(julian_c,2), # + depth_f,
  mesh = mesh,

  spatiotemporal = "rw",
  time = "year",
  data = d,
  offset = d$offset,

  family = nbinom2(),
  spatial = "on",

  extra_time = c(1987, 1988, 1990, 1991, 1992, 1993, 1994, 1995, 1996, 1997, 1998, 1999, 2000, 2001, 2002, 2006, 2017, 2020),

  control = sdmTMBcontrol(multiphase = FALSE)
)

sanity(mnb2)
AIC(mnb2)
tidy(mnb2)

weights <- (d$lglsp_hook_count) #no soak

mbb <- sdmTMB(
  catch_prop ~ survey_f + s(julian_c), # + depth_f,
  mesh = mesh,

  spatiotemporal = "rw",
  time = "year",
  data = d,
  weights = weights,

  family = betabinomial(),
  spatial = "on",

  extra_time = c(1987, 1988, 1990, 1991, 1992, 1993, 1994, 1995, 1996, 1997, 1998, 1999, 2000, 2001, 2002, 2006, 2017, 2020),

  control = sdmTMBcontrol(multiphase = FALSE)
)
sanity(mbb)
AIC(mbb)
tidy(mbb)
mnb1 <- sdmTMB(
  catch_count ~ survey_f + s(julian_c), # + depth_f,
  mesh = mesh,

  spatiotemporal = "rw",
  time = "year",
  data = d,
  offset = d$offset,

  family = nbinom1(),
  spatial = "on",

  extra_time = c(1987, 1988, 1990, 1991, 1992, 1993, 1994, 1995, 1996, 1997, 1998, 1999, 2000, 2001, 2002, 2006, 2017, 2020),

  control = sdmTMBcontrol(multiphase = FALSE)
)
sanity(mnb1)

AIC(mnb1)
AIC(mnb2)


mnb1$sd_report

saveRDS(mnb1, file = paste0("output/model-based-calibration", species, ".rds"))

grid_dog <- gfplot::dogfish_grid$grid %>%
  mutate(UTM.lat = X / 1e3, UTM.lon = Y / 1e3) |>
  distinct()

grid_dog

#each site is given each of the depth and years factors
#grid_dog <- replicate_df(grid_dog, "depth_f", unique(d$depth_f))
grid_dog <- replicate_df(grid_dog, "year", unique(d$year))
grid_dog$julian <- mean(d$julian)
grid_dog$julian_c <- 0
grid_dog$survey_f <- 'dog'


pred <- predict(mnb2, grid_dog, return_tmb_object = TRUE, response = TRUE)
index <- get_index(pred, bias_correct = TRUE)
saveRDS(index, file = paste0("output/model-based-index-nbinom2-", species, ".rds"))

pred <- predict(mnb1, grid_dog, return_tmb_object = TRUE, response = TRUE)
index <- get_index(pred, bias_correct = TRUE)
#index <- index |> mutate(model = ifelse(year %in% unique(d$year), "yrs_surved", "yrs_interp"))
saveRDS(index, file = paste0("output/model-based-index-", species, ".rds"))

