library(dplyr)
library(ggplot2)
library(tidyr)
library(sdmTMB)
library(stringr)

# offset with j hooks requires hooks and soak time as it was variable during the 2004 calibration, 3 hours for 1986 and 1989, and then 2 hours for the remainder


species <- "north pacific spiny dogfish"

d <- readRDS("data-raw/wrangled-hbll-dog-sets.rds") |> filter(reason_desc != "BIOLOGICAL SAMPLING")
sort(unique(d$year))

d |> filter(catch_count != 0) |> filter(species_common_name == species) |> group_by(year) |> tally()

d <- d |> filter(grepl("COMPARISON", activity_desc))

d$location <- word(d$grouping_desc, 1, sep = "\\,") # note 2024 fishing doesn't have a location

id_keep <- d |>
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)

d <- filter(d, fishing_event_id %in% id_keep) |>
  arrange(year, fishing_event_id, survey_abbrev) |>
  drop_na(offset_hksoak) |>
  dplyr::select(species_common_name, fishing_event_id, year, hooksize_desc, grouping_depth_id, catch_count, time_deployed, time_begin_retrieval, time_retrieved, lglsp_hook_count, latitude, longitude, depth_m, offset_hksoak, grouping_depth_id, grouping_desc, location) |>
  mutate(month = lubridate::month(time_retrieved)) |>
  mutate(survey_abbrev = ifelse(month == 8, "HBLL", "DOG")) |>
  # mutate(offset = log(lglsp_hook_count)) #|>
  mutate(offset = offset_hksoak)

d |> filter(catch_count != 0) |>
  filter(hooksize_desc == "12/0") |>
  filter(species_common_name == species) |>
  group_by(year) |> tally()

d <- d |> mutate(survey_abbrev_hooks = ifelse(hooksize_desc == "14/0", "dog_14/0", "dog_12/0"))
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

comp_df <- lapply(unique(d$fishing_event_id), function(i) { # puts the fishing events on the same line
  set_i <- filter(d, fishing_event_id == i)
  df_circle <- filter(d, fishing_event_id == i, survey_abbrev_hooks == "dog_14/0")
  df_jhook <- filter(d, fishing_event_id == i, survey_abbrev_hooks == "dog_12/0")

  if (nrow(set_i) != 2) {
    return(data.frame())
  }

  set_i[1, ] %>%
    dplyr::select(year, fishing_event_id, latitude, longitude, depth_m, grouping_desc2, location) %>%
    mutate(
      catch_circle = df_circle$catch_count,
      catch_jhook = df_jhook$catch_count,
      offset_jhook = df_jhook$offset,
      offset_circle = df_circle$offset
    )
}) %>%
  bind_rows() %>%
  arrange(year, fishing_event_id) %>%
  mutate(offset = offset_circle - offset_jhook)

range(comp_df$offset)
# Plot calibraoffset# Plot calibration data
d |>
  filter(fishing_event_id %in% comp_df$fishing_event_id) %>%
  ggplot(aes(x = catch_count / offset, fill = survey_abbrev_hooks)) +
  geom_density(alpha = 0.75) +
  facet_wrap(vars(year))

d |>
  filter(fishing_event_id %in% comp_df$fishing_event_id) %>%
  ggplot(aes(x = depth_m, y = catch_count / offset, fill = survey_abbrev_hooks)) +
  geom_point(shape = 21) +
  facet_wrap(vars(year))

d |>
  filter(fishing_event_id %in% comp_df$fishing_event_id) %>%
  ggplot(aes(x = longitude, y = latitude)) +
  geom_point(aes(colour = catch_count / offset)) +
  facet_grid(vars(year), vars(survey_abbrev)) +
  scale_colour_viridis_c(trans = "sqrt")


#### Estimate calibration factors from comparative sets ----
final <- sdmTMB::add_utm_columns(
  comp_df,
  ll_names = c("longitude", "latitude"),
  ll_crs = 4326,
  utm_names = c("UTM.lat", "UTM.lon")
)


# # all data, intercept only
# dummy_mesh <- sdmTMB::make_mesh(final, c("UTM.lon", "UTM.lat"), n_knots = 3)
# final$fishing_event_id_f <- as.factor(final$fishing_event_id)
# final$year_f <- as.factor(final$year)
#
# m <- sdmTMB(
#   cbind(catch_circle, catch_jhook) ~ 1, #spiny dogfish not enough data for the others
#   mesh = dummy_mesh,
#   spatial = "off",
#   spatiotemporal = "off",
#   data = final,
#   offset = final$offset,
#   family = binomial(), #quillback uses this
#   #family = betabinomial(), #yelloweye converged
#   control = sdmTMBcontrol(multiphase = FALSE)
# )
# m
# sanity(m)
# tidy(m)
# sum(residuals(m, type = "pearson")^2, na.rm = TRUE) / df.residual(m) #underdispersed for the binomial model

#intercept and random factor
mrandom <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1 + (1 | fishing_event_id),
  mesh = dummy_mesh,
  spatial = "off",
  spatiotemporal = "off",
  data = final,
  offset = final$offset,
  #family = binomial(), #quillback needs this
  family = betabinomial(), #yelloweye, dogfish uses this
  control = sdmTMBcontrol(multiphase = FALSE)
)
mrandom
sanity(mrandom)
tidy(mrandom)
exp(coef(mrandom))
exp(tidy(mrandom, ran.pars = TRUE)$conf.low)
exp(tidy(mrandom, ran.pars = TRUE)$conf.high)

# only 2004
only2004 <- final |> filter(year == 2004)
dummy_mesh <- sdmTMB::make_mesh(only2004, c("UTM.lon", "UTM.lat"), n_knots = 3)
m_2004 <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1, #+ (1 | fishing_event_id), #doesn't converge
  mesh = dummy_mesh,
  spatial = "off",
  spatiotemporal = "off",
  data = only2004,
  offset = only2004$offset,
  family = betabinomial(),
  control = sdmTMBcontrol(multiphase = FALSE)
)
sanity(m_2004)
m_2004
tidy(m_2004, ran.pars = TRUE)

exp(coef(m_2004))
exp(tidy(m_2004, ran.pars = TRUE)$conf.low)
exp(tidy(m_2004, ran.pars = TRUE)$conf.high)

# only 2004 dogfish
only2004 <- final |> filter(year == 2004)
dummy_mesh <- sdmTMB::make_mesh(only2004, c("UTM.lon", "UTM.lat"), n_knots = 3)
m_2004 <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1, #+ (1 | fishing_event_id), #doesn't converge
  mesh = dummy_mesh,
  spatial = "off",
  spatiotemporal = "off",
  data = only2004,
  offset = only2004$offset,
  family = betabinomial(),
  control = sdmTMBcontrol(multiphase = FALSE)
)
sanity(m_2004)
m_2004
tidy(m_2004, ran.pars = TRUE)

exp(coef(m_2004))
exp(tidy(m_2004, ran.pars = TRUE)$conf.low)
exp(tidy(m_2004, ran.pars = TRUE)$conf.high)

# 2023
only2023 <- final |> filter(year == 2023)
dummy_mesh <- sdmTMB::make_mesh(only2023, c("UTM.lon", "UTM.lat"), n_knots = 3)
m_2023 <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1, # + (1 | fishing_event_id),
  mesh = dummy_mesh,
  spatial = "off",
  spatiotemporal = "off",
  data = only2023,
  offset = only2023$offset,
  family = betabinomial(), #yelloweye and dogfish
  #family = binomial(), #quillback
  control = sdmTMBcontrol(multiphase = FALSE)
)
sanity(m_2023)
m_2023

exp(coef(m_2023))
exp(tidy(m_2023, ran.pars = TRUE)$conf.low)
exp(tidy(m_2023, ran.pars = TRUE)$conf.high)


# only 2024
only2024 <- final |> filter(year == 2024)
dummy_mesh <- sdmTMB::make_mesh(only2024, c("UTM.lon", "UTM.lat"), n_knots = 3)
m_2024 <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1, # + (1 | fishing_event_id),
  mesh = dummy_mesh,
  spatial = "off",
  spatiotemporal = "off",
  data = only2024,
  offset = only2024$offset,
  family = binomial(),
  control = sdmTMBcontrol(multiphase = FALSE)
)
sanity(m_2024)
m_2024
exp(coef(m_2024))
tidy(m_2024, ran.pars = TRUE)

# rm 2024 and include locations as a random effect
#should this be the top model??
no2024 <- filter(final, year != 2024)
dummy_mesh <- sdmTMB::make_mesh(no2024, c("UTM.lon", "UTM.lat"), n_knots = 3)
no2024$location_f <- as.factor(no2024$location)
location <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1 + (1 | location_f) + (1 | grouping_desc2),
  mesh = dummy_mesh,
  spatial = "off",
  spatiotemporal = "off",
  data = no2024,
  offset = no2024$offset,
  family = betabinomial(),
  control = sdmTMBcontrol(multiphase = FALSE)
)
sanity(location)
location
exp(coef(location))
tidy(location, ran.pars = TRUE)
exp(coef(location))
exp(tidy(location, ran.pars = TRUE)$conf.low)
exp(tidy(location, ran.pars = TRUE)$conf.high)


# 2004 and only second depth to compare values across the comp sets
d2 <- filter(final, year == 2004)
d2 <- filter(d2, grouping_desc2 == "SoG Dogfish 56 - 110 m")
dummy_mesh <- sdmTMB::make_mesh(d2, c("UTM.lon", "UTM.lat"), n_knots = 3)
d2$location_f <- as.factor(d2$location)
d2model <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1, # + (1 | fishing_event_id),
  mesh = dummy_mesh,
  spatial = "off",
  spatiotemporal = "off",
  data = d2,
  offset = d2$offset,
  family = betabinomial(),
  control = sdmTMBcontrol(multiphase = FALSE)
)
sanity(d2model)
exp(coef(d2model))
tidy(d2model, ran.pars = TRUE)
exp(coef(d2model))
exp(tidy(d2model, ran.pars = TRUE)$conf.low)
exp(tidy(d2model, ran.pars = TRUE)$conf.high)





#save model
saveRDS(mrandom, paste0("output/calibration_model_", species, ".rds"))

# save coeff
saveRDS(tidy(mrandom, ran.pars = TRUE), paste0("output/calibration_coeff_model_", species, ".rds"))

AIC(location)
AIC(m_2023)
AIC(m_2004)
AIC(m_2023)
AIC(m)
AIC(mrandom)

species <- data.frame(species = c("Yelloweye rockfish", "Quillback Rockfish", "Pacific Spiny Dogfish"))
q <- data.frame(col = c("rho (CI) 2004", "rho (CI) 2023", "rho (CI) 2024", "rho (CI) (all)"))
exp(coef(m_2004))
exp(tidy(m_2004, ran.pars = TRUE)$conf.low)
exp(tidy(m_2004, ran.pars = TRUE)$conf.high)

exp(coef(m_2023))
exp(tidy(m_2023, ran.pars = TRUE)$conf.low)
exp(tidy(m_2023, ran.pars = TRUE)$conf.high)

exp(coef(m_2024))
exp(tidy(m_2024, ran.pars = TRUE)$conf.low)
exp(tidy(m_2024, ran.pars = TRUE)$conf.high)

sanity(mrandom)
exp(coef(mrandom))
exp(tidy(mrandom, ran.pars = TRUE)$conf.low)
exp(tidy(mrandom, ran.pars = TRUE)$conf.high)

exp(coef(location))
exp(tidy(location, ran.pars = TRUE)$conf.low)
exp(tidy(location, ran.pars = TRUE)$conf.high)
