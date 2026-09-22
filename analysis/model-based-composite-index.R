library(dplyr)
library(ggplot2)
library(tidyr)
library(sdmTMB)
library(stringr)


# offset with j hooks requires hooks and soak time as it was variable during the 2004 calibration, 3 hours for 1986 and 1989, and then 2 hours for the remainder

species = "yelloweye rockfish"
# species <- "north pacific spiny dogfish"
#species <- "quillback rockfish" # very few catches on j hooks across any of the years. be wary of results

d <- readRDS("data-raw/wrangled-hbll-dog-sets.rds") |> filter(reason_desc != "BIOLOGICAL SAMPLING")
sort(unique(d$year))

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

final <- sdmTMB::add_utm_columns(
  comp_df,
  ll_names = c("longitude", "latitude"),
  ll_crs = 4326,
  utm_names = c("UTM.lat", "UTM.lon")
)


# all data, intercept only
mesh <- sdmTMB::make_mesh(final, c("UTM.lon", "UTM.lat"), n_knots = 3)
final$fishing_event_id_f <- as.factor(final$fishing_event_id)
final$year_f <- as.factor(final$year)

m <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1, #spiny dogfish not enough data for the others
  mesh = dummy_mesh,
  spatial = "off",
  spatiotemporal = "off",
  data = final,
  offset = final$offset,
  family = binomial(),
  control = sdmTMBcontrol(multiphase = FALSE)
)
m
sanity(m)
tidy(m)
n <- nrow(m$data)

#intercept and random facotr
mrandom <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1 + (1 | year_f),
  # cbind(catch_circle, catch_jhook) ~ 1 + (1|(fishing_event_id_f)), #spiny dogfish not enough data for the others
  mesh = dummy_mesh,
  spatial = "off",
  spatiotemporal = "off",
  data = final,
  offset = final$offset,
  family = binomial(),
  control = sdmTMBcontrol(multiphase = FALSE)
)
mrandom
sanity(mrandom)
tidy(mrandom)
n <- nrow(mrandom$data)

# betabinomial test
dummy_mesh <- sdmTMB::make_mesh(final, c("UTM.lon", "UTM.lat"), n_knots = 3)
final$fishing_event_id_f <- as.factor(final$fishing_event_id)
final <- final |> mutate(catch_circle_p = catch_circle / exp(offset_circle))
final <- final |> mutate(catch_jhook_p = catch_jhook / exp(offset_jhook))
weights <- exp(final$offset)

mbb <- sdmTMB(
  cbind(catch_circle_p, catch_jhook_p) ~ 1,
  # cbind(catch_circle, catch_jhook) ~ 1 + (1|(fishing_event_id_f)), #spiny dogfish not enough data for the others
  mesh = dummy_mesh,
  spatial = "off",
  spatiotemporal = "off",
  data = final,
  weights = weights,
  family = betabinomial(),
  control = sdmTMBcontrol(multiphase = FALSE)
)
mbb
sanity(mbb) # didn't converge for quillback
coef(mbb)
tidy(mbb, ran.pars = TRUE)







#save model
saveRDS(m, paste0("output/calibration_model_", species, ".rds"))

# save coeff
saveRDS(tidy(m, ran.pars = TRUE), paste0("output/calibration_coeff_model_", species, ".rds"))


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

sanity(m)
exp(coef(m))
exp(tidy(m, ran.pars = TRUE)$conf.low)
exp(tidy(m, ran.pars = TRUE)$conf.high)
