library(dplyr)
library(ggplot2)
library(tidyr)
library(sdmTMB)
library(stringr)

species <- "yelloweye rockfish"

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
  dplyr::select(species_common_name, year, fishing_event_id, year, hooksize_desc, grouping_depth_id, catch_count, time_deployed, time_begin_retrieval, time_retrieved, lglsp_hook_count, latitude, longitude, depth_m, offset_hksoak, grouping_depth_id, grouping_desc, location) |>
  # mutate(month = lubridate::month(time_retrieved)) |>
  # mutate(survey_abbrev = ifelse(month == 8, "HBLL", "DOG")) |>
  mutate(offset = log(offset_hksoak * lglsp_hook_count))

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

final <- sdmTMB::add_utm_columns(
  comp_df,
  ll_names = c("longitude", "latitude"),
  ll_crs = 4326,
  utm_names = c("UTM.lat", "UTM.lon")
)
final$fishing_event_id_f <- as.factor(final$fishing_event_id)

ggplot(d, aes(year, catch_count, colour = survey_abbrev_hooks)) + geom_jitter() + facet_wrap(~year)

#### Estimate calibration factors from comparative sets ----

#NOTE only two sets have positive catches on the jhooks, all others are zero!
#I just said not possible to fit

# d2004 <- final |> filter(year == 2004)
# dummy_mesh <- sdmTMB::make_mesh(d2004, c("UTM.lon", "UTM.lat"), n_knots = 3)
# m_2004 <- sdmTMB(
#   cbind(catch_circle, catch_jhook) ~ 1 + (1|grouping_desc2), #don't have the data from this, but this is probably how te model should be parameterized.
#   #or (1|location)
#   mesh = dummy_mesh,
#   spatial = "off",
#   spatiotemporal = "off",
#   data = d2004,
#   offset = d2004$offset,
#   family = betabinomial(),
#   control = sdmTMBcontrol(multiphase = FALSE)
# )
# sanity(m_2004)
# exp(coef(m_2004))
# exp(tidy(m_2004, ran.pars = TRUE)$conf.low)
# exp(tidy(m_2004, ran.pars = TRUE)$conf.high)
#
# m_2004r <- update(m_2004, formula = cbind(catch_circle, catch_jhook) ~ 1 )
# exp(coef(m_2004r))
# exp(tidy(m_2004r, ran.pars = TRUE)$conf.low)
# exp(tidy(m_2004r, ran.pars = TRUE)$conf.high)
#
# m_2004glm <- glm(
#   cbind(catch_circle, catch_jhook) ~ 1 + (1 | year),
#   data = d2004,
#   offset = d2004$offset,
#   family = binomial()
# )
# sum(residuals(m_2004glm, type = "pearson")^2, na.rm = TRUE) / df.residual(m_2004glm)
# m_2004_q <- update(m_2004glm, family = quasibinomial(link = "logit"))
# sum(residuals(m_2004_q, type = "pearson")^2, na.rm = TRUE) / df.residual(m_2004_q)
#
# #binomial models are overdispersed


# 2023 models -------------------------------------------------------------
d2023 <- final |> filter(year == 2023)
#NA only one capture on the six sets, 5 sets captured zero on both hooks

# 2024 models -------------------------------------------------------------
d2024 <- final |> filter(year == 2024)
#only four sets
#one set has a zero capture on the Jhooks, all others are positive catches
dummy_mesh <- sdmTMB::make_mesh(d2024, c("UTM.lon", "UTM.lat"), n_knots = 3)
m_2024 <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1,
  mesh = dummy_mesh,
  spatial = "off",
  spatiotemporal = "off",
  data = d2024,
  offset = d2024$offset,
  family = betabinomial(),
  control = sdmTMBcontrol(multiphase = FALSE)
)
sanity(m_2024)
exp(coef(m_2024))
exp(tidy(m_2024, ran.pars = TRUE)$conf.low)
exp(tidy(m_2024, ran.pars = TRUE)$conf.high)

m_2024r <- update(m_2024, formula = cbind(catch_circle, catch_jhook) ~ 1 )
exp(coef(m_2024r))
exp(tidy(m_2024r, ran.pars = TRUE)$conf.low)
exp(tidy(m_2024r, ran.pars = TRUE)$conf.high)

m_2024glm <- glm(
  cbind(catch_circle, catch_jhook) ~ 1 ,
  data = d2024,
  offset = d2024$offset,
  family = binomial()
)
sum(residuals(m_2024glm, type = "pearson")^2, na.rm = TRUE) / df.residual(m_2024glm)
m_2024_q <- update(m_2024glm, family = quasibinomial(link = "logit"))
sum(residuals(m_2024_q, type = "pearson")^2, na.rm = TRUE) / df.residual(m_2024_q)


# all years ---------------------------------------------------------------

#NOTE only 5 positive catches
dummy_mesh <- sdmTMB::make_mesh(final, c("UTM.lon", "UTM.lat"), n_knots = 3)
m_all <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1 ,
  mesh = dummy_mesh,
  spatial = "off",
  spatiotemporal = "off",
  data = final,
  offset = final$offset,
  family = betabinomial(),
  control = sdmTMBcontrol(multiphase = FALSE)
)
sanity(m_all)
tidy(m_all)
exp(coef(m_all))
exp(tidy(m_all, ran.pars = TRUE)$conf.low)
exp(tidy(m_all, ran.pars = TRUE)$conf.high)



# save top models ---------------------------------------------------------

saveRDS(m_all, paste0("output/calibration_model_", species, ".rds"))

# save coeff
saveRDS(tidy(m_all, ran.pars = TRUE), paste0("output/calibration_coeff_model_", species, ".rds"))


# generate and save table with estimated coeffs from each year and --------

species <- data.frame(species = species)
q <- data.frame(col = c("rho (CI) 2004", "rho (CI) 2023", "rho (CI) 2024", "rho (CI) (all)"))
#2004 NA
#2023 NA
exp(coef(m_2024))
exp(tidy(m_2024, ran.pars = TRUE)$conf.low)
exp(tidy(m_2024, ran.pars = TRUE)$conf.high)

sanity(m_all)
exp(coef(m_all))
exp(tidy(m_all, ran.pars = TRUE)$conf.low)
exp(tidy(m_all, ran.pars = TRUE)$conf.high)

