library(dplyr)
library(ggplot2)
library(tidyr)
library(sdmTMB)
library(stringr)
library(tidyverse)

species <- "north pacific spiny dogfish"

d <- readRDS("data-raw/wrangled-hbll-dog-sets.rds")

d |>
  filter(catch_count != 0) |>
  filter(species_common_name == species) |>
  group_by(year) |>
  tally()

unique(d$hook_desc)

#d <- d |> filter(grepl("COMPARISON", activity_desc))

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

d |>
  filter(catch_count != 0) |>
  filter(hooksize_desc == "12/0") |>
  filter(species_common_name == species) |>
  group_by(year) |>
  tally()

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

comp_df <-
  lapply(unique(d$fishing_event_id), function(i) { # puts the fishing events on the same line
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

# Plot calibration data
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

dummy_mesh <- sdmTMB::make_mesh(final, c("UTM.lon", "UTM.lat"), n_knots = 10)

# intercept, all years
final |>
  filter(catch_jhook > 0) |>
  tally()

mrandom <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1,
  mesh = dummy_mesh,
  spatial = "off",
  spatiotemporal = "off",
  data = final,
  offset = final$offset,
  family = betabinomial(),
  control = sdmTMBcontrol(multiphase = FALSE)
)

mrandomb <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1,
  mesh = dummy_mesh,
  spatial = "off",
  spatiotemporal = "off",
  data = final,
  offset = final$offset,
  family = binomial(),
  control = sdmTMBcontrol(multiphase = FALSE)
)

AIC(mrandomb)
AIC(mrandom)

mrandom
sanity(mrandom)
tidy(mrandom)
exp(coef(mrandom))
exp(tidy(mrandom, ran.pars = TRUE)$conf.low)
exp(tidy(mrandom, ran.pars = TRUE)$conf.high)

# only 2004
only2004 <- final |> filter(year == 2004)
only2004 |>
  filter(catch_jhook > 0) |>
  tally()
m_2004 <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1,
  mesh = dummy_mesh, spatial = "off",
  spatiotemporal = "off",
  data = only2004,
  offset = only2004$offset,
  family = betabinomial(),
  control = sdmTMBcontrol(multiphase = FALSE)
)
sanity(m_2004)
tidy(m_2004, ran.pars = TRUE)
exp(coef(m_2004))
exp(tidy(m_2004, ran.pars = TRUE)$conf.low)
exp(tidy(m_2004, ran.pars = TRUE)$conf.high)


# 2023
only2023 <- final |> filter(year == 2023)
only2023 |>
  filter(catch_jhook > 0) |>
  tally()

m_2023 <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1,
  mesh = dummy_mesh, spatial = "off",
  spatiotemporal = "off",
  data = only2023,
  offset = only2023$offset,
  family = binomial(), #<- binomial converges but left it at beta and removed from the paper
  control = sdmTMBcontrol(multiphase = FALSE)
)
sanity(m_2023)
m_2023

# overdispersion?
sum(residuals(m_2023, type = "pearson")^2, na.rm = TRUE) / df.residual(m_2023)
exp(coef(m_2023))
exp(tidy(m_2023, ran.pars = TRUE)$conf.low)
exp(tidy(m_2023, ran.pars = TRUE)$conf.high)

# 2024
only2024 <- final |> filter(year == 2024)
only2024 |>
  filter(catch_jhook > 0) |>
  tally()

m_2024 <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1,
  spatial = "off",
  mesh = dummy_mesh,
  spatiotemporal = "off",
  data = only2024,
  offset = only2024$offset,
  family = betabinomial(),
  control = sdmTMBcontrol(multiphase = FALSE)
)
sanity(m_2024)
m_2024

exp(coef(m_2024))
exp(tidy(m_2024, ran.pars = TRUE)$conf.low)
exp(tidy(m_2024, ran.pars = TRUE)$conf.high)

# 2004 and only second depth to compare values across the comp sets
d2 <- filter(final, year == 2004)
d2 <- filter(d2, grouping_desc2 == "SoG Dogfish 56 - 110 m")
d2 |>
  filter(catch_jhook > 0) |>
  tally()

d2model <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1,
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


# save model
saveRDS(mrandom, paste0("output/calibration_model_", species, ".rds"))

# save coeff
saveRDS(tidy(mrandom, ran.pars = TRUE), paste0("output/calibration_coeff_model_", species, ".rds"))

# not comparable
AIC(m_2023)
AIC(m_2004)
AIC(d2model)
AIC(m_2023)
AIC(mrandom)

all2004 <- paste0(round(exp(coef(m_2004)), 2)[1], " (", round(exp(tidy(m_2004, ran.pars = TRUE)$conf.low), 2)[1], "-", round(exp(tidy(m_2004, ran.pars = TRUE)$conf.high), 2), ")")

all2004d2 <- paste0(round(exp(coef(d2model)), 2)[1], " (", round(exp(tidy(d2model, ran.pars = TRUE)$conf.low), 2)[1], "-", round(exp(tidy(d2model, ran.pars = TRUE)$conf.high), 2), ")")

m_2023params <- paste0(round(exp(coef(m_2023)), 2)[1], " (", round(exp(tidy(m_2023, ran.pars = TRUE)$conf.low), 2)[1], "-", round(exp(tidy(m_2023, ran.pars = TRUE)$conf.high), 2), ")")

all2024 <- paste0(round(exp(coef(m_2024)), 2)[1], " (", round(exp(tidy(m_2024, ran.pars = TRUE)$conf.low), 2)[1], "-", round(exp(tidy(m_2024, ran.pars = TRUE)$conf.high), 2), ")")

allyears <- paste0(round(exp(coef(mrandom)), 2)[1], " (", round(exp(tidy(mrandom, ran.pars = TRUE)$conf.low), 2)[1], "-", round(exp(tidy(mrandom, ran.pars = TRUE)$conf.high), 2), ")")

# coefs_2004 <- tidy(m_2004, conf.int = TRUE) |> mutate(model = ) #, exponentiate = TRUE)
# coefs_2023 <- tidy(m_2023, conf.int = TRUE) #, exponentiate = TRUE)
# coefs_2024 <- tidy(m_2024, conf.int = TRUE) #, exponentiate = TRUE)
# coefs_d2 <- tidy(d2model, conf.int = TRUE) #, exponentiate = TRUE)
# coefs_allyears <- tidy(mrandom, conf.int = TRUE) #, exponentiate = TRUE)
#
# ggplot(coefs_exp, aes(x = estimate, y = reorder(term, estimate))) +
#   geom_vline(xintercept = 1, linetype = "dashed", color = "grey50") +
#   geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2) +
#   geom_point(size = 2.5) +
#   labs(x = "Estimate", y = NULL) +
#   theme_bw()
