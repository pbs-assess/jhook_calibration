library(dplyr)
library(ggplot2)
library(tidyr)
library(sdmTMB)
library(stringr)

species <- "quillback rockfish" # very few catches on j hooks across any of the years. be wary!!

d <- readRDS("data-raw/wrangled-hbll-dog-sets.rds")
sort(unique(d$year))

d |>
  filter(catch_count != 0) |>
  filter(species_common_name == species) |>
  group_by(year) |>
  tally()

test <- filter(d, species_common_name == "quillback rockfish")
test |>
  group_by(year) |>
  reframe(tally = sum(catch_count))
test |>
  group_by(year) |>
  reframe(tally = sum(catch_count == 0))
test |>
  group_by(year) |>
  tally()

d <- d |> filter(grepl("COMPARISON", activity_desc))

d$location <- word(d$grouping_desc, 1, sep = "\\,") # note 2024 fishing doesn't have a location

id_keep <- d |>
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)

d <- filter(d, fishing_event_id %in% id_keep) |>
  arrange(year, fishing_event_id, survey_abbrev) |>
  drop_na(offset_hksoak) |>
  dplyr::select(species_common_name, year, fishing_event_id, year, hooksize_desc, grouping_depth_id, catch_count, time_deployed, time_begin_retrieval, time_retrieved, lglsp_hook_count, latitude, longitude, depth_m, offset_hksoak, grouping_depth_id, grouping_desc, location) |>
  mutate(offset = offset_hksoak) # offset_hksoak is already log(hooks * soak)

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

final <- sdmTMB::add_utm_columns(
  comp_df,
  ll_names = c("longitude", "latitude"),
  ll_crs = 4326,
  utm_names = c("UTM.lat", "UTM.lon")
)

final$fishing_event_id_f <- as.character(final$fishing_event_id)


dummy_mesh <- sdmTMB::make_mesh(final, c("UTM.lon", "UTM.lat"), n_knots = 10)

# 2004
d2004 <- final |> filter(year == 2004)
d2004 |> filter(catch_jhook >0) |> tally()
# two positive sets on the J-hooks once the Northumberland Channel set
# (5490376) is included
m2004 <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1,
  mesh = dummy_mesh,
  spatial = "off",
  spatiotemporal = "off",
  data = d2004,
  offset = d2004$offset,
  family = binomial(), # betabinomial does not converge
  control = sdmTMBcontrol(multiphase = FALSE)
)
sanity(m2004)

# 2023 models -------------------------------------------------------------
d2023 <- final |> filter(year == 2023)
d2023 |> filter(catch_jhook >0) |> tally()
# only one set on Jhooks with a positive catch

# 2024 models -------------------------------------------------------------
d2024 <- final |> filter(year == 2024)
d2024 |> filter(catch_jhook >0) |> tally()
# all sets are zero on the Jhooks

# all years ---------------------------------------------------------------
# 8 sets with catch on the circle hooks
# 2 sets with catches on the j hook and one of those didn't catch any on the circle hooks


final |> filter(catch_jhook >0) |> tally()

m_all <- sdmTMB(
  cbind(catch_circle, catch_jhook) ~ 1,
  mesh = dummy_mesh,
  spatial = "off",
  spatiotemporal = "off",
  data = final,
  offset = final$offset,
  family = binomial(),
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

# 2004 NA
params2004 <- paste0(round(exp(coef(m2004)), 2)[1], " (", round(exp(tidy(m2004, ran.pars = TRUE)$conf.low), 2)[1], "-", round(exp(tidy(m2004, ran.pars = TRUE)$conf.high), 2), ")")
params2004
# 2023 NA
# 2024 NA

all <- paste0(round(exp(coef(m_all)), 2)[1], " (", round(exp(tidy(m_all, ran.pars = TRUE)$conf.low), 2)[1], "-", round(exp(tidy(m_all, ran.pars = TRUE)$conf.high), 2), ")")
all
