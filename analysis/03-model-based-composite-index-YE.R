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
# take HBLL rows from the renamed data so their coordinates match the dogfish
# rows and the prediction grid (previously taken from dorig, which put the HBLL
# sets in a separate region with x and y swapped)
hbll <- dorig |>
  rename("UTM.lat" = UTM.lon, "UTM.lon" = UTM.lat) |>
  filter(survey_abbrev %in% c("HBLL INS S", "HBLL INS N"))

jhook_id_keep <- d |>
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)

circle_id_keep <- d |>
  filter(hook_desc == "CIRCLE HOOK") |>
  pull(fishing_event_id)

a <- filter(d, fishing_event_id %in% jhook_id_keep)
b <- filter(d, fishing_event_id %in% circle_id_keep)
# paired comparative sets are in both a and b, so drop the duplicates
d <- bind_rows(a, b) |> distinct()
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
  mutate(offset = offset_hksoak) # offset_hksoak is already log(hooks * soak)

d$survey_f <- as.factor(d$survey)
d <- d |> mutate(julian_c = julian - mean(julian))
d <- d |> drop_na(catch_count)
d <- within(d, survey_f <- relevel(survey_f, ref = "dog")) # set the baseline survey

# Era intercept: 1986 and 1989 were fished with J-hooks only, so the J-hook
# coefficient and the abundance level in those years are confounded. Without a
# free intercept for that era, the temporal smoother (which favours continuity
# across the 1989-2003 gap) feeds into the J-hook coefficient. With it, the
# J-hook coefficient is informed only by the paired comparative sets.
d$old_era <- as.integer(d$year < 1990) # 2003 HBLL sets are in the new era
stopifnot(all(d$survey[d$old_era == 1] == "dog-jhook"))

mesh <- sdmTMB::make_mesh(d, c("UTM.lon", "UTM.lat"), cutoff = 10)
all_years <- seq(min(d$year), max(d$year))
missing_years <- setdiff(all_years, unique(d$year))

# Random walk year effect with a lognormal prior on its SD (mode at 0.3) to
# keep it off zero; IID spatiotemporal fields. collapse_spatial_variance drops
# a field whose SD goes to zero (here the IID spatiotemporal field).
sdlog <- 0.5
sigma_V_prior <- lognormal_prior(log(0.3) + sdlog^2, sdlog)

fit_index <- function(family, temporal = c("rw_year", "rw_field")) {
  temporal <- match.arg(temporal)
  rw_year <- temporal == "rw_year"
  sdmTMB(
    catch_count ~ survey_f + old_era + s(julian_c),
    data = d,
    mesh = mesh,
    offset = d$offset,
    family = family,
    time = "year",
    spatial = "on",
    spatiotemporal = if (rw_year) "iid" else "rw",
    time_varying = if (rw_year) ~1,
    time_varying_type = "rw0",
    priors = if (rw_year) sdmTMBpriors(sigma_V = sigma_V_prior) else sdmTMBpriors(),
    extra_time = missing_years,
    control = sdmTMBcontrol(multiphase = FALSE, collapse_spatial_variance = TRUE)
  )
}

mnb1 <- fit_index(nbinom1())
mnb2 <- fit_index(nbinom2())
sanity(mnb1)
sanity(mnb2)
aic <- c(nbinom1 = AIC(mnb1), nbinom2 = AIC(mnb2))
aic
m <- list(nbinom1 = mnb1, nbinom2 = mnb2)[[names(which.min(aic))]]
tidy(m, conf.int = TRUE)
tidy(m, "ran_pars", conf.int = TRUE)

# sensitivity: random walk spatiotemporal field instead (no year effect)
m_rwfield <- fit_index(family(m), "rw_field")
sanity(m_rwfield)

# model-implied calibration factor: rho = exp(-b_jhook)
implied_rho <- function(fit, label) {
  b <- tidy(fit, conf.int = TRUE) |> filter(term == "survey_fdog-jhook")
  tibble(species = species, model = label, rho = exp(-b$estimate),
    lwr = exp(-b$conf.high), upr = exp(-b$conf.low))
}
rho_tab <- bind_rows(
  implied_rho(m, "RW year + IID fields"),
  implied_rho(m_rwfield, "RW field")
)
rho_tab

saveRDS(m, file = paste0("output/model-based-calibration", species, ".rds"))
saveRDS(list(aic = aic, rho = rho_tab), file = paste0("output/model-based-summary-", species, ".rds"))

grid_dog <- gfplot::dogfish_grid$grid %>%
  mutate(UTM.lat = X / 1e3, UTM.lon = Y / 1e3) |>
  distinct()
grid_dog <- replicate_df(grid_dog, "year", all_years)
grid_dog$julian_c <- 0
grid_dog$survey_f <- "dog"
grid_dog$old_era <- as.integer(grid_dog$year < 1990)

# 1990-2002 are on the new-era level and so are not interpretable: the step
# between eras is a free parameter. Flag them so they are not plotted.
flag_years <- function(index) {
  mutate(index, era = ifelse(year < 1990, "J-hook era", "circle-hook era"),
    show = year < 1990 | year >= 2003)
}

index <- get_index(m, newdata = grid_dog, bias_correct = TRUE) |> flag_years()
saveRDS(index, file = paste0("output/model-based-index-", species, ".rds"))

index_rwfield <- get_index(m_rwfield, newdata = grid_dog, bias_correct = TRUE) |> flag_years()
saveRDS(index_rwfield, file = paste0("output/model-based-index-rwfield-", species, ".rds"))
