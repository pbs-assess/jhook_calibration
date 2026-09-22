library(dplyr)
library(ggplot2)
library(tidyr)
library(sdmTMB)
library(stringr)

species <- "yelloweye rockfish"
# species <- "quillback rockfish" # very few catches on j hooks across any of the years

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
sort(unique(d$year)) # get rid of 2004??

# load model outputs
coeffsy <- readRDS("output/calibration_coeff_model_yelloweye rockfish.rds")
coeffsq <- readRDS("output/calibration_coeff_model_quillback rockfish.rds")
my <- readRDS("output/calibration_model_yelloweye rockfish.rds")
mq <- readRDS("output/calibration_model_quillback rockfish.rds")

data <- readRDS("data-raw/wrangled-hbll-dog-sets.rds")
minx <- min(data$UTM.lat)
miny <- min(data$UTM.lon)
maxx <- max(data$UTM.lat)
maxy <- max(data$UTM.lon)

# original data model params
fit_s <- summary(my$sd_report, select = "fixed")
b_0 <- tidy(my, ran.pars = TRUE)$estimate

sim_paired_sets <- function(model_fit, nsets, b0 = b0) {
  set.seed(123)

  coords_sim <- data.frame(
    set_id = 1:nsets,
    UTM.lat = runif(nsets, min = minx, max = maxx),
    UTM.lon = runif(nsets, min = miny, max = maxy),
    catch_sim = sample(
      x = my$data$catch_circle + my$data$catch_jhook,
      size = nsets,
      replace = TRUE
    ),
    offset = 0
  )

  prob_c <- plogis(b_0 + coords_sim$offset)

  coords_sim$catch_circle <- rbinom(
    n = nrow(coords_sim),
    size = coords_sim$catch_sim,
    prob = prob_c
  )

  coords_sim$catch_jhook <- coords_sim$catch_sim - coords_sim$catch_circle

  d_sim <- coords_sim |>
    mutate(n_sets_target = nsets)

  return(d_sim)
}

s10 <- sim_paired_sets(my, nsets = 10)
s20 <- sim_paired_sets(my, nsets = 20)
s30 <- sim_paired_sets(my, nsets = 30)
s40 <- sim_paired_sets(my, nsets = 40)
s50 <- sim_paired_sets(my, nsets = 50)
s75 <- sim_paired_sets(my, nsets = 75)
s100 <- sim_paired_sets(my, nsets = 100)
s200 <- sim_paired_sets(my, nsets = 200)
s300 <- sim_paired_sets(my, nsets = 300)

fit_sim_model <- function(sim_df) {
  dummy_mesh_sim <- make_mesh(sim_df, xy_cols = c("UTM.lat", "UTM.lon"), cutoff = 5)

  fit_sim <- sdmTMB(
    cbind(catch_circle, catch_jhook) ~ 1,
    mesh = dummy_mesh_sim,
    family = binomial(),
    spatial = "off",
    spatiotemporal = "off",
    data = sim_df
  )

  return(
    df <-
      data.frame(
        n_sets = unique(sim_df$n_sets_target),
        estimate = exp(coef(fit_sim)),
        conf.low = exp(tidy(fit_sim, ran.pars = TRUE)$conf.low),
        conf.high = exp(tidy(fit_sim, ran.pars = TRUE)$conf.high)
      ) |>
      mutate(width = conf.high - conf.low) |>
      mutate(perc.of.mean = (width / 2) / estimate) # not symmetrical though? sd/mean to get cv
  )
}


final <- bind_rows(
  fit_sim_model(s10),
  fit_sim_model(s20),
  fit_sim_model(s30),
  fit_sim_model(s40),
  fit_sim_model(s50),
  fit_sim_model(s75),
  fit_sim_model(s100),
  fit_sim_model(s200),
  fit_sim_model(s300)
)
final
