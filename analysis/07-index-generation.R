saveRDS(m, "output/quillback_calibration_model.rds") #save ye, quillback and dogfish top model
saveRDS(m, "output/quillback_calibration_model.rds") #save ye, quillback and dogfish top model
saveRDS(m, "output/quillback_calibration_model.rds") #save ye, quillback and dogfish top model

topm <- m #for yelloweye
topm <- m #for quillback
topm <- m #for dogfish

# Plot random effect (station effect)
# station_re <- as.list(m3$sd_report, what = "Estimate")$re_b_pars[, 1]
# final %>%
#   mutate(station_re = station_re) %>%
#   ggplot(aes(x = station_re)) +
#   geom_histogram() +
#   facet_wrap(vars(year))


#### Calibrated SoG dogfish circle and jhook spatiotemporal model with comparative sets ----
# Prediction grid from the HBLL stations
log_rho_CF <- coef(topm)["(Intercept)"]

survey = "dog-circle"
#survey = "all-dog"

d <- readRDS("data-raw/wrangled-hbll-dog-sets.rds")
djhook <- d |> filter(grepl("COMPARISON", activity_desc))
id_keep <- djhook |>
  filter(year == 2004) |>  #keep 2004 but not the other j hook comp work
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)
dog <- d |> filter(survey_abbrev == "DOG")
sort(unique(dog$year))
comp <- filter(d, fishing_event_id %in% id_keep)
sort(unique(comp$year))
dog2023 <- filter(d, year == 2023 & survey_abbrev == "OTHER" & hooksize_desc == "14/0" & time_deployed > "2023-09-20 00:00:00 UTC")

dogfish <- rbind(dog, comp, dog2023)

#pull out the 2024 j hook comp work as that was during the hbll
dogfish2024 <- filter(dogfish, year == 2024 & survey_abbrev == "OTHER") |>
  pull(fishing_event_id)
dogfish <- filter(dogfish, !fishing_event_id %in% dogfish2024)

dogfish$hook_desc
unique(dogfish$year)

dogfish <- filter(dogfish, year %in% c(2004, 2005,2008,2011,2014, 2019, 2023) & hook_desc == "CIRCLE HOOK")


unique(dogfish$species_common_name)
unique(dogfish$survey_abbrev)
unique(dogfish$survey_sep)
sort(unique(dogfish$year))

dogfish <- filter(dogfish, species_common_name == species) |> distinct()

dogfish2 <-
  dogfish |>
  # filter(d, !grepl("COMPARISON"), survey_abbrev != "dog-jhook") %>%
  # filter(d, !grepl("COMPARISON"), activity_desc) %>%

  mutate(
    offset_rho = offset_hksoak - ifelse(hook_desc == "J-HOOK", log_rho_CF, 0),
    cpue = catch_count / exp(offset_hksoak),
    cpue_rho = catch_count / exp(offset_rho)
  ) %>%
  arrange(year)


dogfish2 <- dogfish2 |> mutate(
  grouping_desc2 =
    ifelse(grepl("0 - 55 m", grouping_desc), "SoG Dogfish 0 - 55 m",
           ifelse(grepl("56 - 110 m", grouping_desc), "SoG Dogfish 56 - 110 m",
                  ifelse(grepl("111 - 165 m", grouping_desc), "SoG Dogfish 111 - 165 m",
                         ifelse(grepl("166 - 220 m", grouping_desc), "SoG Dogfish 166 - 220 m", "SoG Dogfish > 200 m")
                  )
           )
    )
)


ggplot(dogfish2, aes(longitude, latitude, fill = cpue_rho)) +
  geom_point(shape = 21) +
  facet_grid(vars(year)) +
  scale_fill_viridis_c(trans = "sqrt")

ggplot(dogfish2, aes(depth_m, cpue_rho, colour = hooksize_desc)) +
  geom_point(shape = 21) +
  # facet_grid(vars(survey)) +
  scale_fill_viridis_c()

ggplot(dogfish2, aes(year, log(cpue), colour = hooksize_desc)) +
  geom_jitter(shape = 21) +
  scale_fill_viridis_c()

ggplot(dogfish2, aes(year, (cpue_rho), colour = hooksize_desc)) +
  geom_jitter(shape = 21) +
  scale_fill_viridis_c()

ggplot(dogfish2, aes(year, catch_count)) +
  geom_jitter(shape = 21) +
  scale_fill_viridis_c()

dogfish2 <- dogfish2 |> drop_na(offset_rho)


# model just DOG surveys
#dogfish2 <- filter(dogfish2, !year %in% c(1986, 1989) & hooksize_desc != "12/0" & year != 2024)
#dogfish2 <- filter(dogfish2, !year %in% c(1986, 1989) & hooksize_desc != "12/0" & year != 2024)
unique(dogfish2$year)



dogfish2$exp_offset <- exp(dogfish2$offset)
dogfish2$catch_prop <- dogfish2$catch_count/dogfish2$exp_offset
dogfish2$depth_f <- as.factor(dogfish2$grouping_desc2)
dogfish2$julian_c <- dogfish2$julian - mean(dogfish2$julian)
weights = dogfish2$offset

dogfish2 <- dogfish2 |> drop_na(catch_prop)
dogfish2$catch_prop
weights
dogfish2$exp_offset

mesh <- sdmTMB::make_mesh(
  dogfish2,
  c("UTM.lon", "UTM.lat"),
  n_knots = 5 #10 for quillback
)

fit <- sdmTMB( # composite index
  catch_count ~ 1,
  #catch_count ~ 1 + (1 | depth_f), #+ s(julian ), # + log_botdepth,
  #catch_count ~ 1 + s(julian_c), # + log_botdepth,
  mesh = mesh,
  data = dogfish2,
  offset = dogfish2$offset_rho,
  spatial = "off",
  spatiotemporal = "rw",
  time = "year",
  #extra_time = c(2006, 2007, 2009, 2010, 2012, 2013, 2015, 2016, 2017, 2018, 2020, 2021, 2022),
  family = delta_gamma(),
  anisotropy = TRUE
)

# fit <- sdmTMB(
#   formula = catch_prop ~ 1,
#   data = dogfish2,
#   time = "year",
#   mesh = mesh,
#   spatial = "off",
#   spatiotemporal = "rw",
#   family = betabinomial(link = "logit"), #should this be cloglo?
#   weights = weights,
#   silent = TRUE,
#   share_range = FALSE,
#   extra_time = c(2006, 2007, 2009, 2010, 2012, 2013, 2015, 2016, 2017, 2018, 2020, 2021, 2022),
#   anisotropy = FALSE,
#   control = sdmTMBcontrol(newton_loops = 1L))

sanity(fit)
AIC(fit)

grid_dog <- gfplot::dogfish_grid$grid %>%
  mutate(UTM.lon = X / 1e3, UTM.lat = Y / 1e3)

#grid_dog <- replicate_df(grid_dog, "year", as.integer(seq(min(dogfish2$year), max(dogfish2$year), 1)))
grid_dog <- replicate_df(grid_dog, "year", unique(dogfish2$year))

pred <- predict(fit, grid_dog, return_tmb_object = TRUE, response = TRUE)
pred$weights <- 1
pred$family <- "betabinomial"
index <- get_index(pred, area = 1, bias_correct = TRUE)

ggplot(index, aes(year, (est), ymin = (lwr), ymax = (upr))) +
  geom_point() +
  geom_line(linewidth = 0.1) +
  geom_linerange()

write_csv(index, file = paste0("analysis/index-calibration_", survey, "_", species, ".csv"))



# # HBLL only
# hbll <- filter(dogfish, survey == "hbll")
# mesh <- sdmTMB::make_mesh(
#   hbll,
#   c("UTM.lon", "UTM.lat"),
#   n_knots = 100
# )
#
# fit_hbll <- sdmTMB(
#   catch_count ~ 0 + factor(year), # + log_botdepth,
#   mesh = mesh,
#   data = hbll,
#   offset = hbll$offset_rho,
#   time = "year",
#   family = nbinom2(),
#   anisotropy = TRUE
# )
#
# index_hbll <- local({
#   newdata <- replicate_df(grid_hbll, "year", unique(hbll$year))
#   pred <- predict(fit_hbll, newdata, return_tmb_object = TRUE)
#   get_index(pred, TRUE)
# })
# write_csv(index_hbll, file = "analysis/index-calibration/index/index_hbll.csv")
#
# # Dogfish only
# dog <- filter(dogfish, survey == "dog")
# mesh <- sdmTMB::make_mesh(
#   dog,
#   c("UTM.lon", "UTM.lat"),
#   n_knots = 20
# )
#
# fit_dog <- sdmTMB(
#   catch_count ~ 0 + factor(year), # + log_botdepth,
#   mesh = mesh,
#   data = dog,
#   offset = dog$offset_rho,
#   time = "year",
#   spatiotemporal = "iid",
#   family = nbinom2(),
#   anisotropy = TRUE
# )
#
# grid_dog <- gfplot::dogfish_grid$grid %>%
#   mutate(UTM.lon = X / 1e3, UTM.lat = Y / 1e3)
#
# index_dog <- local({
#   newdata <- replicate_df(grid_dog, "year", unique(dog$year))
#   pred <- predict(fit_dog, newdata, return_tmb_object = TRUE)
#   get_index(pred, TRUE)
# })
# write_csv(index_dog, file = "analysis/index-calibration/index/index_dog.csv")

# Compare index
index_compare <- rbind(
  read.csv(file = "analysis/index-calibration/index/index_dogfish_hbll_calibrate.csv") %>%
    mutate(Survey = "Calibrated HBLL + SoG dogfish"),
  read.csv(file = "analysis/index-calibration/index/index_dog.csv") %>%
    mutate(Survey = "SoG dogfish"),
  read.csv(file = "analysis/index-calibration/index/index_hbll.csv") %>%
    mutate(Survey = "HBLL")
)

year_dogfish <- index_compare %>%
  filter(Survey == "SoG dogfish") %>%
  pull(year)

g <- index_compare %>%
  mutate(dyear = year %in% year_dogfish) %>%
  ggplot(aes(year, est, ymin = lwr, ymax = upr, colour = dyear)) +
  geom_point() +
  geom_line(aes(group = Survey), linewidth = 0.1) +
  geom_linerange() +
  facet_wrap(vars(Survey), ncol = 1, scales = "free_y") +
  expand_limits(y = 0) +
  labs(x = "Year", y = "Index", colour = "Year with \nSoG dogfish survey?")
ggsave("analysis/index-calibration/index/compare_index.png", g, height = 6, width = 5)


# coef table
coef(m2)

# make a table of q between dog circle and dog j hook for each species
length <- data.frame("Length (cm)" = c("43-54", "54-64", "64-74", "74-84", "84-113"))
q <- data.frame("q ratio (HBLL/Dog" = c(exp(q1), exp(q2), exp(q3), exp(q4), exp(q5)))

table <- cbind(length, q)
