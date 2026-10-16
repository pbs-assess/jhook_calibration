
#species = "yelloweye rockfish"
species = "quillback rockfish"

d <-readRDS(paste0("output/data-index-generation-calibrated_", species, ".rds"))

unique(d$species_common_name)
range(d$cpue_rho, na.rm = TRUE)
range(d$cpue_rho_mean,  na.rm = TRUE)
range(d$offset_rho,  na.rm = TRUE)
range(d$offset_rho_mean,  na.rm = TRUE)

#### Calibrated SoG dogfish circle and jhook spatiotemporal model with comparative sets ----

ggplot(d, aes(longitude, latitude, fill = cpue_rho)) +
  geom_point(shape = 21) +
  facet_grid(vars(year)) +
  scale_fill_viridis_c(trans = "sqrt")

ggplot(d, aes(year, catch_count)) +
  geom_jitter(shape = 21) +
  scale_fill_viridis_c()

d <- d |> drop_na(offset_rho_mean) #2 observations

weights = exp(d$offset_rho_mean)

mesh <- sdmTMB::make_mesh(
  d,
  c("UTM.lon", "UTM.lat"),
  #n_knots = 15 #yelloweye
  n_knots = 10 #10 for quillback
)

fitbb <- sdmTMB(

  data = d,
  time = "year",
  mesh = mesh,

  spatiotemporal = "rw",

  catch_count ~ 1, # + log_botdepth,
  offset = d$offset_rho_mean, #quillback fits with this
  family = nbinom2(),
  anisotropy = TRUE,
  spatial = "on",

  #spatial = "on",
  #formula = cpue_rho_mean ~ 1,
  #family = betabinomial(),
  #weights = weights,
  #anisotropy = TRUE,

  silent = TRUE,
  extra_time = c(1987, 1988, 1990, 1991, 1992, 1993, 1994, 1995, 1996, 1997, 1998, 1999, 2000, 2001, 2002, 2003, 2006, 2007, 2009, 2010, 2012, 2013, 2015, 2016, 2017, 2018, 2020, 2021, 2022),
  control = sdmTMBcontrol(newton_loops = 1L))

sanity(fitbb)
AIC(fitbb)
tidy(fitbb, ran.pars = TRUE)

grid_dog <- gfplot::dogfish_grid$grid %>%
  mutate(UTM.lon = X / 1e3, UTM.lat = Y / 1e3)

grid_dog <- replicate_df(grid_dog, "year", unique(d$year))

pred <- predict(fitbb, grid_dog, return_tmb_object = TRUE)

index <- get_index(pred, bias_correct = TRUE)

ggplot(index, aes(year, (est), ymin = (lwr), ymax = (upr))) +
  geom_point() +
  geom_line(linewidth = 0.1) +
  geom_linerange()

saveRDS(index, file = paste0("data-generated/index-calibration_SoGDOG_mean_", species, ".rds"))

# iterate -----------------------------------------------------------------

rm(index)
index_all <- data.frame()
species
rm(i)

for (i in c(1:50)){
  set.seed(575+ i*7)
  source("analysis/04-composite-index-data-prep.R") #make sure right species is called, fixed this, each time I call this different values are pulled from the calibration coeff distribution
  print(range(d2$estc, na.rm = TRUE))
  print(range(d2$estimate, na.rm = TRUE))
  print(i)
  print(unique(d2$species_common_name))
  dogfish <- d2

  # calibrated hbll and dog j hook and circle --------------------------------------------------------------

  dogfish <- dogfish |> drop_na(offset_rho)
  weight <- exp(dogfish$offset_rho)
  dogfish <- dogfish |> drop_na(cpue_rho_mean)

  mesh <- sdmTMB::make_mesh(
    dogfish,
    c("UTM.lon", "UTM.lat"),
   # n_knots = 15 #yelloweye
    n_knots = 10 #quillback
  )

  compfit <- sdmTMB(

    data = dogfish,
    time = "year",
    mesh = mesh,

    spatiotemporal = "rw",

    catch_count ~ 1, # + log_botdepth,
    offset = dogfish$offset_rho, #quillback fits with this
    family = nbinom2(),
    anisotropy = TRUE,
    spatial = "on",

    silent = TRUE,
    extra_time = c(1987, 1988, 1990, 1991, 1992, 1993, 1994, 1995, 1996, 1997, 1998, 1999, 2000, 2001, 2002, 2003, 2006, 2007, 2009, 2010, 2012, 2013, 2015, 2016, 2017, 2018, 2020, 2021, 2022),
    control = sdmTMBcontrol(newton_loops = 1L)
  )

  sanity(compfit)
  tidy(compfit, ran.pars = TRUE)
  AIC(compfit)

  s <- sanity(compfit)

  grid_dog <- gfplot::dogfish_grid$grid %>%
    mutate(UTM.lon = X / 1e3, UTM.lat = Y / 1e3)

  grid_dog <- replicate_df(grid_dog, "year", unique(dogfish$year))

  if (s$gradients_ok) {
    message("Model gradients are OK — convergence likely achieved.")
  } else {
    warning("Gradients are not OK — check model diagnostics.")
  }

  if (s$gradients_ok) {
      newdata <- replicate_df(grid_dog, "year", unique(dogfish$year))
      pred <- predict(compfit, newdata, return_tmb_object = TRUE)
      index <- get_index(pred, bias_correct = TRUE)
      index$iter <- paste0("iter_", i)
      index_all <- bind_rows(index_all, index)
      saveRDS(index_all, file = paste0("data-generated/index_dogfish_calibrate_", species, ".rds"))
  } else {
    next
  }

  # ggplot(index, aes(year, est, ymin = lwr, ymax = upr)) +
  #   geom_point() +
  #   geom_line(linewidth = 0.1) +
  #   geom_linerange()

  rm(d2, dogfish, compfit, mesh, weight)
  gc()

}


