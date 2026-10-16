# divide datasets by depth and length to apply calibration coefficients

#species = "yelloweye rockfish"
#species <- "north pacific spiny dogfish"
species <- "quillback rockfish" # very few catches on j hooks across any of the years

coeffs <- readRDS(paste0("output/calibration_coeff_model_", species, ".rds"))


d <- readRDS("data-raw/wrangled-hbll-dog-sets.rds") #|> filter(reason_desc != "BIOLOGICAL SAMPLING")
unique(d$survey_abbrev)
unique(d$activity_desc)
unique(d$hooksize_desc)
sort(unique(d$year))
## d <- d |> filter(!grepl("COMPARISON", activity_desc)) #I will lose 2004 if I do this


# define offsets for composite indexes for all surveys
id_remove <- d %>%
  filter(grepl("COMPARISON", activity_desc) & hooksize_desc == "12/0" & !year %in% c(2004, 2023)) |> # keep 200r and 2023 as they were almost full surveys
  pull(fishing_event_id)

id_remove2 <- d %>%
  filter(grepl("COMPARISON", activity_desc) & hooksize_desc == "13/0") |>
  pull(fishing_event_id) # remove HBLL comp work

d <- filter(d, !(survey_abbrev %in% c("HBLL INS S", "HBLL INS N")))

d2 <-
  d |>
  filter(!fishing_event_id %in% id_remove) %>%
  filter(!fishing_event_id %in% id_remove2) %>%
  mutate(survey_abbrev = ifelse(year == 2023 & time_deployed > as.POSIXct("2023-09-06 09:15:21") & hooksize_desc == "14/0" & activity_desc == "DOGFISH GEAR/TIMING   COMPARISON SURVEYS", "DOG",
    ifelse(year == 2023 & time_deployed > as.POSIXct("2023-09-06 09:15:21") & hooksize_desc == "12/0" & activity_desc == "DOGFISH GEAR/TIMING   COMPARISON SURVEYS", "j-hook",
      ifelse(year == 2023 & time_deployed > as.POSIXct("2023-09-06 09:15:21") & hooksize_desc == "13/0" & activity_desc == "DOGFISH GEAR/TIMING COMPARISON SURVEYS", "erase", # don't want this one
        ifelse(year == 2023 & time_deployed <= as.POSIXct("2023-09-06 09:15:21") & activity_desc == "DOGFISH GEAR/TIMING COMPARISON SURVEYS", "erase",
          ifelse(year == 2004 & hooksize_desc == "14/0" & activity_desc == "DOGFISH GEAR/TIMING COMPARISON SURVEYS", "DOG",
            ifelse(year == 2004 & hooksize_desc == "12/0" & activity_desc == "DOGFISH GEAR/TIMING COMPARISON SURVEYS", "j-hook",
              survey_abbrev
            )
          )
        )
      )
    )
  )) |>
  filter(survey_abbrev != "erase") %>%
  mutate(survey_abbrev = ifelse(survey_abbrev == "DOG" & year %in% c(1986, 1989), "j-hook", survey_abbrev))

d2 <- d2 |> filter(species_common_name == species)



# monte carlo calibration coeff selection  -------------------------

log_est <- rnorm(n = 1, mean = coeffs$estimate, sd = coeffs$std.error)

coeffs$estc <- (log_est) # generated rho values
coeffs$species_common_name <- species

d2 <- left_join(d2, coeffs, by = "species_common_name")

d2 <- d2 %>%
  mutate(
    offset_rho = offset_hksoak - ifelse(survey_abbrev %in% c("j-hook"), estc,
      ifelse(survey_abbrev %in% c("HBLL INS N", "HBLL INS S"), 0, 0)
    ),
    offset_rho_mean = offset_hksoak - ifelse(survey_abbrev %in% c("j-hook"), (estimate),
      ifelse(survey_abbrev %in% c("HBLL INS N", "HBLL INS S"), 0, 0)
    ),
    cpue_rho = catch_count / exp(offset_rho),
    cpue_rho_mean = catch_count / exp(offset_rho_mean)
  ) %>%
  arrange(year) %>%
  # mutate(survey = ifelse(survey_abbrev == "DOG", "dog", "hbll")) %>%
  select(!UTM.lon & !UTM.lat) %>%
  sdmTMB::add_utm_columns(ll_names = c("longitude", "latitude"), utm_crs = 32609, utm_names = c("UTM.lon", "UTM.lat"))


species

saveRDS(d2, paste0("output/data-index-generation-calibrated_", species,".rds"))


ggplot(d2, aes(year, catch_count)) +
  geom_jitter()
sort(unique(d2$year))
