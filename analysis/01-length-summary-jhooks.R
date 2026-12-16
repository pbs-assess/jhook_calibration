# length data from earlier years?

samps <- readRDS("data-raw/samples_allinsidesurveys.rds")

id_keep <- samps |>
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)

samps <- filter(samps, fishing_event_id %in% id_keep) |>
  arrange(year, fishing_event_id, survey_abbrev)

sort(unique(samps$year))

d <- filter(samps, species_common_name == "yelloweye rockfish")
sort(unique(d$year)) # no length information for yelloweye from earlier surveys.
