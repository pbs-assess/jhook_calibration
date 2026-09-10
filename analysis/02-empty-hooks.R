

hookll <- gfdata::get_ll_sub_level_hook_data(species = "Yelloweye Rockfish", ssid = c(48, 92)) %>%
  dplyr::select(fishing_event_id, year, count_bait_only, count_empty_hooks, count_bent_broken, count_non_target_species, count_target_species) #this pulls in the information for each fishing event, not for each hook type on the fishing event...

#is 1986 and 1989 in this?
hookll <- gfdata::get_ll_hook_data(species = "Yelloweye Rockfish", ssid = c(48, 92, 76)) %>%
  dplyr::select(fishing_event_id, year, count_bait_only, count_empty_hooks, count_bent_broken, count_non_target_species, count_target_species) #this pulls in the information for each fishing event, not for each hook type on the fishing event...
sort(unique(hookll$year))


saveRDS(hookll, "data-raw/hookinfo.rds")

h <- readRDS("data-raw/hookinfo.rds")

sets <- readRDS("data-raw/jhook_sets_clean.rds")

id_keep <- sets |>
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)

h <- filter(h, fishing_event_id %in% id_keep) |>
  arrange(year, fishing_event_id, survey_abbrev)
unique(h$year) #only 2023 and 2024
sort(unique(h$fishing_event_id)) #only 2023 and 2024

sets <- filter(sets, fishing_event_id %in% id_keep) |>
  arrange(year, fishing_event_id, survey_abbrev) |>
  filter(year %in% c(2023, 2024))
unique(sets$year) #only 2023 and 2024
sort(unique(sets$fishing_event_id)) #only 2023 and 2024

setsh <- left_join(sets, h)

