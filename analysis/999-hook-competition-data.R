

# need to modify this so that it pulls in the hook competition information for each fishing event put also for each parent event id becasuye the comp sets are being summed regardless of hook type

#see here: https://github.com/pbs-assess/gfdata/blob/master/inst/sql/get-ll-hook-data.sql


hookll <- gfdata::get_ll_hook_data(species = "north pacific spiny dogfish", ssid = c(76, 48, 39, 40)) %>%
  dplyr::select(survey, fishing_event_id, year, count_bait_only, count_empty_hooks, count_bent_broken, count_non_target_species, count_target_species, hooksize_desc, hook_desc)

glimpse(hookll)
saveRDS(hookll, "data-raw/HBLL_OUT_hookinfo.rds")

hookll <- readRDS("data-raw/HBLL_OUT_hookinfo.rds")

glimpse(hookll)
