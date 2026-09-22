
# is 1986 and 1989 in this?
# I don't think 1986, 1989, or 2004 collected data on the baited and empty hooks. I looked through GFbio
# this query also does not return the comparative work skates, just the set counts.
# this pulls in the information for each fishing event, not for each hook type on the fishing event...
hookll <- gfdata::get_ll_hook_data(species = "Yelloweye Rockfish", ssid = c(48, 92)) %>%
  dplyr::select(fishing_event_id, year, count_bait_only, count_empty_hooks, count_bent_broken, count_non_target_species, count_target_species)

#not data for the early years
hookll <- gfdata::get_ll_hook_data(species = "pacific spiny dogfish", ssid = c(48, 92, 76, 93)) %>%
  dplyr::select(fishing_event_id, year, count_bait_only, count_empty_hooks, count_bent_broken, count_non_target_species, count_target_species)


sets <- readRDS("data-generated/dogfish_sets_cleaned_getall.rds")
#sets2 <- sets |>
#  dplyr::select(fishing_event_id, hooksize_desc, hook_desc, year, survey_abbrev, count_all_animals, count_all_species, count_bait_only, count_not_fishing, count_bent_broken)
sets2 <- sets |>
  dplyr::select(fishing_event_id, hooksize_desc, hook_desc, year, survey_id, survey_abbrev, count_all_animals, count_empty_hooks, count_all_species, count_bait_only, count_not_fishing, count_bent_broken, lglsp_hook_count, hook_desc) |>
  distinct(.keep_all = TRUE)


# COUNT DATA IS IN THE SETS DATASETS
d <- filter(sets2, year %in% c(2023, 2024) & survey_abbrev == "OTHER")

id_keep <- d |>
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)

d <- filter(d, fishing_event_id %in% id_keep)

gg <- ggplot(d, aes(hook_desc, count_empty_hooks)) +
  geom_violin(
    alpha = 0.45,
    draw_quantiles = c(0.25, 0.5, 0.75),
    trim = FALSE
  ) +
  geom_jitter() +
  theme_classic() +
  ylab("Number of hooks returned with no bait") +
  xlab("Gear type")
gg
ggsave(paste0("figures/hooks_returned_no_bait.png"), gg, height = 4, width = 4, dpi = 200)

# ggplot(d, aes(hook_desc, count_not_fishing)) + geom_boxplot() + geom_jitter() + theme_classic()
# ggplot(d, aes(hook_desc, count_bait_only)) + geom_violin() + geom_jitter()

dd <- d |>
  group_by(hook_desc, year) |>
  reframe(
    prop_empty = mean(count_not_fishing / sum(count_bait_only + count_not_fishing)),
    prop_bait = mean(count_bait_only / (count_bait_only + count_not_fishing))
  )

dd2 <- d |>
  group_by(hook_desc, year) |>
  reframe(
    prop_empty = (count_not_fishing / sum(count_bait_only + count_not_fishing)),
    prop_bait = (count_bait_only / (count_bait_only + count_not_fishing))
  )

dd3 <- d |>
  group_by(hook_desc, year) |>
  reframe(
    mean_empty = mean(count_not_fishing),
    mean_bait = mean(count_bait_only)
  )

# sub level hook from gfdata, needed to group by parent_event_id
# works but still not 1986, 1989, or 2004
ll_mod <- run_sql("GFBioSQL", "SELECT
    FE.FE_MAJOR_LEVEL_ID,
    FE.FE_SUB_LEVEL_ID,
    FE.FE_PARENT_EVENT_ID,
    FE.FISHING_EVENT_ID,
    T.TRIP_ID,
      Nsp count_species,
      Nb count_bait_only,
      Ne count_empty_hooks,
      Nbr count_bent_broken
   FROM SURVEY S
      INNER JOIN TRIP_SURVEY TS ON
      S.SURVEY_ID = TS.SURVEY_ID
      INNER JOIN TRIP T ON
      TS.TRIP_ID = T.TRIP_ID
      INNER JOIN FISHING_EVENT FE ON
      T.TRIP_ID = FE.TRIP_ID
      INNER JOIN (
            SELECT TRIP_ID,
               VESSEL_ID,
               FE_MAJOR_LEVEL_ID,
               FE_SUB_LEVEL_ID,
               SUM(Nsp) AS Nsp,
               SUM(Ne) AS Ne,
               SUM(Nb) AS Nb,
               SUM(Nbr) AS Nbr
            FROM (
               SELECT T.TRIP_ID,
                  T.VESSEL_ID,
                  FE.FE_MAJOR_LEVEL_ID,
                  FE.FE_SUB_LEVEL_ID,
                  FE.FISHING_EVENT_ID,
                  FE.FE_PARENT_EVENT_ID,
                  SUM(CASE WHEN SPECIES_CODE IS NOT NULL THEN 1 ELSE 0 END) AS Nsp, -- all species recorded
                  SUM(CASE HOOK_YIELD_CODE WHEN 1 THEN 1 ELSE 0 END) AS Ne,
                  SUM(CASE HOOK_YIELD_CODE WHEN 2 THEN 1 WHEN 6 THEN 1 ELSE 0 END) AS Nb, -- bait only and bait skin
                  SUM(CASE WHEN HOOK_CONDITION_CODE IN (1,2,3,7) THEN 1 ELSE 0 END) AS Nbr
                  FROM SURVEY S
                  INNER JOIN TRIP_SURVEY TS ON
                  S.SURVEY_ID = TS.SURVEY_ID
                  INNER JOIN TRIP T ON
                  TS.TRIP_ID = T.TRIP_ID
                  INNER JOIN FISHING_EVENT FE ON
                  T.TRIP_ID = FE.TRIP_ID
                  LEFT JOIN FISHING_EVENT_CATCH FEC ON
                  FE.FISHING_EVENT_ID = FEC.FISHING_EVENT_ID
                  LEFT JOIN CATCH C ON
                  FEC.CATCH_ID = C.CATCH_ID
                  LEFT JOIN HOOK_SPECS HS ON
                  FE.FISHING_EVENT_ID = HS.FISHING_EVENT_ID
                  LEFT JOIN LONGLINE_SPECS LS
                  ON FE.FISHING_EVENT_ID = LS.FISHING_EVENT_ID
               WHERE FE_PARENT_EVENT_ID IS NOT NULL AND
                  FE_MINOR_LEVEL_ID IS NOT NULL AND
                  S.SURVEY_SERIES_ID IN (48, 76, 92, 93)
               GROUP BY T.TRIP_ID, T.VESSEL_ID, FE.FE_MAJOR_LEVEL_ID, FE.FISHING_EVENT_ID, FE.FE_SUB_LEVEL_ID, FE.FE_PARENT_EVENT_ID) T
            GROUP BY TRIP_ID, VESSEL_ID, FE_MAJOR_LEVEL_ID, FE_SUB_LEVEL_ID, FE_PARENT_EVENT_ID) C ON
      T.TRIP_ID = C.TRIP_ID AND T.VESSEL_ID = C.VESSEL_ID AND FE.FE_MAJOR_LEVEL_ID = C.FE_MAJOR_LEVEL_ID
      AND FE.FE_SUB_LEVEL_ID = C.FE_SUB_LEVEL_ID
   WHERE FE_MINOR_LEVEL_ID IS NULL AND
              S.SURVEY_SERIES_ID IN (48, 76, 92, 93)")

test <- filter(ll_mod, FE_PARENT_EVENT_ID %in% id_keep)

gg <- ggplot(test, aes(as.factor(FE_SUB_LEVEL_ID), count_empty_hooks)) +
  geom_violin(
    alpha = 0.45,
    draw_quantiles = c(0.25, 0.5, 0.75),
    trim = FALSE
  ) +
  geom_jitter() +
  theme_classic() +
  ylab("Number of hooks returned with no bait") +
  xlab("Gear type")
ggsave(paste0("figures/hooks_returned_no_bait.png"), gg, height = 4, width = 4, dpi = 200)

saveRDS(hookll, "data-raw/hookinfo.rds")

h <- readRDS("data-raw/hookinfo.rds")

sets <- readRDS("data-raw/jhook_sets_clean.rds")

id_keep <- sets |>
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)

h <- filter(h, fishing_event_id %in% id_keep) |>
  arrange(year, fishing_event_id, survey_abbrev)
unique(h$year) # only 2023 and 2024
sort(unique(h$fishing_event_id)) # only 2023 and 2024

sets <- filter(sets, fishing_event_id %in% id_keep) |>
  arrange(year, fishing_event_id, survey_abbrev) |>
  filter(year %in% c(2023, 2024))
unique(sets$year) # only 2023 and 2024
sort(unique(sets$fishing_event_id)) # only 2023 and 2024

setsh <- left_join(sets, h)
