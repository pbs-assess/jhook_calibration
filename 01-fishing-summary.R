sets <- readRDS("data-raw/jhook_sets_clean.rds")
samps <- readRDS("data-raw/jhook_samples_clean.rds")

sets$activity_desc


glimpse(sets)
unique(sets$trip_id)
unique(sets$year)
unique(sets$fishing_event_id)

sets |> group_by(year) |>
  distinct(fishing_event_id) |>
  tally()

sets |> group_by(year) |>
  distinct(fishing_event_id, .keep_all = TRUE) |>
  dplyr::select(time_deployed)

sets |>
  group_by(year) |>
  #filter(hooksize_desc == "13/0") |>
  reframe(print(unique(grouping_desc)))

sets |> group_by(year) |>  #locations?
  distinct(fishing_event_id, .keep_all = TRUE) |>
  dplyr::select(grouping_depth_id)

sets |> group_by(year) |>  #locations?
  distinct(fishing_event_id, .keep_all = TRUE) |>
  dplyr::select(depth_m)


#locations weren't recorded for 2024. ask Jon to fix this
ggplot(sets, aes(longitude, latitude, colour = as.factor(year))) + geom_point()
