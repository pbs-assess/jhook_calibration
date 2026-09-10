
d <- readRDS("data-raw/jhook_sets_clean.rds")
glimpse(d)


d |>
  #filter(year == 2023 ) |>
  #mutate(survey_abbrev = "Dogfish") |>

  filter(year == 2024) |>
  mutate(survey_abbrev = "HBLL INS N") |>

  mutate(latitude = round(latitude, 2), latitude_end = round(latitude_end, 2), longitude_end = round(longitude_end,1), longitude = round(longitude, 1)) |>
  mutate(depth_avg = mean(depth_m)) |>
  mutate(usable = ifelse(usability_code == 1, "yes", "no")) |>
  select(survey_abbrev, time_deployed, hooksize_desc, duration_min, latitude, longitude, latitude_end, longitude_end, depth_begin, depth_end, depth_m, lglsp_hook_count) |>

  distinct(.keep_all = TRUE) |>
  arrange(time_deployed) |>

  knitr::kable(
    # format = "simple",
    #"html",
    format = "latex",
    col.names = c(
      "Survey name",  "Date", "Hook size", "Soak time (min)", "Latitude", "Longitude", "End Latitude", "End Longitude", "Start Depth (m)", "End Depth (m)", "mean Depth (m)", "Hooks fished"),
    booktabs = TRUE,
    #align = "llllll",
    align = "c",
    caption = "Bridge log data for each of the comparative sets.",
    label = "model-configs"
  ) |>
  #kableExtra::column_spec(1, width = "6.5cm") |>
  #kableExtra::add_header_above(c(" " = 1, "Start" = c(5,6), "End" = c(7,8)))  |>
  #kableExtra::column_spec(2:7, width = "4cm") |>
  #kableExtra::column_spec(1:14, width = "4cm") |>
  kableExtra::row_spec(0, bold = TRUE, color = "white", background = "grey")  |>  # header styling
  kableExtra::kable_styling(full_width = FALSE, stripe_color = "grey95")


