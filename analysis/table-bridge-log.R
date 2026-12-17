
sets <- readRDS( "data-raw/comp_work_sets.rds")

id_keep <- sets |>
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)

d <- filter(sets, fishing_event_id %in% id_keep) |>
  arrange(year, fishing_event_id, survey_abbrev) |>
  filter(!year %in% c(1986, 1989, 2004))

headers <- c(
  "Survey",
  "Date",
  "\\multicolumn{1}{p{1cm}}{\\centering Hook \\\\ size }",
  "\\multicolumn{1}{p{1cm}}{\\centering Soak \\\\ (min)}",
  "\\multicolumn{1}{p{1cm}}{\\centering Start \\\\ lat}",
  "\\multicolumn{1}{p{1cm}}{\\centering Start \\\\ lon}",
  "\\multicolumn{1}{p{1cm}}{\\centering End \\\\ lat}",
  "\\multicolumn{1}{p{1cm}}{\\centering End \\\\lon}",
  "\\multicolumn{1}{p{1cm}}{\\centering Depth \\\\ start (m) }",
  "\\multicolumn{1}{p{1cm}}{\\centering Depth \\\\ end (m) }",
  "\\multicolumn{1}{p{1cm}}{\\centering Depth \\\\ avg (m) }",
  "\\multicolumn{1}{p{1cm}}{\\centering Hook \\\\ count }"
)

d |>
  filter(year == 2023 ) |>
  mutate(survey_abbrev = "Dogfish") |>

  #filter(year == 2024) |>
  #mutate(survey_abbrev = "HBLL INS N") |>

  mutate(
    latitude = round(latitude, 2),
    latitude_end = round(latitude_end, 2),
    longitude_end = round(longitude_end, 1),
    longitude = round(longitude, 1)
  ) |>
  mutate(depth_avg = mean(depth_m)) |>
  mutate(usable = ifelse(usability_code == 1, "yes", "no")) |>
  select(
    survey_abbrev,
    time_deployed,
    hooksize_desc,
    duration_min,
    latitude,
    longitude,
    latitude_end,
    longitude_end,
    depth_begin,
    depth_end,
    depth_m,
    lglsp_hook_count
  ) |>

  distinct(.keep_all = TRUE) |>
  arrange(time_deployed) |>

  knitr::kable(
    # format = "simple",
    #"html",
    format = "latex",
    escape = FALSE,
    col.names = headers,
    booktabs = TRUE,
    #align = "llllll",
    align = "c",
    caption = "Bridge log data for each of the comparative sets.",
    label = "model-configs"
  ) |>
  kableExtra::row_spec(0, bold = TRUE) |>
  kableExtra::kable_styling(full_width = FALSE, stripe_color = "grey95")

