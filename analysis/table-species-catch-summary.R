d <- readRDS("data-raw/comp_work_sets_allspecies.rds")

glimpse(d)

id_keep <- d |>
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)

d_clean <- filter(d, fishing_event_id %in% id_keep) |>
  arrange(year, fishing_event_id, survey_abbrev) |>
  filter(!year %in% c(1986, 1989, 2004)) |>
  dplyr::select(time_deployed, year, hook_desc, species_common_name, catch_count) |>
  filter(catch_count > 0) |>
  mutate(
    catch_count = as.numeric(catch_count),
    species_common_name = str_to_title(species_common_name)
  )

species_cols <- d_clean |>
  distinct(species_common_name) |>
  arrange(species_common_name) |>
  pull(species_common_name)

count_wide <- d_clean |>
  pivot_wider(
    id_cols = c(time_deployed, year, hook_desc),
    names_from = species_common_name,
    values_from = catch_count,
    values_fn = sum,
    values_fill = NA_real_
  ) |>
  arrange(time_deployed, hook_desc)

# Convert NAs to blank spaces for display
count_df <- data.frame(count_wide, check.names = FALSE)
count_df[is.na(count_df)] <- " "

# Build column headers dynamically without hardcoding species names
header_cols <- c("Time set deployed", "Year", "Hook type", species_cols)

count_df |>
  knitr::kable(
    format = "latex",
    col.names = header_cols,
    booktabs = TRUE,
    align = "c",
    caption = "Total catch in pieces by set and hook type of all species encountered in the J-hook and circle hook comparative set in 2023 and 2024.",
    label = "model-configs"
  ) |>
  kableExtra::row_spec(0, bold = TRUE) |>
  kableExtra::kable_styling(full_width = FALSE)
