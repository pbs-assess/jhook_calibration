library(dplyr)
library(tidyr)
library(stringr)
library(kableExtra)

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
  #arrange(species_common_name) |>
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

rotated_species_cols <- sprintf("\\rotatebox{90}{\\textbf{%s}}", species_cols)

# Build column headers dynamically without hardcoding species names
header_cols <- c("Time set deployed", "Year", "Hook type", rotated_species_cols)

# Add \addlinespace after each set pair (every even row except the final row)
set_end_rows <- seq(2, nrow(count_df) - 1, by = 2)

count_df <- count_df |> mutate(hook_desc = str_to_title(hook_desc))

out_tbl <- count_df |>
  knitr::kable(
    format = "latex",
    col.names = header_cols,
    escape = FALSE,
    booktabs = TRUE,
    align = "c",
    caption = "Total catch in pieces by set and hook type of all species encountered on the J-hook and circle hook comparative set in 2023 and 2024.",
    label = "tab:species-catch"
  ) |>
  kableExtra::row_spec(0, bold = TRUE)

if (length(set_end_rows) > 0) {
  out_tbl <- kableExtra::row_spec(out_tbl, set_end_rows, extra_latex_after = "\\addlinespace")
}

out_tbl |>
  kableExtra::kable_styling(
    full_width = FALSE,
    latex_options = "scale_down"
  )
