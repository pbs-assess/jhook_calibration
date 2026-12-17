library(tidyverse)
library(sf)
library(ggplot2)
library(here)
library(sp)
#pak::pak('pbs-assess/gfdata')
library(gfdata)
library(dplyr)
library(tidyr)
sf::sf_use_s2(FALSE)

#sets <- readRDS("data-raw/jhook_sets_clean.rds")
#samps <- readRDS("data-raw/jhook_samples_clean.rds")

samps <- readRDS("data-raw/comp_work_samples.rds")

glimpse(samps)

id_keep <- samps |>
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)

samps <- filter(samps, fishing_event_id %in% id_keep) |>
  arrange(year, fishing_event_id, survey_abbrev) |>
  filter(!year %in% c(1986, 1989, 2004))

samps |>
  group_by(species_common_name, sex) |>
  reframe(sum = n())

samps |>
  group_by(species_common_name, hook_desc) |>
  reframe(sum = n())

lengthsall <- samps |>
  group_by(species_common_name, hook_desc) |>
  reframe(mean = mean(length), min = min(length), max = max(length))

lengthssex <- samps |>
  group_by(species_common_name, hook_desc, sex) |>
  reframe(min = min(length), max = max(length), mean = mean(length))

lengthssexm <- lengthssex  |>
  filter(sex == 1) |>
  pivot_wider(
    names_from = sex,
    values_from = c(mean, min, max)
  )

lengthssexf <- lengthssex  |>
  filter(sex == 2) |>
  pivot_wider(
    names_from = sex,
    values_from = c(mean, min, max)
  )

lengths <- left_join(lengthssexm, lengthssexf) |>
  left_join(lengthsall) |>
  mutate(hook_desc = str_to_title(hook_desc)) |>
  mutate(mean_1 = round(mean_1, 2), mean_2 = round(mean_2, 2), mean = round(mean_2, 2)) |>
  mutate(species_common_name = str_to_title(species_common_name)) |>
  mutate(species_common_name = ifelse(species_common_name == "North Pacific Spiny Dogfish", "Pacific Spiny Dogfish", species_common_name))



#table of hook count, catches males and females, and total catches

lengths |>
  dplyr::select(
    species_common_name, hook_desc,
    mean_1, min_1, max_1,
    mean_2, min_2, max_2,
    mean, min, max
  ) |>
  arrange(species_common_name, hook_desc) |>
  knitr::kable(
    format = "latex",
    col.names = c(
      "Species", "Hook type",
      "Mean", "Min", "Max",
      "Mean", "Min", "Max",
      "Mean", "Min", "Max"
    ),
    booktabs = TRUE,
    align = "c",
    caption = "Summary (mean, minimum, and maximum) length (cm) for Yelloweye Rockfish (fork length), Quillback Rockfish (fork length), and Pacific Spiny Dogfish (TL\\textsubscript{ext}), captured by J-hook and circle hook gear on 2023 and 2024 comparative survey.",
    label = "model-configs"
  ) |>
  kableExtra::add_header_above(
    c(" " = 2, "Male" = 3, "Female" = 3, "All" = 3),
    bold = TRUE
  ) |>
  kableExtra::row_spec(0, bold = TRUE) |>
  kableExtra::kable_styling(full_width = FALSE, stripe_color = "grey95")
