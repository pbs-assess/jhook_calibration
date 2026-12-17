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
sets <- readRDS( "data-raw/comp_work_sets.rds")

id_keep <- sets |>
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)

sets <- filter(sets, fishing_event_id %in% id_keep) |>
  arrange(year, fishing_event_id, survey_abbrev) |>
  filter(!year %in% c(1986, 1989, 2004))

samps <- filter(samps, fishing_event_id %in% id_keep) |>
  arrange(year, fishing_event_id, survey_abbrev) |>
  filter(!year %in% c(1986, 1989, 2004))

glimpse(sets)
unique(sets$year)

sets |>
  filter(species_common_name == "quillback rockfish") |>
  group_by(hook_desc) |>
  reframe(sum = sum(lglsp_hook_count))

sets |>
  filter(species_common_name == "quillback rockfish") |>
  group_by(year,hook_desc) |>
  reframe(sum = sum(lglsp_hook_count))

sets |>
  group_by(species_common_name, hook_desc) |>
  reframe(sum = sum(catch_count))

sets |>
  group_by(species_common_name) |>
  reframe(sum = sum(catch_count))

samps |>
  group_by(species_common_name, sex) |>
  reframe(sum = n())

samps |>
  group_by(species_common_name, hook_desc) |>
  reframe(sum = n())


#table of hook count, catches males and females, and total catches

hooks <- sets |>
  filter(species_common_name == "quillback rockfish") |>
  group_by(hook_desc, year, species_common_name) |>
  reframe(hook_count = sum(lglsp_hook_count)) |>
  dplyr::select(-species_common_name) |>
  mutate(Survey = ifelse(year == 2023, "Dogfish", "HBLL INS N"))

catch <- samps  |>
  group_by(hook_desc, year, species_common_name) |>
  reframe(catch_count = n())

sex_catch <- samps  |>
  group_by(hook_desc, year, species_common_name, sex) |>
  reframe(catch_count_sex = n())

final_samps <- hooks |>
  left_join(catch) |>
  left_join(sex_catch) |>
  mutate(cpue_sex = catch_count_sex / hook_count ) |>
  mutate(cpue = catch_count / hook_count) |>
  rename(Year = year) |>
  ungroup()


count <- final_samps  |>
  dplyr::select(-cpue_sex) |>
  pivot_wider(
    names_from = sex,
    values_from = catch_count_sex
  )

cpue <- final_samps %>%
  dplyr::select(-catch_count_sex) |>
  pivot_wider(
    names_from = sex,
    values_from = cpue_sex
  ) |>
  rename(malecpue = `1`, femalecpue = `2`)

sum_sex <- left_join(count, cpue)

sum_sex <- sum_sex |>
  mutate(Count_cpue = paste0(catch_count, " (", round(cpue,2), ")"),
         Male_cpue = paste0(`1`, " (", round(malecpue,2), ")"),
         Female_cpue = paste0(`2`, " (", round(femalecpue,2), ")"))

sum_sex |>
  dplyr::select(Year, Survey, hook_desc, species_common_name, Count_cpue, Male_cpue, Female_cpue)  |>
  arrange(Year, species_common_name ) |>
  knitr::kable(
    # format = "simple",
    #"html",
    format = "latex",
    col.names = c(
      "Year",  "Survey", "Hook type", "Species", "Count (CPUE)", "Male (CPUE)", "Female (CPUE)"),
    booktabs = TRUE,
    #align = "llllll",
    align = "c",
    caption = "Comparison of catches and CPUE per gear type on paired comparative sets across years (SoG dogfish 2023 and HBLL INS N 2024). Counts are the number of sampled individuals, which can be lower than the total catch (Table \ref{tab:species-catch}). NAs denote sets with no catches of that species.",
    label = "model-configs"
  ) |>
  #kableExtra::column_spec(1, width = "6.5cm") |>
  #kableExtra::add_header_above(c(" " = 1, "Start" = c(5,6), "End" = c(7,8)))  |>
  #kableExtra::column_spec(2:7, width = "4cm") |>
  #kableExtra::column_spec(1:14, width = "4cm") |>
  kableExtra::row_spec(0, bold = TRUE)  |>  # header styling
  kableExtra::kable_styling(full_width = FALSE, stripe_color = "grey95")


