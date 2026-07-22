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
samps <- readRDS("data-raw/jhook_samples_clean.rds")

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
  left_join(lengthsall)

#table of hook count, catches males and females, and total catches

lengths |>
  dplyr::select(species_common_name, hook_desc, mean_1,min_1 ,max_1, mean_2 ,min_2 ,max_2,  mean,   min,   max)  |>
  arrange(species_common_name, hook_desc ) |>
  knitr::kable(
    # format = "simple",
    #"html",
    format = "latex",
    col.names = c(
      "Species",  "Hook type", "\\ Mean", "Male \\ Min", "\\ Max", "\\Mean", "Feamle \\ Min", " \\ Max", "\\ Mean", "All \\ Min", "\\ Max"),
    booktabs = TRUE,
    #align = "llllll",
    align = "c",
    caption = "Summary (mean, minimum, and maximum) Total Length (mm) for Pacific Spiny Dogfish, Yelloweye Rockfish, and Quillback Rockfish captured by J-hook and circle hook gear on 2023 and 2024 comparative survey.",
    label = "model-configs"
  ) |>
  #kableExtra::column_spec(1, width = "6.5cm") |>
  #kableExtra::add_header_above(c(" " = 1, "Start" = c(5,6), "End" = c(7,8)))  |>
  #kableExtra::column_spec(2:7, width = "4cm") |>
  #kableExtra::column_spec(1:14, width = "4cm") |>
  kableExtra::row_spec(0, bold = TRUE)  |>  # header styling
  kableExtra::kable_styling(full_width = FALSE, stripe_color = "grey95")
