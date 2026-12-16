library(tidyverse)
library(lubridate)

sets <- readRDS("data-raw/sets_allinsidesurveys.rds")

# correct 2004 soak time from the 2005 technical report -------------------

duration_2004 <- c(
  124, 144, 167, 121,
  128, 178, 129, 130,
  132, 179, 107,
  126, 136, 132, 143,
  139, 135, 131, 122,
  128, 128, 96, 84
)

# Identify unique 2004 comparative fishing events
comp_2004 <- sets |>
  filter(
    year == 2004,
    survey_abbrev == "OTHER",
    species_common_name == "north pacific spiny dogfish",
    hook_desc == "J-HOOK"
  ) |>
  distinct(fishing_event_id, time_retrieved) |>
  arrange(time_retrieved)

# Ensure the number of fishing events matches the corrected durations
stopifnot(nrow(comp_2004) == length(duration_2004))

# Create lookup table
comp_2004 <- comp_2004 |>
  mutate(duration_2004 = duration_2004) |>
  select(fishing_event_id, duration_2004)

# Ensure fishing event IDs are unique
stopifnot(!anyDuplicated(comp_2004$fishing_event_id))

# Join corrected durations to original dataset
sets <- sets |>
  left_join(
    comp_2004,
    by = "fishing_event_id"
  ) |>
  mutate(
    duration_min2 = coalesce(duration_2004, duration_min)
  ) |>
  select(-duration_2004)



# depth - do I need this? -------------------------------------------------

sets <- sets |>
  mutate(
    grouping_depth_id = case_when(

      # SoG Dogfish surveys
      survey_abbrev %in% c("DOG", "OTHER") &
        depth_m <= 55 ~ 1L,

      survey_abbrev %in% c("DOG", "OTHER") &
        depth_m <= 110 ~ 2L,

      survey_abbrev %in% c("DOG", "OTHER") &
        depth_m <= 165 ~ 3L,

      survey_abbrev %in% c("DOG", "OTHER") &
        depth_m <= 220 ~ 4L,

      survey_abbrev %in% c("DOG", "OTHER") &
        depth_m > 220 ~ 5L,

      # HBLL surveys
      survey_abbrev %in% c("HBLL INS N", "HBLL INS S") &
        depth_m <= 70 ~ 1L,

      survey_abbrev %in% c("HBLL INS N", "HBLL INS S") &
        depth_m > 70 ~ 2L,

      TRUE ~ NA_integer_
    )
  )


# missing soak times ------------------------------------------------------


sets <- sets |>
  mutate(

    # Dates
    retrieve = as.Date(time_begin_retrieval),
    deployed = as.Date(time_deployed),

    # Temporal variables
    month = month(retrieve),
    day = day(retrieve),
    dmy = retrieve,
    julian = yday(retrieve),
    week = week(retrieve),

    # Replace missing 2005 DOG soak times with 120 minutes, drop these as I don't know what happened here
    # duration_min2 = case_when(
    #   year == 2005 &
    #     survey_abbrev == "DOG" &
    #     is.na(duration_min2) ~ 120,

    #  TRUE ~ duration_min2
    # )
  )



# classify survey types ---------------------------------------------------


final <- sets |>
  mutate(

    # Identify comparative fishing activity
    comparison = activity_desc ==
      "DOGFISH GEAR/TIMING COMPARISON SURVEYS",

    # Separate survey classifications
    survey_sep = case_when(

      # HBLL surveys
      survey_abbrev == "HBLL INS S" ~ "HBLL INS S",
      survey_abbrev == "HBLL INS N" ~ "HBLL INS N",

      # Historical dogfish J-hook surveys
      year %in% c(1986, 1989) ~ "dog-jhook",

      # Dedicated dogfish surveys
      year %in% c(2005, 2008, 2011, 2014, 2019) &
        survey_abbrev == "DOG" ~ "dog",

      # 2004 comparative survey
      year == 2004 &
        survey_abbrev == "OTHER" &
        hooksize_desc == "14/0" ~ "dog comp",

      year == 2004 &
        survey_abbrev == "OTHER" &
        hooksize_desc == "12/0" ~ "dog-jhook",

      # 2019, 2022 and 2023 comparative surveys
      year %in% c(2019, 2022, 2023) &
        comparison &
        hooksize_desc == "13/0" ~ "hbll comp",

      year %in% c(2019, 2022, 2023) &
        comparison &
        hooksize_desc == "14/0" ~ "dog comp",

      # 2023 J-hook comparison
      year == 2023 &
        comparison &
        hooksize_desc == "12/0" ~ "dog-jhook",

      TRUE ~ NA_character_
    ),

    # Combine surveys for abundance modelling
    survey_lumped = case_when(

      survey_sep %in% c(
        "HBLL INS S",
        "HBLL INS N",
        "hbll comp"
      ) ~ "hbll",

      survey_sep == "dog-jhook" ~ "dog-jhook",

      survey_sep %in% c(
        "dog",
        "dog comp"
      ) ~ "dog",

      TRUE ~ NA_character_
    )

  ) |>
  select(-comparison)


# classify seasons --------------------------------------------------------

final <- final |>
  mutate(
    season = case_when(
      is.na(week) ~ NA_character_,
      week %in% 12:25 ~ "2",
      week %in% 26:38 ~ "3",
      week %in% 39:51 ~ "4",
      TRUE ~ "1"
    )
  )



# calculate CPUE and model offsets ----------------------------------------

final <- final |>
  filter(
    !is.na(usability_code),
    usability_code != 0,
    !is.na(lglsp_hook_count),
    lglsp_hook_count > 0
  ) |>
  mutate(

    # Catch per hook-minute
    cpue = if_else(
      !is.na(duration_min2) & duration_min2 > 0,
      catch_count / (lglsp_hook_count * duration_min2),
      NA_real_
    ),

    # Offset for hook count
    offset = log(lglsp_hook_count),

    # Offset for hook count multiplied by soak time
    offset_hksoak = if_else(
      !is.na(duration_min2) & duration_min2 > 0,
      log(lglsp_hook_count * duration_min2),
      NA_real_
    ),

    # Log bottom depth
    log_botdepth = if_else(
      !is.na(depth_m) & depth_m > 0,
      log(depth_m),
      NA_real_
    )
  )



# QA/QC -------------------------------------------------------------------

# Number of observations by year and survey
final |>
  count(year, survey_sep, survey_lumped) |>
  print(n = Inf)

# Missing soak times by year and survey
final |>
  filter(is.na(duration_min2)) |>
  distinct(fishing_event_id, .keep_all = TRUE) |>
  count(year, survey_abbrev) |>
  print(n = Inf)

# Missing depth classifications
final |>
  filter(is.na(grouping_depth_id)) |>
  count(year, survey_abbrev) |>
  print(n = Inf)

# Check 2004 corrected soak times
final |>
  filter(
    year == 2004,
    survey_abbrev == "OTHER"
  ) |>
  distinct(
    fishing_event_id,
    duration_min2
  ) |>
  arrange(fishing_event_id) |>
  print(n = Inf)

# Number of observations by year, survey and species
final |>
  count(year, survey_lumped, species_common_name) |>
  print(n = Inf)

# Check non-positive soak times
final |>
  filter(!is.na(duration_min2), duration_min2 <= 0) |>
  count(year, survey_abbrev) |>
  print(n = Inf)

# Check missing survey classifications
final |>
  filter(is.na(survey_sep)) |>
  count(year, survey_abbrev, activity_desc, hooksize_desc) |>
  print(n = Inf)


#save
dir.create(
  "data-generated",
  showWarnings = FALSE,
  recursive = TRUE
)

saveRDS(
  final,
  "data-generated/dogfish_sets_cleaned_getall.rds"
)
