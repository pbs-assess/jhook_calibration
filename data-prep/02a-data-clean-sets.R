# library -----------------------------------------------------------------
library(sf)
library(ggplot2)
library(tidyverse)
library(sp)


# load data

sets <- readRDS("data-raw/sets_allinsidesurveys.rds")


# fix 2004 soak times  --------

# !!!!soak times are not in the this database but are in the 2005 tech report
# pulled the data from the tech report
# should get this fixed in GFBio

sets <- sets |> mutate(time = format(sets$time_retrieved, "%H:%M:%S"))
sets1 <- sets |>
  mutate(erase = ifelse(year == 2004 & survey_abbrev == "OTHER", "erase", "keep")) |>
  filter(erase == "keep") |>
  dplyr::select(-erase)

mock <- sets |>
  filter(year == 2004 & survey_abbrev == "OTHER") |>
  filter(species_common_name == "north pacific spiny dogfish") |>
  dplyr::select(-duration_min) |>
  arrange(time_retrieved) |>
  filter(hook_desc == "J-HOOK") |>
  dplyr::select(-species_common_name, -catch_count) |>
  distinct()

comp2004d <- sets |>
  filter(year == 2004 & survey_abbrev == "OTHER") |>
  filter(species_common_name == "north pacific spiny dogfish") |>
  dplyr::select(-duration_min) |>
  arrange(time_retrieved)

comp2004q <- sets |>
  filter(year == 2004 & survey_abbrev == "OTHER") |>
  filter(species_common_name == "quillback rockfish") |>
  dplyr::select(-duration_min) |>
  arrange(time_retrieved)

comp2004y <- sets |>
  filter(year == 2004 & survey_abbrev == "OTHER") |>
  filter(species_common_name == "yelloweye rockfish") |>
  dplyr::select(-duration_min) |>
  arrange(time_retrieved)

# comp2004d <- comp2004d |> dplyr::select(time_retrieved, grouping_desc, duration_min, latitude, longitude) |> distinct()
# comp2004d <- comp2004d |> dplyr::select(time_retrieved) |> mutate(time_retrieved = as.POSIXct(time_retrieved, format("%H:%M:%S"), tz = "UTC"))
# comp2004d <- comp2004d %>% arrange(time_retrieved)
# comp2004d <- comp2004 |> mutate(time = format(comp2004d$time_retrieved, "%H:%M:%S"))
time <- format(mock$time_retrieved, "%H:%M:%S")
location <- c("Hornby Island", "Hornby Island", "Hornby Island", "Hornby Island", "Sinclair Bank", "Sinclair Bank", "Sinclair Bank", "Sinclair Bank", "Epsom Point", "Epsom Point", "Epsom Point", "Halibut Bank", "Halibut Bank", "Halibut Bank", "Halibut Bank", "Porlier Pass", "Porlier Pass", "Porlier Pass", "Porlier Pass", "Active Pass", "Active Pass", "Active Pass", "Northumberland Channel")
depth <- c(1, 2, 3, 4, 4, 3, 2, 1, 4, 2, 1, 3, 3, 4, 2, 4, 3, 1, 2, 5, 4, 5, NA)
duration_min <- c(124, 144, 167, 121, 128, 178, 129, 130, 132, 179, 107, 126, 136, 132, 143, 139, 135, 131, 122, 128, 128, 96, 84)
# time = time

comp <- data.frame(location, depth, duration_min, time, fishing_event_id = mock$fishing_event_id)
depthd <- data.frame(depth = c(1, 2, 3, 4, 5), depthm = c("0 - 55 m", "56 - 110 m", "111 - 165 m", "166 - 220 m", "> 220 m"))
comp <- left_join(comp, depthd)
comp <- comp |> mutate(grouping_desc = paste0("SoG Dogfish Site ", location, ", Depth Stratum ", depth, ": ", depthm))
comp <- comp |> dplyr::select(grouping_desc, duration_min, time, fishing_event_id)
comp$duration_min


onedf <- bind_rows(comp2004d, comp2004q) |>
  bind_rows(comp2004y)

# join on fishing_event_id (the vectors above follow mock's time_retrieved
# order): the Northumberland Channel set (5490376) has an NA grouping_desc in
# GFBio, so joining on grouping_desc + time silently dropped its soak time
# (and so the set) from all later analyses
stopifnot(!anyDuplicated(comp$fishing_event_id))
onedf2 <- left_join(onedf, dplyr::select(comp, fishing_event_id, duration_min), by = "fishing_event_id")
stopifnot(!anyNA(onedf2$duration_min))
onedf2$duration_min

sets <- bind_rows(sets1, onedf2)

test <- filter(sets, year == 2004 & survey_abbrev == "OTHER")
unique(test$duration_min)
test <- filter(test, species_common_name == "yelloweye rockfish")

# QA/QC dates and depth--------------------------------
# create a consistent grouping depth id
# can use the depth_m column in the model however, may be useful to have a consistent grouping depth id if we change the grid prediction cells to shallow or deep

# check depths
unique(sets$grouping_desc) # NAs and a 'SOG Dogfish Site'
unique(sets$grouping_depth_id) # inconsistent

sets_nas <- sets |>
  filter(is.na(grouping_desc) == TRUE) |>
  mutate(grouping_desc = case_when(
    depth_m <= 55 & survey_abbrev %in% c("DOG", "OTHER") ~ "SoG Dogfish 0 - 55 m",
    depth_m > 55 & depth_m <= 110 & survey_abbrev %in% c("DOG", "OTHER") ~ "SoG Dogfish 56 - 110 m",
    depth_m > 110 & depth_m <= 165 & survey_abbrev %in% c("DOG", "OTHER") ~ "SoG Dogfish 111 - 165 m",
    depth_m > 166 & depth_m <= 220 & survey_abbrev %in% c("DOG", "OTHER") ~ "SoG Dogfish 166 - 220 m",
    depth_m > 220 & survey_abbrev %in% c("DOG", "OTHER") ~ "SoG Dogfish > 200 m",
    depth_m <= 70 & survey_abbrev == "HBLL INS N" ~ "HBLL IN North, 40 - 70 m",
    depth_m > 70 & survey_abbrev == "HBLL INS N" ~ "HBLL IN North, 71 - 100 m",
    depth_m <= 70 & survey_abbrev == "HBLL INS S" ~ "HBLL IN South, 40 - 70 m",
    depth_m > 70 & survey_abbrev == "HBLL INS S" ~ "HBLL IN South, 71 - 100 m"
  ))

sets <- bind_rows(sets_nas, filter(sets, is.na(grouping_desc) != TRUE))

unique(sets$grouping_depth_id) # inconsistent

sets <- sets |>
  mutate(grouping_depth_id = case_when(
    grouping_desc == "SoG Dogfish 0 - 55 m" ~ 1L,
    grouping_desc == "SoG Dogfish 56 - 110 m" ~ 2L,
    grouping_desc == "SoG Dogfish 111 - 165 m" ~ 3L,
    grouping_desc == "SoG Dogfish 166 - 220 m" ~ 4L,
    grouping_desc == "SoG Dogfish > 220 m" ~ 5L,
    grouping_desc == "HBLL IN North, 40 - 70 m" ~ 1,
    grouping_desc == "HBLL IN South, 40 - 70 m" ~ 1,
    grouping_desc == "HBLL IN North, 71 - 100 m" ~ 2,
    grouping_desc == "HBLL IN South, 71 - 100 m" ~ 2
  ))

# check
sets |>
  filter(grouping_desc == "SoG Dogfish Site") # none, fixed now
unique(sets$grouping_depth_id) # good

# still NAs - WHY
sets |>
  filter(is.na(grouping_desc) == TRUE) # all depths are in there

test <- filter(sets, year == 2004)
unique(test$activity_desc)

# QA/QC soak time  -----------------------------------------------------

sets$duration_min

sets <- sets |>
  mutate(
    retrieve = as.Date(time_begin_retrieval, format = "%Y-%m-%d h:m:s"),
    deployed = as.Date(time_deployed, format = "%Y-%m-%d h:m:s"),
    month = lubridate::month(retrieve),
    dmy = lubridate::ymd(retrieve),
    julian = lubridate::yday(retrieve),
    week = lubridate::week(retrieve)
  )

# some soaks are NA - fix this!
sets |>
  filter(is.na(duration_min) == TRUE) # 45

sets |>
  filter(is.na(duration_min) == TRUE) |>
  distinct(fishing_event_id, .keep_all = TRUE) |>
  tally() # 44 fishing events are missing soak times as the deployment time wasn't recorded

sets |>
  filter(is.na(duration_min)) |>
  filter(species_common_name == "north pacific spiny dogfish") |>
  distinct(fishing_event_id, .keep_all = TRUE) |>
  group_by(year) |>
  tally() # lots of 2005s missing too soak time should have been consistently 2 hours at this time, the time_end_deployment was not recorded in 2005

# 2005 was two hour soak so I am going to add that in (add in mins)
# other missing soak times with remain NA as I don't know what happened there
sets <- sets |>
  mutate(
    duration_min = case_when(
      year == 2005 & is.na(duration_min) ~ 120,
      TRUE ~ duration_min
    )
  )

sets |>
  filter(is.na(duration_min)) |>
  filter(species_common_name == "north pacific spiny dogfish") |>
  distinct(fishing_event_id, .keep_all = TRUE) |>
  group_by(year) |>
  tally()


# Add grouping code for survey ---------------------------------------------

# this is so I can look at trends through time, designed based, that don't include the comp work
comp_activity <- "DOGFISH GEAR/TIMING COMPARISON SURVEYS"

final <- sets |>
  mutate(
    survey_sep = case_when(
      # HBLL surveys
      survey_abbrev %in% c("HBLL INS S", "HBLL INS N") ~ survey_abbrev,

      # Historical dogfish surveys
      year %in% c(1986, 1989) ~ "dog-jhook",
      year %in% c(2005, 2008, 2011, 2014, 2019) &
        survey_abbrev == "DOG" ~ "dog",

      # 2004 comparative survey
      year == 2004 & survey_abbrev == "OTHER" &
        hooksize_desc == "12/0" ~ "dog-jhook",
      year == 2004 & survey_abbrev == "OTHER" &
        hooksize_desc == "14/0" ~ "dog comp",

      # 2023/2024 J-hook comparative survey
      year %in% c(2023, 2024) & activity_desc == comp_activity &
        hooksize_desc == "12/0" ~ "dog-jhook",

      year %in% c(2024) & activity_desc == comp_activity &
        hooksize_desc == "14/0" ~ "dog comp",

      # 2019, 2022, and 2023 comparative surveys
      year %in% c(2019, 2022, 2023) &
        activity_desc == comp_activity &
        (year != 2023 | month %in% 8:10) &
        hooksize_desc == "13/0" ~ "hbll comp",
      year %in% c(2019, 2022, 2023) &
        activity_desc == comp_activity &
        (year != 2023 | month %in% 8:10) &
        hooksize_desc == "14/0" ~ "dog comp",
      TRUE ~ NA_character_
    )
  )


# add season based on week of survey and definitions above


# spring <- seq(12, 25, 1)
# summer <- seq(26, 38, 1)
# winter <- c(seq(1, 11, 1), 52)
# fall <- seq(39, 51, 1)

final <- final |>
  mutate(season = ifelse(week %in% 12:25, "2",
                         ifelse(week %in% 26:38, "3",
                                ifelse(week %in% 39:51, "4", "1"))))

# Put the different surveys into a model and account for julian date after (the seasonal component of the comparison work)
final <- final |>
  mutate(survey_lumped = case_when(
    survey_sep %in% c("HBLL INS S", "HBLL INS N", "hbll", "hbll comp") ~ "hbll",
    survey_sep == "dog-jhook" ~ "dog-jhook",
    survey_sep %in% c("dog", "dog comp") ~ "dog"
  ))

#NOTE the deployed and retrieved times are in the tech report and could be added to GFbio
# they are 2 hours
final <- final |>
  mutate(duration_min2 = ifelse(year %in% c(2005) & survey_abbrev == "DOG", 120, duration_min))

test <- filter(final, year == 2004)
test$duration_min
test$lglsp_hook_count

x <- filter(final, is.na(duration_min2) == TRUE)

final <- final |> mutate(cpue = catch_count / (lglsp_hook_count * duration_min2))
# final <- filter(final, usability_code != 0) #you lose the jhook is you do this
final <- filter(final, lglsp_hook_count != 0)

final$offset_hksoak <- log(final$lglsp_hook_count * final$duration_min2) # nas created, thats ok
final$offset <- log(final$lglsp_hook_count)
final$log_botdepth <- log(final$depth_m)

saveRDS(final, "data-generated/dogfish_sets_cleaned_getall.rds")
