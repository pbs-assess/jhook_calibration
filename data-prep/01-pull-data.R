#pull data for j hook comp work

library(tidyverse)
library(sf)
library(ggplot2)
library(here)
library(sp)
#pak::pak('pbs-assess/gfdata')
library(gfdata)


# Note
# SURVEY_SERIES_ID == 48) #comp work 2004, 2019, 2022, 2023
# SURVEY_SERIES_ID == 93) #circle hook dog surveys 2005 onwards (2005, 2008, 2011, 2014, 2019)
# SURVEY_SERIES_ID == 76) #all jhook and circle hook dog surveys 1986 onwards does not include 2004 (1986, 1989, 2005, 2008, 2011, 2014, 2019)
# SURVEY_SERIES_ID == 92) #j hook dog surveys 1986, 1989 only

# yelloweye rockfish were not sampled in earlier years. 1986/1989 maybe not 2004?
# 2004 comparison work had two gear types per set
# 2019 comparison work dropped separate lines per gear type
# 2022 comparison work has two gear types per set
# 2023 comparison work has two gear types per set  and was completed during the HBLL and DOG survey


species <- c("north pacific spiny dogfish", "yelloweye rockfish", "quillback rockfish")

# pull inside sets data ------------------------------------------------

d <- get_all_survey_sets(ssid = c(48)) #76, 48, 39, 40
saveRDS(d, "data-raw/jhook_sets_allspecies.rds")
unique(d$species_common_name)

d <- get_all_survey_sets(species = species, ssid = c(48)) #76, 48, 39, 40 #just want j hook stuff
unique(d$survey_abbrev)
saveRDS(d, "data-raw/jhook_sets.rds")
dim(filter(d, fishing_event_id == 5883186)) #duplicate?? should be 2 not 4

d <- get_all_survey_samples(species = species, ssid = 48, include_event_info = TRUE)
unique(d$survey_abbrev)
saveRDS(d, "data-raw/jhook_samples.rds")

dsamps <- get_all_survey_samples(species = species, ssid = c(48, 92), include_event_info = TRUE)
saveRDS(dsamps, "data-raw/jhook_samples_alljhook.rds")

# d <- get_all_survey_samples(species = species, ssid = c(48, 76), include_event_info = TRUE) #do I need this?
# unique(d$survey_abbrev)
# saveRDS(d, "data-raw/jhook_samples.rds")

d <- get_all_survey_sets(species = species, ssid = c(76, 48, 39, 40))
saveRDS(d, "data-raw/jhook_sets_allinsidesurveys.rds")
