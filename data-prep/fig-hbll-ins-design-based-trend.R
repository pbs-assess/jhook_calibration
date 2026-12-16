d <- readRDS("data-raw/sets_allinsidesurveys.rds")

d <- d |> filter(survey_abbrev %in% c("HBLL INS S", "HBLL INS N"))

d <- d |> group_by(year, survey_abbrev, species_common_name) |>
  summarize(catch_count = sum(catch_count), hook = sum(lglsp_hook_count)) |>
  mutate(cpue = catch_count/hook)

d <- filter(d, species_common_name != "north pacific spiny dogfish")

d <- d |>
  mutate(across(where(is.numeric), ~replace_na(., 0)))

gg <- ggplot(d, aes(year, cpue, group = survey_abbrev, colour = survey_abbrev)) +
  geom_point() +
  geom_line(lwd = 2) +
  scale_colour_viridis_d() +
  facet_wrap(~species_common_name) +
  theme_classic()
gg
ggsave("figures/design-based-hbll-index.png", gg, width = 8, height = 4)
