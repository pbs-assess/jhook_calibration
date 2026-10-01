library("tidyverse")

d <- readRDS("data-raw/wrangled-hbll-dog-sets.rds") #|> filter(reason_desc != "BIOLOGICAL SAMPLING")
#d <- d |> filter(grepl("COMPARISON", activity_desc))
sort(unique(d$year))

d <- d |> mutate(survey_abbrev = ifelse(survey_abbrev %in% c("HBLL INS S", "HBLL INS N"), "HBLL INS N & S",
                                        ifelse(survey_abbrev == "DOG", "SoG dogfish J and circle hook",
                                               ifelse(survey_abbrev == "OTHER", "comparative surveys",
                                                      survey_abbrev))))

qb <- d |> filter(species_common_name == "quillback rockfish") |>
  filter(year %in% c(1986, 1989, 2004)) |>
  group_by(year) |>
  filter(catch_count != 0)

d |> filter(species_common_name == "quillback rockfish") |>
  filter(year %in% c(1986, 1989, 2004)) |>
  group_by(year) |>
  filter(catch_count != 0) |>
  tally()

d |> filter(species_common_name == "yelloweye rockfish") |>
  filter(year %in% c(1986, 1989, 2004)) |>
  group_by(year) |>
  filter(catch_count != 0) |>
  tally()

ye <- d |> filter(species_common_name == "yelloweye rockfish") |>
  filter(year %in% c(1986, 1989, 2004)) |>
  group_by(year) |>
  filter(catch_count != 0)

gg1 <-
  d |>
  filter(species_common_name == "yelloweye rockfish") |>
  ggplot(aes(year, (catch_count), group = survey_abbrev, colour = survey_abbrev)) +
  geom_jitter() +
  facet_wrap(~survey_abbrev, scale = "free") +
  scale_colour_viridis_d() +
  theme_classic() +
  ylab("Catch count (Yelloweye Rockfish)") +
  theme(legend.position = "none") +
  theme(
    axis.text = element_text(size = 10 ),
    axis.title = element_text(size = 10),
    strip.text = element_text(size = 10)
  )
gg1

gg2 <-
  d |>
  filter(species_common_name == "quillback rockfish") |>
  ggplot(aes(year, (catch_count), group = survey_abbrev, colour = survey_abbrev)) +
  geom_jitter() +
  facet_wrap(~survey_abbrev, scale = "free") +
  scale_colour_viridis_d() +
  theme_classic() +
  ylab("Catch count (Quillback Rockfish)") +
  theme(
    axis.text = element_text(size = 10 ),
    axis.title = element_text(size = 10),
    strip.text = element_text(size = 10)
  ) +
  theme(legend.position = "none")
gg2

gg3 <-
  d |>
  filter(species_common_name == "north pacific spiny dogfish") |>
  ggplot(aes(year, (catch_count), group = survey_abbrev, colour = survey_abbrev)) +
  geom_jitter() +
  facet_wrap(~survey_abbrev, scale = "free") +
  scale_colour_viridis_d() +
  theme_classic() +
  ylab("Catch count (Dogfish)") +
  theme(legend.position = "none") +
  theme(
    axis.text = element_text(size = 10 ),
    axis.title = element_text(size = 10),
    strip.text = element_text(size = 10)
  )
gg3

cv <- cowplot::plot_grid(
  gg1, gg2,
  ncol = 1,
  nrow = 2,
  #labels = c("(a) Yelloweye Rockfish", "(b) Quillback Rockfish"),
  #align = "hv",
  rel_heights = c(1,1),
  rel_widths = rep(1,1)
)

cv2 <- cowplot::plot_grid(
  cv, gg3,
  ncol = 1,
  nrow = 2,
  #labels = c("(a) Yelloweye Rockfish", "(b) Quillback Rockfish"),
  #align = "hv",
  rel_heights = c(2,1),
  rel_widths = rep(1,1)
)

cv2
ggsave("figures/raw_data.jpg", cv2, width = 7, height =9)
#ggsave("figures/model-index-rockfish.jpg", cv, width = 7, height =3)
