library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(scales)

d <- readRDS("data-raw/sets_allinsidesurveys.rds") |>
  filter(survey_abbrev %in% c("HBLL INS S", "HBLL INS N")) |>
  group_by(year, survey_abbrev, species_common_name) |>
  summarise(
    catch_count = sum(catch_count, na.rm = TRUE),
    hook = sum(lglsp_hook_count, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    cpue = if_else(hook > 0, catch_count / hook, 0),
    species_label = str_to_title(species_common_name)
  )

# dog <- readRDS("data-raw/sets_allinsidesurveys.rds") |>
#   filter(survey_abbrev %in% c("DOG")) |>
#   group_by(year, survey_abbrev, species_common_name) |>
#   summarise(
#     catch_count = sum(catch_count, na.rm = TRUE),
#     hook = sum(lglsp_hook_count, na.rm = TRUE),
#     .groups = "drop"
#   ) |>
#   mutate(
#     cpue = if_else(hook > 0, catch_count / hook, 0),
#     species_label = str_to_title(species_common_name)
#   ) #this is chaotic and nuanced


survey_palette <- c(
  "HBLL INS S" = "#0072B2",
  "HBLL INS N" = "#D55E00"
)

gg <- ggplot (data = d,
              aes(
                year,
                cpue,
                colour = survey_abbrev,
                group = survey_abbrev
              )) +
  geom_line(linewidth = 1.1, alpha = 0.9) +
  geom_point(size = 2.2, alpha = 0.95) +
  facet_wrap(~species_label, scales = "free_y", ncol = 4) +
  scale_colour_manual(
    values = survey_palette,
    name = "Survey"
  ) +
  scale_x_continuous(breaks = scales::pretty_breaks(n = 4)) +
  scale_y_continuous(labels = label_number(accuracy = 0.01),
                     #expand = expansion(mult = c(0, 0.12),
                                        limits = c(0, NA)) +
  labs(
    x = "Year",
    y = "CPUE (catch / hook)"
  ) +
  theme_classic(base_size = 15) +
  theme(
    strip.background = element_rect(fill = "white", colour = NA),
    strip.text = element_text(face = "bold", size = 9.5, hjust = 0),
    panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.4),
    legend.position = "bottom",
    legend.justification = "left",
    panel.spacing = unit(0.9, "lines"),
    axis.text.x = element_text(angle = 35, hjust = 1)
  )

gg

ggsave(
  "figures/design-based-hbll-index.png",
  gg,
  width = 9,
  height = 4,
  dpi = 300
)
