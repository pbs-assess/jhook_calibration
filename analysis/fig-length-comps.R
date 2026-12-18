library(tidyverse)

species <- c(
  "north pacific spiny dogfish",
  "quillback rockfish",
  "yelloweye rockfish"
)

species_labels <- c(
  "north pacific spiny dogfish" = "Pacific Spiny Dogfish",
  "quillback rockfish" = "Quillback Rockfish",
  "yelloweye rockfish" = "Yelloweye Rockfish"
)

sex_labels <- c(
  "1" = "Male",
  "2" = "Female"
)

hook_palette <- c(
  "J-hook" = "#FDE725FF",
  "Circle hook" = "#440154FF"
)

d <- readRDS("data-raw/comp_work_samples.rds")
unique(d$species_common_name)

id_keep <- d |>
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)

d_clean <- filter(d, fishing_event_id %in% id_keep) |>
  #arrange(year, fishing_event_id, survey_abbrev) |>
  filter(!year %in% c(1986, 1989, 2004))

unique(d_clean$year)
(unique(d_clean$fishing_event_id))

samps_clean <- d_clean |>
  mutate(
    species_key = str_to_lower(str_squish(species_common_name)),
    hook_label = if_else(hook_desc == "CIRCLE HOOK", "Circle hook", "J-hook"),
    sex_label = factor(sex, levels = c(1, 2))
  ) |>
  filter(
    species_key %in% species,
    !is.na(sex_label),
    !is.na(length)
  ) |>
  mutate(
    species_label = factor(
      species_key,
      levels = species,
      labels = species_labels[species]
    ),
    hook_label = factor(hook_label, levels = c("J-hook", "Circle hook"))
  )

make_species_plot <- function(df_sp, sp_title) {
  n_counts <- df_sp |>
    count(sex_label, hook_label)

  ggplot(
    df_sp,
    aes(x = hook_label, y = length, colour = hook_label, fill = hook_label)
  ) +
    geom_jitter(width = 0.55, height = 0, alpha = 0.35, size = 1.6) +
    geom_boxplot(width = 0.55, alpha = 0.45, colour = "black", outlier.shape = NA) +
    stat_summary(
      fun = mean,
      geom = "point",
      shape = 23,
      size = 2.4,
      fill = "white",
      colour = "black"
    ) +
    geom_text(
      data = n_counts,
      aes(x = hook_label, y = -Inf, label = paste0("n=", n)),
      vjust = -0.5,
      size = 5,
      colour = "grey20",
      inherit.aes = FALSE
    ) +
    facet_grid(
      cols = vars(sex_label),
      labeller = labeller(sex_label = sex_labels)
    ) +
    scale_colour_manual(values = hook_palette, guide = "none") +
    scale_fill_manual(values = hook_palette, guide = "none") +
    #scale_y_continuous(expand = expansion(mult = c(0, 1))) +
    scale_y_continuous(expand = (mult = c(0.25, 0.15))) +
    labs(
      title = sp_title,
      x = NULL,
      y = "Length (cm)"
    ) +
    theme_classic(base_size = 13) +
    theme(
      plot.title = element_text( size = 14, hjust = 0),
      plot.title.position = "plot",
      strip.background = element_rect(fill = "grey96", colour = NA),
      strip.text = element_text(size = 12),
      panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.4),
      axis.text = element_text(size = 11),
      axis.title = element_text(size = 12)
    )
}

sp_levels <- levels(samps_clean$species_label)
sp_titles <- paste0("(", letters[seq_along(sp_levels)], ") ", sp_levels)

species_plots <- map2(
  sp_levels,
  sp_titles,
  \(sp, sp_title) make_species_plot(filter(samps_clean, species_label == sp), sp_title)
)

fig2 <- cowplot::plot_grid(
  plotlist = species_plots,
  ncol = 1,
  align = "v",
  axis = "lr"
)

fig2

ggsave("figures/length_boxplot.png", fig2, width = 5, height = 9, dpi = 300)
