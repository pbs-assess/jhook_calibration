library(tidyverse)

samps <- readRDS("data-raw/jhook_samples_clean.rds")

samps <- samps |> mutate(species_common_name = ifelse(species_common_name == "north pacific spiny dogfish", "dogfish",
                                ifelse(species_common_name == "quillback rockfish", "Quillback Rockfish",
                                       "Yelloweye Rockfish")))
samps <- samps |> mutate(hook_desc = ifelse(hook_desc == "CIRCLE HOOK", "circle hook", "J-hook"))
sort(unique(samps$year))

row_labels <- c(dogfish = "Pacific Spiny Dogfish", "Quillback Rockfish" = "Quillback Rockfish", "Yelloweye Rockfish" = "Yelloweye Rockfish")
col_labels <- c("1" = "male", "2" = "female")


fig2 <- samps |>
  group_by(year, hook_desc) |>
  filter(sex %in% c(1, 2)) |>
  ggplot() +
  facet_grid(cols = vars(sex),
             rows = vars(species_common_name),
             scales = "free",
             labeller = labeller(
               species_common_name = row_labels,
               sex    = col_labels
             )
  )+
  geom_jitter (aes(as.factor(hook_desc), length, group = as.factor(hook_desc), colour = as.factor(hook_desc)),  alpha = 0.5) +
  #geom_violin (aes(as.factor(hook_desc), length, group = as.factor(hook_desc),  fill = as.factor(hook_desc)), colour = "black", alpha = 0.5) +
  geom_boxplot (aes(as.factor(hook_desc), length, group = as.factor(hook_desc),  fill = as.factor(hook_desc)), colour = "black", alpha = 0.5) +
  theme_classic() +
  theme(axis.title.x = element_blank()) +
  scale_colour_manual(values = c("grey50", "black"), guide = NULL) +
  scale_fill_manual(values = c("grey50", "black" ), guide = NULL) +
  labs(fill = "Season") +
  theme(
    axis.text = element_text(size = 15 ),
    axis.title = element_text(size = 15),
    strip.text = element_text(size = 15)
  )

fig2


ggsave(paste0("figures/length_boxplot.png"), fig2, height = 8, width = 6, dpi = 200)


