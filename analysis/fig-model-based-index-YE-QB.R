indexye <- readRDS(file = paste0("output/model-based-index-yelloweye rockfish.rds"))
indexqb <- readRDS(file = paste0("output/model-based-index-quillback rockfish.rds"))

ye <- indexye %>%
  ggplot(aes(year, est, ymin = lwr, ymax = upr)) +
  geom_ribbon(aes(year, est, ymin = lwr, ymax = upr ), fill = "grey90", colour  = NA) +
  geom_line(colour = "grey70", linewidth = 1) +
  geom_point( colour = "grey70", size = 2) +
  #geom_linerange() +
  #facet_wrap(vars(Survey), ncol = 1, scales = "free_y") +
  expand_limits(y = 0) +
  guides(fill = "none", colour = "none") +
  #scale_colour_viridis_d() +
  #scale_fill_viridis_d() +
  labs(x = "Year", y = "Relative abundance") +
  theme_classic()
ye

qb <-
  indexqb %>%
  ggplot(aes(year, est, ymin = lwr, ymax = upr)) +
  geom_ribbon(aes(year, est, ymin = lwr, ymax = upr ), fill = "grey90", colour  = NA) +
  geom_line(colour = "grey70", linewidth = 1) +
  geom_point( colour = "grey70", size = 2) +
  #geom_linerange() +
  #facet_wrap(vars(Survey), ncol = 1, scales = "free_y") +
  expand_limits(y = 0) +
  guides(fill = "none", colour = "none") +
  #scale_colour_viridis_d() +
  #scale_fill_viridis_d() +
  labs(x = "Year", y = "Relative abundance") +
  theme_classic()
qb

cv <- cowplot::plot_grid(
  ye, qb,
  ncol = 2,
  nrow = 1,
  labels = c("(a) Yelloweye Rockfish", "(b) Quillback Rockfish"),
  #align = "hv",
  rel_heights = c(1,1),
  rel_widths = rep(1,1)
)

cv
ggsave("figures/model-index-rockfish-hbllincluded.jpg", cv, width = 7, height =3)


