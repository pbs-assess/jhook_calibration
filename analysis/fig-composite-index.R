library(dplyr)
library(ggplot2)

indexye <- readRDS(file = "output/model-based-index-yelloweye rockfish.rds")
indexqb <- readRDS(file = "output/model-based-index-quillback rockfish.rds")

# The J-hook era (1986-1989) has its own intercept, so the step between eras is
# a free parameter and 1990-2002 are not interpretable: plot the two eras as
# separate pieces and drop 1990-2002. Only 1986 and 1989 were surveyed in the
# J-hook era, so show those as points with intervals rather than a line.
plot_index <- function(index) {
  index <- filter(index, show)
  old <- filter(index, era == "J-hook era", year %in% c(1986, 1989))
  new <- filter(index, era == "circle-hook era")
  ggplot(mapping = aes(year, est, ymin = lwr, ymax = upr)) +
    geom_ribbon(data = new, fill = "grey90", colour = NA) +
    geom_line(data = new, colour = "grey50", linewidth = 0.8) +
    geom_pointrange(data = old, colour = "grey30", size = 0.3) +
    expand_limits(y = 0) +
    labs(x = "Year", y = "Relative abundance") +
    theme_classic() +
    theme(plot.title = element_text(size = 11, face = "bold"))
}

ye <- plot_index(indexye) + ggtitle("(a) Yelloweye Rockfish")
qb <- plot_index(indexqb) + ggtitle("(b) Quillback Rockfish")

cv <- cowplot::plot_grid(ye, qb, ncol = 2, nrow = 1)

cv
ggsave("figures/model-index-rockfish-hbllincluded.jpg", cv, width = 7, height = 3)
