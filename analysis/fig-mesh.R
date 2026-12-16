# Supplementary figure: the SPDE mesh used by the composite index models
# (03/03a), with the set locations and the dogfish survey prediction grid.
# Reads the mesh and data from the saved Yelloweye fit; the Quillback mesh is
# built the same way from almost the same set locations.

library(dplyr)
library(ggplot2)
library(sf)
sf::sf_use_s2(FALSE)

fit <- readRDS("output/model-based-calibrationyelloweye rockfish.rds")
mesh <- fit$spde$mesh
d <- fit$data

# the data and mesh use (UTM.lon, UTM.lat) = (northing, easting) in km;
# plot easting on x
loc <- mesh$loc[, 1:2]
tv <- mesh$graph$tv
edges <- rbind(tv[, 1:2], tv[, 2:3], tv[, c(3, 1)])
edges <- unique(t(apply(edges, 1, sort)))
seg <- data.frame(
  x = loc[edges[, 1], 2], y = loc[edges[, 1], 1],
  xend = loc[edges[, 2], 2], yend = loc[edges[, 2], 1]
)

# prediction grid cell centroids (see 03/03a)
g_ring <- gfplot::dogfish_grid$grid
grid_cells <- g_ring |>
  mutate(cell = rep(seq_len(n() / 5), each = 5), vertex = rep(1:5, length.out = n())) |>
  filter(vertex < 5) |>
  group_by(cell) |>
  summarise(X = mean(X), Y = mean(Y), .groups = "drop") |>
  distinct(X, Y) |>
  mutate(easting = X / 1e3, northing = Y / 1e3)

sets <- d |>
  transmute(easting = UTM.lat, northing = UTM.lon,
    survey = recode(survey, hbll = "HBLL", dog = "Dogfish circle hook",
      `dog-jhook` = "Dogfish J-hook"))

utm_km <- "+proj=utm +zone=9 +datum=WGS84 +units=km +no_defs"
coast <- rnaturalearth::ne_countries(scale = "large", returnclass = "sf") |>
  st_crop(c(xmin = -128.5, ymin = 48, xmax = -122, ymax = 51.5)) |>
  st_transform(utm_km)

lims_x <- range(seg$x, seg$xend)
lims_y <- range(seg$y, seg$yend)

g <- ggplot() +
  geom_sf(data = coast, fill = "grey90", colour = "grey70", linewidth = 0.2) +
  geom_segment(data = seg, aes(x = x, y = y, xend = xend, yend = yend),
    linewidth = 0.1, colour = "grey45") +
  geom_tile(data = grid_cells, aes(easting, northing, fill = "Prediction grid"),
    width = 0.5, height = 0.5, alpha = 0.5) +
  scale_fill_manual(values = c(`Prediction grid` = "red")) +
  geom_point(data = sets, aes(easting, northing, colour = survey), size = 0.4) +
  scale_colour_manual(values = c(HBLL = "#2166AC", `Dogfish circle hook` = "#1B7837",
    `Dogfish J-hook` = "#E08214")) +
  coord_sf(crs = utm_km, xlim = lims_x, ylim = lims_y, expand = FALSE, datum = NA) +
  guides(colour = guide_legend(override.aes = list(size = 2), order = 1),
    fill = guide_legend(order = 2)) +
  labs(x = NULL, y = NULL, colour = NULL, fill = NULL) +
  theme_classic() +
  theme(legend.position = "inside", legend.position.inside = c(0.82, 0.86),
    legend.spacing.y = unit(0, "pt"), legend.margin = margin(2, 4, 2, 4),
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5))

# match the figure height to the map's aspect ratio
ggsave("figures/index-mesh.png", g, width = 6.5,
  height = 6.5 * diff(lims_y) / diff(lims_x) + 0.1, dpi = 300)
cat("mesh vertices:", mesh$n, "\n")
