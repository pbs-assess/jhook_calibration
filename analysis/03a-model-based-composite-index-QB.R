library(dplyr)
library(ggplot2)
library(tidyr)
library(sdmTMB)
library(stringr)


# offset with j hooks requires hooks and soak time as it was variable during the 2004 calibration, 3 hours for 1986 and 1989, and then 2 hours for the remainder
# data to include dogfish survey 2005,2008,2011,2014,2019
# dogfish j hook survey 1986, 1989
# dogfish jhook and circle hook comp 2004, 2023 (dog comp surveys with j and circle hooks),
# 2023 comp work (include both hooks),
# 2024 comp work (dont include survey timing during HBLL)

species <- "quillback rockfish" # very few catches on J-hooks in any year: be wary of results

dorig <- readRDS("data-raw/wrangled-hbll-dog-sets.rds") |> filter(species_common_name == species) |> distinct()
d <- dorig |> rename("UTM.lat" = UTM.lon, "UTM.lon" = UTM.lat)
range(d$UTM.lat)
range(d$UTM.lon)

d <- filter(d, !survey_abbrev %in% c("HBLL INS S", "HBLL INS N"))
unique(d$hooksize_desc)
d <- filter(d, hooksize_desc != "13/0")
# take HBLL rows from the renamed data so their coordinates match the dogfish
# rows and the prediction grid (previously taken from dorig, which put the HBLL
# sets in a separate region with x and y swapped)
hbll <- dorig |>
  rename("UTM.lat" = UTM.lon, "UTM.lon" = UTM.lat) |>
  filter(survey_abbrev %in% c("HBLL INS S", "HBLL INS N"))

jhook_id_keep <- d |>
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)

circle_id_keep <- d |>
  filter(hook_desc == "CIRCLE HOOK") |>
  pull(fishing_event_id)

a <- filter(d, fishing_event_id %in% jhook_id_keep)
b <- filter(d, fishing_event_id %in% circle_id_keep)
# paired comparative sets are in both a and b, so drop the duplicates
d <- bind_rows(a, b) |> distinct()
d <- bind_rows(d, hbll)
# d <- filter(d, year != 2024) #comp work during HBLL survey timing, if including this include julian date
unique(d$hooksize_desc)
sort(unique(d$year))

ggplot(d, aes(year, catch_count, colour = hooksize_desc)) +
  geom_jitter() +
  facet_wrap(~survey_sep)

d <- d |> mutate(survey = ifelse(hooksize_desc == "12/0", "dog-jhook",
  ifelse(hooksize_desc == "14/0", "dog",
         ifelse(hooksize_desc == "13/0", "hbll", NA))))

ggplot(d, aes(year, catch_count, colour = hooksize_desc)) +
  geom_jitter() +
  facet_wrap(~survey_sep)

ggplot(d, aes(year, catch_count, colour = hooksize_desc)) +
  geom_jitter() +
  facet_wrap(~survey)

ggplot(d, aes(year, julian, colour = hooksize_desc)) +
  geom_jitter() +
  facet_wrap(~survey)

d$location <- word(d$grouping_desc, 1, sep = "\\,") # note 2024 fishing doesn't have a location

d <- d |>
  arrange(year, fishing_event_id, survey_abbrev) |>
  drop_na(offset_hksoak) |>
  dplyr::select(survey, species_common_name, fishing_event_id, year, hooksize_desc, grouping_depth_id, catch_count, time_deployed, time_begin_retrieval, time_retrieved, lglsp_hook_count, latitude, longitude, depth_m, offset_hksoak, grouping_depth_id, grouping_desc, location, julian, UTM.lat, UTM.lon) |>
  mutate(month = lubridate::month(time_retrieved)) |>
  mutate(offset = offset_hksoak) # offset_hksoak is already log(hooks * soak)
d$log_soak <- d$offset_hksoak - log(d$lglsp_hook_count) # log(soak minutes)

d$survey_f <- as.factor(d$survey)
d <- d |> mutate(julian_c = julian - mean(julian))
d <- d |> drop_na(catch_count)
d <- within(d, survey_f <- relevel(survey_f, ref = "dog")) # set the baseline survey

# Era intercept: 1986 and 1989 were fished with J-hooks only, so the J-hook
# coefficient and the abundance level in those years are confounded. Without a
# free intercept for that era, the temporal smoother (which favours continuity
# across the 1989-2003 gap) feeds into the J-hook coefficient. With it, the
# J-hook coefficient is informed only by the paired comparative sets.
d$old_era <- as.integer(d$year < 1990) # 2003 HBLL sets are in the new era
stopifnot(all(d$survey[d$old_era == 1] == "dog-jhook"))

# Depth: most 1986/89 J-hook Quillback came from 0-55 m, a stratum the circle
# hook dogfish survey has not fished since 2005, and a 10 km mesh cannot
# separate depth strata within a site. Without a depth effect, the shallow
# 1986/89 catches read as higher abundance. Depth enters as an additive smooth
# of log depth (no depth x year interaction), so the depth used for prediction
# only rescales the index and does not change its trend.
stopifnot(!anyNA(d$depth_m), all(d$depth_m > 0))
d$log_depth <- log(d$depth_m)
d$depth_f <- cut(d$depth_m, c(0, 55, 110, 165, Inf),
  labels = c("0-55", "56-110", "111-165", ">165")) # >165 merged: ~3 fish below 165 m
ref_depth <- 80 # m; the depth stratum (56-110 m) the comparative sets fished

# Pair random intercept: each paired comparative set (J-hook and circle halves
# share a fishing_event_id) gets its own level; all unpaired sets share one.
# This makes the J-hook coefficient use the within-pair contrast. It mattered
# with a 10 km cutoff mesh, whose field was too smooth to resolve site-level
# density. With the finer mesh its SD is poorly estimated (0.66, 95% CI
# 0.15-2.89) and it raises AIC by 2.3, so it is now a sensitivity.
paired_ids <- d |> count(fishing_event_id) |> filter(n > 1) |> pull(fishing_event_id)
stopifnot(all(d$hooksize_desc[d$fishing_event_id %in% paired_ids] %in% c("12/0", "14/0")))
d$pair <- factor(ifelse(d$fishing_event_id %in% paired_ids, d$fishing_event_id, "unpaired"))

# gfplot::dogfish_grid$grid stores each 500 m cell as a closed 5-vertex polygon
# ring; predict at the cell centroids (mean of the 4 distinct corners)
g_ring <- gfplot::dogfish_grid$grid
stopifnot(
  "dogfish_grid is no longer 5-row polygon rings; use its points directly" =
    nrow(g_ring) %% 5 == 0 &&
      all(g_ring$X[seq(1, nrow(g_ring), 5)] == g_ring$X[seq(5, nrow(g_ring), 5)]) &&
      all(g_ring$Y[seq(1, nrow(g_ring), 5)] == g_ring$Y[seq(5, nrow(g_ring), 5)])
)
grid_cells <- g_ring |>
  mutate(cell = rep(seq_len(n() / 5), each = 5), vertex = rep(1:5, length.out = n())) |>
  filter(vertex < 5) |>
  group_by(cell) |>
  summarise(X = mean(X), Y = mean(Y), .groups = "drop") |>
  distinct(X, Y) |> # the gfplot grid repeats 37 cells
  mutate(UTM.lat = X / 1e3, UTM.lon = Y / 1e3)

# Prediction grid: 2 km blocks of the 500 m cells (far finer than the ~25-30 km
# spatial range), each weighted by its number of 500 m cells so the index stays
# a sum over cells. 542 blocks instead of 6,421 cells, which speeds bias correction.
grid_blocks <- grid_cells |>
  mutate(bx = floor(X / 2000), by = floor(Y / 2000)) |>
  group_by(bx, by) |>
  summarise(X = mean(X), Y = mean(Y), area = n(), .groups = "drop") |>
  mutate(UTM.lat = X / 1e3, UTM.lon = Y / 1e3)

# Mesh: fine (max edge 6 km, cutoff 3 km) within 5 km of any set or prediction
# grid cell, coarse (max edge 12 km) in data-free gaps and in a 30 km outer
# extension. The estimated range (~25-30 km) is stable at this resolution and
# finer; a 10 km cutoff mesh overestimated it (~45 km).
mesh_pts <- rbind(
  as.matrix(d[, c("UTM.lon", "UTM.lat")]),
  as.matrix(grid_cells[, c("UTM.lon", "UTM.lat")])
)
inner <- fmesher::fm_nonconvex_hull(mesh_pts, convex = 5, resolution = c(200, 200), format = "fm")
outer <- fmesher::fm_nonconvex_hull(mesh_pts, convex = 30, resolution = c(150, 150), format = "fm")
fm_mesh <- fmesher::fm_mesh_2d(loc = mesh_pts, boundary = list(inner, outer),
  max.edge = c(6, 12), cutoff = 3)
mesh <- sdmTMB::make_mesh(d, c("UTM.lon", "UTM.lat"), mesh = fm_mesh)
all_years <- seq(min(d$year), max(d$year))
missing_years <- setdiff(all_years, unique(d$year))

# Random walk year effect with a lognormal prior on its SD (mode at 0.3) to
# keep it off zero; IID spatiotemporal fields. collapse_spatial_variance drops
# a field whose SD goes to zero.
sdlog <- 0.5
sigma_V_prior <- lognormal_prior(log(0.3) + sdlog^2, sdlog)

fit_index <- function(family, depth = c("smooth", "factor", "none"),
                      temporal = c("rw_year", "rw_field"), pair_re = FALSE,
                      hooks_as_trials = FALSE) {
  depth <- match.arg(depth)
  temporal <- match.arg(temporal)
  rw_year <- temporal == "rw_year"
  rhs <- c("survey_f", "old_era", "poly(julian_c, 2)",
    switch(depth, smooth = "s(log_depth, k = 5)", factor = "depth_f", none = NULL),
    if (pair_re) "(1 | pair)")
  sdmTMB(
    reformulate(rhs, "catch_count"),
    data = d,
    mesh = mesh,
    # hooks as binomial trials (beta-binomial, cloglog link): soak time scales
    # the per-hook catch rate; otherwise log(hooks * soak) is the offset
    offset = if (hooks_as_trials) d$log_soak else d$offset,
    weights = if (hooks_as_trials) d$lglsp_hook_count,
    family = family,
    time = "year",
    spatial = "on",
    spatiotemporal = if (rw_year) "iid" else "rw",
    time_varying = if (rw_year) ~1,
    time_varying_type = "rw0",
    priors = if (rw_year) sdmTMBpriors(sigma_V = sigma_V_prior) else sdmTMBpriors(),
    extra_time = missing_years,
    control = sdmTMBcontrol(multiphase = FALSE, collapse_spatial_variance = TRUE)
  )
}

mnb1 <- fit_index(nbinom1())
mnb2 <- fit_index(nbinom2())
sanity(mnb1)
sanity(mnb2)
aic <- c(nbinom1 = AIC(mnb1), nbinom2 = AIC(mnb2))
aic
# NB1 is the main model: AIC and simulation residuals favour it over NB2, and
# it fits the 1986/89 (500-hook) sets better than a beta-binomial, whose
# dispersion grows with the number of hooks (analysis/04-family-diagnostics.R)
m <- mnb1
tidy(m, conf.int = TRUE)
tidy(m, "ran_pars", conf.int = TRUE)

# sensitivities
fam <- nbinom1()
sens <- list(
  # the J-hook coefficient rests on few positive J-hook sets, so it is
  # sensitive to how the family weights small vs large counts
  "NB2" = mnb2,
  # dispersion that grows with the number of hooks; gives a higher 1986/89
  # level, through the 500-hook sets of that era
  "Beta-binomial" = fit_index(betabinomial(link = "cloglog"), hooks_as_trials = TRUE),
  "Depth strata (factor)" = fit_index(fam, depth = "factor"),
  "No depth" = fit_index(fam, depth = "none"),
  "Pair random intercept" = fit_index(fam, pair_re = TRUE),
  "RW field" = fit_index(fam, temporal = "rw_field")
)
lapply(sens, sanity)

# model-implied calibration factor: rho = exp(-b_jhook)
implied_rho <- function(fit, label) {
  b <- tidy(fit, conf.int = TRUE) |> filter(term == "survey_fdog-jhook")
  tibble(species = species, model = label, sanity = sanity(fit, silent = TRUE)$all_ok,
    rho = exp(-b$estimate), lwr = exp(-b$conf.high), upr = exp(-b$conf.low))
}
rho_tab <- bind_rows(
  c(list(implied_rho(m, "Main: NB1, depth smooth")), purrr::imap(sens, implied_rho))
)
rho_tab

saveRDS(m, file = paste0("output/model-based-calibration", species, ".rds"))
saveRDS(list(aic = aic, rho = rho_tab), file = paste0("output/model-based-summary-", species, ".rds"))

grid_dog <- replicate_df(grid_blocks, "year", all_years)
grid_dog$julian_c <- 0
grid_dog$survey_f <- "dog"
grid_dog$old_era <- as.integer(grid_dog$year < 1990)
grid_dog$log_depth <- log(ref_depth)
grid_dog$depth_f <- factor("56-110", levels = levels(d$depth_f))

# 1990-2002 are on the new-era level and so are not interpretable: the step
# between eras is a free parameter. Flag them so they are not plotted.
flag_years <- function(index) {
  mutate(index, era = ifelse(year < 1990, "J-hook era", "circle-hook era"),
    show = year < 1990 | year >= 2003)
}
get_idx <- function(fit) {
  # cloglog models: sum the per-hook catch rate exp(eta), not the probability
  dl <- if (identical(family(fit)$link[1], "cloglog")) "log"
  get_index(fit, newdata = grid_dog, area = grid_dog$area, bias_correct = TRUE, derived_link = dl,
    predict_args = list(re_form_iid = NA)) |> flag_years()
}

index <- get_idx(m)
saveRDS(index, file = paste0("output/model-based-index-", species, ".rds"))

index_sens <- purrr::imap(sens, \(fit, label) mutate(get_idx(fit), model = label)) |> bind_rows()
saveRDS(index_sens, file = paste0("output/model-based-index-sensitivity-", species, ".rds"))
