# Observation-family diagnostics for the composite index models (03 and 03a).
#
# Fits the main index model for each species with several observation
# families, uncensored and censored for hook competition, and compares them
# with simulation-based (DHARMa-style) residuals:
#   - QQ (uniformity) of PIT residuals,
#   - proportion zero and dispersion overall,
#   - proportion zero and variance within bins of the fitted mean,
#   - residual quantiles against the fitted mean,
#   - the same checks by survey and era.
#
# Families follow the sdmTMB hook-competition article:
#   NB1, NB2, Poisson-lognormal (Poisson + observation-level random intercept),
#   beta-binomial (cloglog, hooks as trials), binomial-lognormal (cloglog, hooks
#   as trials, observation-level random intercept), and censored versions of
#   each.
#
# Usage: Rscript analysis/04-family-diagnostics.R [yelloweye|quillback]
# Fits are cached in output/family-fits/; delete them to refit.

library(dplyr)
library(tidyr)
library(ggplot2)
library(sdmTMB)
library(stringr)

args <- commandArgs(trailingOnly = TRUE)
sp_short <- if (length(args)) args[[1]] else "yelloweye"
species <- switch(sp_short,
  yelloweye = "yelloweye rockfish",
  quillback = "quillback rockfish",
  stop("species must be yelloweye or quillback")
)
nsim <- 300
# optional second argument: comma-separated family ids to run (default: all)
fam_ids <- if (length(args) > 1) strsplit(args[[2]], ",")[[1]] else NULL
dir.create("output/family-fits", showWarnings = FALSE, recursive = TRUE)
dir.create("output/family-diagnostics", showWarnings = FALSE)

# Data: mirrors the data prep in 03/03a ---------------------------------------

dorig <- readRDS("data-raw/wrangled-hbll-dog-sets.rds") |>
  filter(species_common_name == species) |>
  distinct() |>
  rename("UTM.lat" = UTM.lon, "UTM.lon" = UTM.lat)
d <- filter(dorig, !survey_abbrev %in% c("HBLL INS S", "HBLL INS N"), hooksize_desc != "13/0")
hbll <- filter(dorig, survey_abbrev %in% c("HBLL INS S", "HBLL INS N"))
a <- filter(d, fishing_event_id %in% d$fishing_event_id[d$hook_desc == "J-HOOK"])
b <- filter(d, fishing_event_id %in% d$fishing_event_id[d$hook_desc == "CIRCLE HOOK"])
d <- bind_rows(bind_rows(a, b) |> distinct(), hbll)
d <- d |>
  mutate(survey = case_when(
    hooksize_desc == "12/0" ~ "dog-jhook",
    hooksize_desc == "14/0" ~ "dog",
    hooksize_desc == "13/0" ~ "hbll"
  )) |>
  arrange(year, fishing_event_id, survey_abbrev) |>
  drop_na(offset_hksoak) |>
  drop_na(catch_count) |>
  mutate(
    survey_f = relevel(factor(survey), ref = "dog"),
    julian_c = julian - mean(julian),
    old_era = as.integer(year < 1990),
    log_depth = log(depth_m),
    soak = exp(offset_hksoak) / lglsp_hook_count, # minutes
    log_soak = log(soak),
    log_hooks = log(lglsp_hook_count) - log(225), # 0 at the HBLL hook count
    prop_removed = 1 - count_bait_only / lglsp_hook_count,
    catch_prop = catch_count / lglsp_hook_count,
    obs_id = factor(seq_len(n()))
  )
paired_ids <- d |> count(fishing_event_id) |> filter(n > 1) |> pull(fishing_event_id)
d$pair <- factor(ifelse(d$fishing_event_id %in% paired_ids, d$fishing_event_id, "unpaired"))
stopifnot(all(d$catch_count <= d$lglsp_hook_count))
stopifnot(all(d$survey[d$old_era == 1] == "dog-jhook"))
d$era_group <- case_when(
  d$old_era == 1 ~ "1986/89 J-hook",
  d$survey == "hbll" ~ "HBLL",
  d$survey == "dog-jhook" ~ "Paired J-hook",
  d$fishing_event_id %in% paired_ids ~ "Paired circle",
  TRUE ~ "Dogfish circle"
)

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

# same mesh as 03/03a: fine within 5 km of the data and grid, coarse elsewhere
mesh_pts <- rbind(
  as.matrix(d[, c("UTM.lon", "UTM.lat")]),
  as.matrix(grid_cells[, c("UTM.lon", "UTM.lat")])
)
inner <- fmesher::fm_nonconvex_hull(mesh_pts, convex = 5, resolution = c(200, 200), format = "fm")
outer <- fmesher::fm_nonconvex_hull(mesh_pts, convex = 30, resolution = c(150, 150), format = "fm")
fm_mesh <- fmesher::fm_mesh_2d(loc = mesh_pts, boundary = list(inner, outer),
  max.edge = c(6, 12), cutoff = 3)
mesh <- make_mesh(d, c("UTM.lon", "UTM.lat"), mesh = fm_mesh)
all_years <- seq(min(d$year), max(d$year))
missing_years <- setdiff(all_years, unique(d$year))

# Breakdown point for hook competition ----------------------------------------
# Following Watson et al. (2023) and the sdmTMB article: fit a GAM of catch
# against proportion of baits removed (HBLL sets, same gear throughout) and take
# the peak of the smoother as p*. Bait counts are missing for 1986/89, 2004 and
# the 2005-2014 dogfish surveys, so those sets can't be censored.

dh <- filter(d, survey == "hbll", !is.na(prop_removed)) |>
  mutate(fyear = factor(paste(survey_abbrev, year)))
fit_gam <- mgcv::gam(
  catch_count ~ s(prop_removed) + fyear + offset(log(lglsp_hook_count)),
  family = mgcv::nb(), data = dh
)
nd_peak <- data.frame(prop_removed = seq(0.5, 1, by = 0.005), fyear = dh$fyear[1], lglsp_hook_count = 1)
Xg <- predict(fit_gam, newdata = nd_peak, type = "lpmatrix")
set.seed(1)
bdraw <- mgcv::rmvn(1000, coef(fit_gam), vcov(fit_gam))
peak <- nd_peak$prop_removed[apply(Xg %*% t(bdraw), 2, which.max)]
pstar_q <- quantile(peak, c(0.025, 0.5, 0.975))
pstar <- unname(pstar_q[2])
cat("p* (median and 95% interval of GAM peak):", round(pstar_q, 3), "\n")

nd_plot <- data.frame(prop_removed = seq(min(dh$prop_removed), 1, length.out = 200),
  fyear = dh$fyear[1], lglsp_hook_count = 1)
pp <- predict(fit_gam, newdata = nd_plot, se.fit = TRUE)
g_gam <- mutate(nd_plot, est = pp$fit, se = pp$se.fit) |>
  ggplot(aes(prop_removed, exp(est - max(est)))) +
  geom_ribbon(aes(ymin = exp(est - 2 * se - max(est)), ymax = exp(est + 2 * se - max(est))), alpha = 0.3) +
  geom_line() +
  geom_vline(xintercept = pstar, lty = 2) +
  geom_rug(data = dh, aes(x = prop_removed), inherit.aes = FALSE, alpha = 0.2) +
  labs(x = "Proportion of baits removed (HBLL sets)", y = "Relative mean catch",
    title = paste0(species, ": p* = ", round(pstar, 2)))

d$censored <- !is.na(d$prop_removed) & d$prop_removed >= pstar
upr <- ifelse(d$censored, Inf, d$catch_count)
cens_tab <- d |>
  group_by(era_group) |>
  summarise(n = n(), has_bait = sum(!is.na(prop_removed)),
    censored_zero = sum(censored & catch_count == 0), censored = sum(censored),
    .groups = "drop")
print(cens_tab)

# Models -----------------------------------------------------------------------

sdlog <- 0.5
sigma_V_prior <- lognormal_prior(log(0.3) + sdlog^2, sdlog)

base_rhs <- if (sp_short == "yelloweye") {
  c("survey_f", "old_era", "poly(julian_c, 2)")
} else {
  c("survey_f", "old_era", "poly(julian_c, 2)", "s(log_depth, k = 5)")
}

fams <- tibble::tribble(
  ~id, ~label, ~censored, ~binom, ~obs_re,
  "nb1", "NB1", FALSE, FALSE, FALSE,
  "nb1h", "NB1, dispersion ~ log(hooks)", FALSE, FALSE, FALSE,
  "nb2", "NB2", FALSE, FALSE, FALSE,
  "pln", "Poisson-lognormal", FALSE, FALSE, TRUE,
  "bb", "Beta-binomial", FALSE, TRUE, FALSE,
  "bln", "Binomial-lognormal", FALSE, TRUE, TRUE,
  "cnb1", "Censored NB1", TRUE, FALSE, FALSE,
  "cnb2", "Censored NB2", TRUE, FALSE, FALSE,
  "cpln", "Censored Poisson-lognormal", TRUE, FALSE, TRUE,
  "cbb", "Censored beta-binomial", TRUE, TRUE, FALSE,
  "cbln", "Censored binomial-lognormal", TRUE, TRUE, TRUE
)
if (!is.null(fam_ids)) fams <- filter(fams, id %in% fam_ids)
make_family <- function(id) {
  switch(id,
    nb1 = nbinom1(), nb1h = nbinom1(), nb2 = nbinom2(), pln = poisson(),
    bb = betabinomial(link = "cloglog"), bln = binomial(link = "cloglog"),
    cnb1 = censored_nbinom1(), cnb2 = censored_nbinom2(), cpln = censored_poisson(),
    cbb = censored_betabinomial(link = "cloglog"), cbln = censored_binomial(link = "cloglog")
  )
}

fit_family <- function(i) {
  f <- fams[i, ]
  path <- sprintf("output/family-fits/%s-%s.rds", sp_short, f$id)
  if (file.exists(path)) return(readRDS(path))
  rhs <- c(base_rhs, if (f$obs_re) "(1 | obs_id)")
  args <- list(
    formula = reformulate(rhs, "catch_count"),
    data = d,
    mesh = mesh,
    family = make_family(f$id),
    time = "year",
    spatial = "on",
    spatiotemporal = "iid",
    time_varying = ~1,
    time_varying_type = "rw0",
    priors = sdmTMBpriors(sigma_V = sigma_V_prior),
    extra_time = missing_years,
    control = sdmTMBcontrol(multiphase = FALSE, collapse_spatial_variance = TRUE)
  )
  if (f$id == "bln") {
    # binomial() takes a proportion with weights as the number of trials;
    # censored_binomial() and betabinomial() take counts
    args$formula <- reformulate(rhs, "catch_prop")
  }
  if (f$binom) {
    # per-hook catch rate lambda = exp(eta) with cloglog: p = 1 - exp(-lambda),
    # with soak time scaling lambda
    args$weights <- d$lglsp_hook_count
    args$offset <- d$log_soak
  } else {
    args$offset <- d$offset_hksoak
  }
  if (f$censored) args$censored_upper <- upr
  # beta-binomial overdispersion grows with the number of hooks; this NB1
  # variant estimates how NB1 dispersion scales with hooks (0 = constant NB1)
  if (f$id == "nb1h") args$dispformula <- ~ log_hooks
  t0 <- Sys.time()
  fit <- tryCatch(do.call(sdmTMB, args), error = function(e) e)
  if (inherits(fit, "error")) {
    message(f$label, " failed: ", conditionMessage(fit))
    return(NULL)
  }
  cat(f$label, "fit in", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
  saveRDS(fit, path)
  fit
}

fits <- lapply(seq_len(nrow(fams)), fit_family)
names(fits) <- fams$id
ok <- !vapply(fits, is.null, logical(1))

# Fit summary: convergence, AIC, implied rho ----------------------------------

fit_summary <- purrr::map_dfr(fams$id[ok], function(id) {
  fit <- fits[[id]]
  s <- sanity(fit, silent = TRUE)
  b <- tidy(fit, conf.int = TRUE) |> filter(term == "survey_fdog-jhook")
  tibble(id = id, sanity = s$all_ok, AIC = AIC(fit),
    rho = exp(-b$estimate), rho_lwr = exp(-b$conf.high), rho_upr = exp(-b$conf.low))
}) |> left_join(fams, by = "id")
# AIC is comparable within the uncensored set and within the censored set (same
# censoring intervals), not across them
fit_summary <- fit_summary |>
  group_by(censored) |>
  mutate(dAIC = AIC - min(AIC)) |>
  ungroup()

# Index ratios -----------------------------------------------------------------

grid_dog <- grid_blocks |>
  replicate_df("year", all_years) |>
  mutate(julian_c = 0, survey_f = "dog", old_era = as.integer(year < 1990),
    log_depth = log(80), pair = "unpaired", obs_id = "1", log_hooks = 0)

index_ratios <- purrr::map_dfr(fams$id[ok], function(id) {
  fit <- fits[[id]]
  f <- fams[fams$id == id, ]
  idx <- tryCatch(
    get_index(fit, newdata = grid_dog, area = grid_dog$area, bias_correct = TRUE,
      derived_link = if (f$binom) "log",
      predict_args = list(re_form_iid = NA)),
    error = function(e) {
      message("index failed for ", id, ": ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(idx)) return(NULL)
  ref <- idx$est[idx$year == 2023]
  idx |>
    filter(year %in% c(1986, 1989, 2003, 2023)) |>
    transmute(id = id, year, ratio_to_2023 = est / ref)
}) |>
  pivot_wider(names_from = year, values_from = ratio_to_2023, names_prefix = "r")

# Simulation residuals ---------------------------------------------------------
# All random effects (fields, year effects, pair intercepts) are held at one
# draw from their approximate posterior, as in simulate(type = "mle-mvn").
# The observation-level intercepts of the Poisson- and binomial-lognormal
# families are instead drawn new in each simulation from N(0, sd), so they
# count as part of the observation distribution, like the NB and beta-binomial
# dispersion, and all families are compared on the same footing.
# simulate_re = "group_re" can't do this: it would also redraw the pair
# intercepts, and all unpaired sets share one pair level.
#
# Residuals are PIT values: for each set, the share of simulated counts below
# the observed count and at or below the upper bound (the observed count, or
# Inf for a censored set), with a uniform draw between them. For uncensored
# sets this is DHARMa's randomised residual; for censored sets it is uniform
# over the censoring interval. Proportion-zero and variance checks compare raw
# counts, which a censored set doesn't have, so for the censored families they
# use only uncensored sets. The "uncensored sets" subset is reported for all
# families so the families can be compared on the same sets.

# uses sdmTMB internals, checked against sdmTMB 1.2.0.9028
simulate_obs_marginal <- function(fit, nsim) {
  sdmTMB:::reinitialize(fit)
  td <- fit$tmb_data
  td$sim_re <- rep(0L, length(td$sim_re)) # hold all random effects at `par`
  td$sim_obs <- 1L
  env <- fit$tmb_obj$env
  obj <- sdmTMB:::make_sdmTMB_adfun(data = td, map = fit$tmb_map,
    random = fit$tmb_random, parameters = env$parList(par = env$last.par.best))
  par <- sdmTMB:::.one_sample_posterior(fit)
  rb <- which(names(env$last.par.best) == "re_b_pars")
  g <- which(rownames(td$re_cov_df) == "obs_id")
  obs_pos <- rb[seq(td$re_b_map[g, "start"], td$re_b_map[g, "end"]) + 1L]
  stopifnot(length(obs_pos) == nrow(d))
  sd_obs <- tidy(fit, "ran_pars") |>
    filter(group_name == "obs_id") |>
    pull(estimate)
  vapply(seq_len(nsim), function(i) {
    par[obs_pos] <- stats::rnorm(length(obs_pos), 0, sd_obs)
    obj$simulate(par = par, complete = FALSE)$y_i[, 1]
  }, numeric(nrow(d)))
}

sims <- lapply(fams$id[ok], function(id) {
  set.seed(42)
  s <- if (fams$obs_re[fams$id == id]) {
    simulate_obs_marginal(fits[[id]], nsim)
  } else {
    simulate(fits[[id]], nsim = nsim, type = "mle-mvn", silent = TRUE)
  }
  stopifnot(nrow(s) == nrow(d))
  # residuals compare counts; convert if a binomial family simulated proportions
  if (max(s) <= 1 && any(s > 0 & s < 1)) s <- s * d$lglsp_hook_count
  stopifnot(all(abs(s - round(s)) < 1e-6))
  s
})
names(sims) <- fams$id[ok]

pit <- function(s, y, upper) {
  lo <- rowMeans(s < y)
  hi <- rowMeans(s <= upper)
  stats::runif(length(y), lo, hi)
}

# observed statistic vs its simulated distribution; p is two-sided
compare_stat <- function(obs, simstat) {
  tibble(obs = obs, sim_med = median(simstat),
    sim_lwr = quantile(simstat, 0.025), sim_upr = quantile(simstat, 0.975),
    ratio = obs / median(simstat),
    p = min(1, 2 * min(mean(simstat >= obs), mean(simstat <= obs))))
}

set_stats <- function(y, s, mu) {
  bind_rows(
    compare_stat(mean(y == 0), colMeans(s == 0)) |> mutate(stat = "prop_zero"),
    # DHARMa's simulation-based dispersion statistic
    compare_stat(sum((y - mu)^2), colSums((s - mu)^2)) |> mutate(stat = "dispersion"),
    compare_stat(var(y), apply(s, 2, var)) |> mutate(stat = "variance")
  )
}

resid_df <- list()
stat_df <- list()
test_df <- list()
for (id in names(sims)) {
  f <- fams[fams$id == id, ]
  s <- sims[[id]]
  mu <- rowMeans(s)
  set.seed(1)
  u <- pit(s, d$catch_count, if (f$censored) upr else d$catch_count)
  # DHARMa object with our PIT residuals so DHARMa's residual tests apply
  dh_obj <- DHARMa::createDHARMa(s, d$catch_count, fittedPredictedResponse = mu, integerResponse = TRUE)
  dh_obj$scaledResiduals <- u
  qt <- suppressWarnings(DHARMa::testQuantiles(dh_obj, predictor = mu, plot = FALSE))
  ks <- suppressWarnings(stats::ks.test(u, "punif"))
  test_df[[id]] <- tibble(id = id, ks_D = unname(ks$statistic), ks_p = ks$p.value,
    quantile_p = qt$p.value)

  resid_df[[id]] <- tibble(id = id, u = u, mu = mu, cens_set = d$censored,
    era_group = d$era_group, y = d$catch_count)

  # bins of the fitted mean: terciles over all sets for this model
  bin <- cut(rank(mu, ties.method = "first"), 3, labels = c("low", "mid", "high"))
  subsets <- list(all = rep(TRUE, nrow(d)), uncensored = !d$censored)
  for (sub in names(subsets)) {
    if (f$censored && sub == "all") next
    keep <- subsets[[sub]]
    stat_df[[length(stat_df) + 1]] <- set_stats(d$catch_count[keep], s[keep, , drop = FALSE], mu[keep]) |>
      mutate(id = id, subset = sub, bin = "overall")
    for (bb in levels(bin)) {
      k <- keep & bin == bb
      stat_df[[length(stat_df) + 1]] <- set_stats(d$catch_count[k], s[k, , drop = FALSE], mu[k]) |>
        mutate(id = id, subset = sub, bin = bb, mean_mu = mean(mu[k]))
    }
    for (gg in unique(d$era_group)) {
      k <- keep & d$era_group == gg
      if (sum(k) < 5) next
      stat_df[[length(stat_df) + 1]] <- set_stats(d$catch_count[k], s[k, , drop = FALSE], mu[k]) |>
        mutate(id = id, subset = sub, bin = paste("group:", gg), n = sum(k))
    }
  }
}
resid_df <- bind_rows(resid_df) |> left_join(fams, by = "id")
stat_df <- bind_rows(stat_df) |> left_join(fams, by = "id")
test_df <- bind_rows(test_df)

summary_tab <- fit_summary |>
  left_join(test_df, by = "id") |>
  left_join(index_ratios, by = "id") |>
  left_join(
    stat_df |>
      filter(bin == "overall", subset == "uncensored") |>
      select(id, stat, ratio) |>
      pivot_wider(names_from = stat, values_from = ratio, names_prefix = "uncens_"),
    by = "id"
  ) |>
  select(label, censored, sanity, AIC, dAIC, rho, rho_lwr, rho_upr, any_of(c("r1986", "r1989", "r2003")),
    ks_D, ks_p, quantile_p, starts_with("uncens_"))

# Plots ------------------------------------------------------------------------

lab_levels <- fams$label
resid_df$label <- factor(resid_df$label, levels = lab_levels)
stat_df$label <- factor(stat_df$label, levels = lab_levels)

g_qq <- resid_df |>
  group_by(label) |>
  arrange(u, .by_group = TRUE) |>
  mutate(expected = seq_len(n()) / (n() + 1)) |>
  ggplot(aes(expected, u)) +
  geom_abline(colour = "red") +
  geom_point(size = 0.4, alpha = 0.4) +
  facet_wrap(~label, nrow = 2) +
  coord_equal() +
  labs(x = "Expected", y = "Observed PIT residual", title = paste(species, "QQ (all sets)"))

# residual quantiles against rank of the fitted mean, in 10 bins
qbin <- resid_df |>
  group_by(label) |>
  mutate(rk = rank(mu, ties.method = "first") / n(), rbin = cut(rk, seq(0, 1, 0.1))) |>
  group_by(label, rbin) |>
  summarise(x = mean(rk), q25 = quantile(u, 0.25), q50 = median(u), q75 = quantile(u, 0.75), .groups = "drop") |>
  pivot_longer(c(q25, q50, q75), names_to = "q", values_to = "value")
g_rvf <- resid_df |>
  group_by(label) |>
  mutate(rk = rank(mu, ties.method = "first") / n()) |>
  ggplot(aes(rk, u)) +
  geom_point(aes(colour = cens_set), size = 0.4, alpha = 0.3) +
  geom_hline(yintercept = c(0.25, 0.5, 0.75), lty = 2, colour = "grey40") +
  geom_line(data = qbin, aes(x, value, group = q), colour = "red", linewidth = 0.8) +
  facet_wrap(~label, nrow = 2) +
  scale_colour_manual(values = c(`FALSE` = "black", `TRUE` = "steelblue")) +
  labs(x = "Rank of fitted mean", y = "PIT residual", colour = "Censored",
    title = paste(species, "residuals vs fitted (red: binned 25/50/75% quantiles)"))

plot_bins <- function(sub, which_stat, ttl) {
  stat_df |>
    filter(subset == sub, stat == which_stat, bin %in% c("overall", "low", "mid", "high")) |>
    mutate(bin = factor(bin, levels = c("overall", "low", "mid", "high"))) |>
    ggplot(aes(bin, obs / sim_med)) +
    geom_hline(yintercept = 1, colour = "grey50") +
    geom_linerange(aes(ymin = sim_lwr / sim_med, ymax = sim_upr / sim_med), colour = "grey60", linewidth = 2) +
    geom_point(colour = "red") +
    facet_wrap(~label, nrow = 2) +
    scale_y_log10() +
    labs(x = "Bin of fitted mean", y = "Observed / simulated median (log scale)", title = ttl)
}
g_bins <- list(
  plot_bins("all", "prop_zero", paste(species, "proportion zero, all sets (uncensored families)")),
  plot_bins("all", "variance", paste(species, "variance, all sets (uncensored families)")),
  plot_bins("uncensored", "prop_zero", paste(species, "proportion zero, uncensored sets only")),
  plot_bins("uncensored", "variance", paste(species, "variance, uncensored sets only"))
)

g_groups <- stat_df |>
  filter(subset == "uncensored", grepl("^group:", bin), stat %in% c("prop_zero", "variance")) |>
  mutate(group = sub("group: ", "", bin)) |>
  ggplot(aes(group, obs / sim_med)) +
  geom_hline(yintercept = 1, colour = "grey50") +
  geom_linerange(aes(ymin = sim_lwr / sim_med, ymax = sim_upr / sim_med), colour = "grey60", linewidth = 2) +
  geom_point(colour = "red") +
  facet_grid(stat ~ label, scales = "free_y") +
  scale_y_log10() +
  theme(axis.text.x = element_text(angle = 60, hjust = 1)) +
  labs(x = NULL, y = "Observed / simulated median (log scale)",
    title = paste(species, "by set group, uncensored sets only"))

pdf(sprintf("output/family-diagnostics/family-diagnostics-%s.pdf", sp_short), width = 13, height = 7)
print(g_gam)
print(g_qq)
print(g_rvf)
for (g in g_bins) print(g)
print(g_groups)
dev.off()

saveRDS(list(pstar = pstar_q, censoring = cens_tab, summary = summary_tab,
  stats = stat_df, tests = test_df),
  sprintf("output/family-diagnostics-%s.rds", sp_short))
readr::write_csv(summary_tab, sprintf("output/family-diagnostics/family-summary-%s.csv", sp_short))
readr::write_csv(select(stat_df, -censored, -binom, -obs_re),
  sprintf("output/family-diagnostics/family-stats-%s.csv", sp_short))

options(width = 200)
print(as.data.frame(summary_tab), digits = 3)
