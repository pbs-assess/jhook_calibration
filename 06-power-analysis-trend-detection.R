setwd(here::here())
library(tidyverse)
library(future)
library(ggplot2)
library(tidyverse)
remotes::install_github("pbs-assess/sdmTMB@dev", force = TRUE)
library(sdmTMB)
library(sf)
library(here)
library(gfdata)
library(glmmTMB)

cutoff <- 3

#want to test for a 50% decline?
#decline = "yes" #otherwise
decline = "no"


# offset with j hooks requires hooks and soak time as it was variable during the 2004 calibration, 3 hours for 1986 and 1989, and then 2 hours for the remainder
# data to include dogfish survey 2005,2008,2011,2014,2019
# dogfish j hook survey 1986, 1989
# dogfish jhook and circle hook comp 2004, 2023 (dog comp surveys with j and circle hooks),
# 2023 comp work (include both hooks),
# 2024 comp work (dont include survey timing during HBLL)

species <- "yelloweye rockfish"
#species <- "quillback rockfish" # very few catches on j hooks across any of the years. be wary of results

dorig <- readRDS("data-raw/wrangled-hbll-dog-sets.rds") |> filter(species_common_name == species) |> distinct()
d <- dorig |> rename("UTM.lat" = UTM.lon, "UTM.lon" = UTM.lat)

d <- filter(d, !survey_abbrev %in% c("HBLL INS S", "HBLL INS N"))
d <- filter(d, hooksize_desc != "13/0")
hbll <- filter(dorig, survey_abbrev %in% c("HBLL INS S", "HBLL INS N"))

jhook_id_keep <- d |>
  filter(hook_desc == "J-HOOK") |>
  pull(fishing_event_id)

circle_id_keep <- d |>
  filter(hook_desc == "CIRCLE HOOK") |>
  pull(fishing_event_id)

a <- filter(d, fishing_event_id %in% jhook_id_keep)
b <- filter(d, fishing_event_id %in% circle_id_keep)
d <- bind_rows(a, b)
d <- bind_rows(d, hbll)
d <- d |> mutate(survey = ifelse(hooksize_desc == "12/0", "dog-jhook",
                                 ifelse(hooksize_desc == "14/0", "dog",
                                        ifelse(hooksize_desc == "13/0", "hbll", NA))))

d$location <- word(d$grouping_desc, 1, sep = "\\,") # note 2024 fishing doesn't have a location

d <- d |>
  arrange(year, fishing_event_id, survey_abbrev) |>
  drop_na(offset_hksoak) |>
  dplyr::select(survey, species_common_name, fishing_event_id, year, hooksize_desc, grouping_depth_id, catch_count, time_deployed, time_begin_retrieval, time_retrieved, lglsp_hook_count, latitude, longitude, depth_m, offset_hksoak, grouping_depth_id, grouping_desc, location, julian, UTM.lat, UTM.lon) |>
  mutate(month = lubridate::month(time_retrieved)) |>
  mutate(offset = log(offset_hksoak * lglsp_hook_count))

d <- d |> mutate(
  grouping_desc2 =
    ifelse(depth_m > 0 & depth_m < 55, "SoG Dogfish 0 - 55 m",
           ifelse(depth_m >= 55 & depth_m < 110, "SoG Dogfish 56 - 110 m",
                  ifelse(depth_m >= 110 & depth_m < 165, "SoG Dogfish 111 - 165 m",
                         ifelse(depth_m >= 165 & depth_m < 220, "SoG Dogfish 166 - 220 m",
                                ifelse(depth_m >= 220, "SoG Dogfish > 200 m",
                                       NA)
                         )
                  )
           )
    ))

surv_dat <- d

surv_dat$year_f <- as.factor(d$year)
surv_dat$depth_f <- as.factor(d$grouping_desc2)
surv_dat$survey_f <- as.factor(d$survey)


#function
do_sim_check <- function(i, change_per_year = -0.01981527) {
  p <- select(surv_dat, UTM.lon, UTM.lat, year, julian, depth_f, survey_f) #can I make this database larger??
  #p$year_covariate <- p$year - min(p$year)

  p_sim <- tibble(
    p |> dplyr::select(UTM.lat, UTM.lon) |> slice_sample(n=100, replace = TRUE),
    year = sample(p$year, size = 100, replace = TRUE),
    depth_f = sample(p$depth_f, size = 100, replace = TRUE),
    julian = sample(p$julian, size = 100, replace = TRUE),
    survey_f = sample(p$survey_f, size = 100, replace = TRUE))

  glimpse(p_sim)

  #increase the size of the database
  dim(p_sim)
  print ("p worked")

  fit <- readRDS(file = ("output/model-based-calibrationyelloweye rockfish.rds"))

  suppressMessages({
    b1 <- tidy(fit)
    b2 <- tidy(fit, "ran_pars")
  })

  b <- bind_rows(b1, b2)
  omega_s <- get_pars(fit)$omega_s
  epsilon_st <- get_pars(fit)$epsilon_st

  s <- sdmTMB_simulate( # LD simulate the data using the parameters from the full model
    formula = ~  catch_count ~ survey_f + poly(julian, 2), #quillback,
    data = p_sim,
    mesh = mesh,
    family = fit$family,
    time = "year",
    sigma_O = b$estimate[b$term == "sigma_O"],
    sigma_E = b$estimate[b$term == "sigma_E"], #this might be off for quillback
    offset = 0,
    range = b$estimate[b$term == "range"],
    #phi = b$estimate[b$term == "phi"],
    fixed_re = list(omega_s = omega_s, epsilon_st = sigma_E, zeta_s = NULL),
    #fixed_re = list(omega_s = omega_s, epsilon_st = NULL, zeta_s = NULL),
    B = c(mean(b[grep("year", b$term), "estimate", drop = TRUE])),
    #B = c(mean(b[grep("year", b$term), "estimate", drop = TRUE]), change_per_year)
    seed = 421
  )

  glimpse(s)

  ggplot(s, aes(catch_prop, catch_prop_s)) + geom_point()

  print ("s worked")

  # s <- select(s, year, UTM.lon, UTM.lat, mu, obs = observed) |> bind_cols(select(surv_dat, restricted))
  s <- select(s, mu, catch_count_s = observed) |> bind_cols(surv_dat) # full dataset
  #s <- s |> mutate(catch_prop_s = catch_count_s / lglsp_hook_count)

  offset <- s$lglsp_hook_count

  s$year_zero <- s$year - mean(s$year)

  datr <- filter(s, restricted == "restricted") #don't want this to be restricted
  #weightsr <- datr$lglsp_hook_count
  offsetr <- datr$lglsp_hook_count #should also include soak time

  sanity_true <- function(xx) {
    a <- try({
      sanity(xx)
    })
    if (class(a) == "try-error") {
      return(FALSE)
    }
    if (isFALSE(a)) {
      return(FALSE)
    }
    if (length(a) > 1L) {
      a$sigmas_ok <- NULL
      a$se_magnitude_ok <- NULL
      a$all_ok <- NULL
      a$range_ok <- NULL
      return(all(unlist(a)))
    } else {
      return(FALSE)
    }
  }

  #mesh <- make_mesh(s, xy_cols = c("UTM.lon", "UTM.lat"), cutoff = 10)

  fit_squo <- try({ # run the full data model on the simulated data
    sdmTMB(
      catch_count ~ survey_f + poly(julian, 2), #quillback
           data = s,
           family = mi$family,
           spatial = "on",
           spatiotemporal = "rw",
           time = year,
           offset = offsets,
           mesh = mesh
           #priors = priors
    )
  })


  fit_sim <- try({ # run the model on the restricted and simulated data
    sdmTMB(
      catch_count ~ survey_f + poly(julian, 2), #quillback
      data = datr,
      family = mi$family,
           spatial = "on",
           spatiotemporal = "rw",
           time = year,
           offset = offset,
           mesh = meshr
           #priors = priors
    )
  })


  sty <- sanity(fit_rest)
  stys <- sanity(fit_squo)

  # if (sty$gradients_ok == TRUE) {
  #   pred <- predict(fit_rest, grid, return_tmb_object = TRUE, response = TRUE)
  #   indexr <- get_index(pred, area = 1, bias_correct = TRUE) #area is 1 hooks
  #   indexr$iter <- x
  #   indexr$type <- "restricted"
  #   indexr$numblocksremoved <- z
  #   indexr$species_common_name <- spp
  #   #index_results[[x]] <- index
  # }
  #
  # if (stys$gradients_ok == TRUE) {
  #   preds <- predict(fit_squo, grid, return_tmb_object = TRUE, response = TRUE)
  #   indexs <- get_index(preds, area = 1, bias_correct = TRUE) #area is 1 hooks
  #   indexs$iter <- x
  #   indexs$numblocksremoved <- z
  #   indexs$type <- "status quo"
  #   indexs$species_common_name <- spp
  #   #indexs_results[[x]] <- indexs
  # }


  if (exists("indexr") && exists("indexs")) {
    indexf <- bind_rows(indexr, indexs)
  }

  aq <- group_by(s, year) |>
    summarise(m = mean(mu)) |>
    mutate(type = "squo")

  ar <- group_by(datr, year) |>
    summarise(m = mean(mu)) |>
    mutate(type = "rest")

  # bind_rows(aq, ar) |> ggplot(aes(year, m, colour = type)) +
  #   geom_line()

  if (class(fit_squo) != "try-error" && class(fit_rest) != "try-error") {
    if (sanity_true(fit_rest) && sanity_true(fit_squo)) {
      ret <- bind_rows(
        mutate(tidy(fit_squo, conf.int = TRUE)) |>
          mutate(type = "status quo"),
        mutate(tidy(fit_rest, conf.int = TRUE)) |>
          mutate(type = paste0("restricted ", drop_sequence, " blocks removed"))
      ) |>
        filter(grepl("year", term)) |>
        mutate(true_effect = change_per_year, x = x) |>
        tibble::as_tibble()

    }
  } else {
    next
  }


  #  if (class(fit_squo) != "try-error" && class(fit_rest) != "try-error") {
  #  if (sanity_true(fit_rest) && sanity_true(fit_squo)) {
  #    ret <- bind_rows(
  #      mutate(tidy(fit_squo, conf.int = TRUE)) |>
  #        mutate(type = "status quo"),
  #      mutate(tidy(fit_rest, conf.int = TRUE)) |>
  #        mutate(type = paste0("restricted", drop_sequence, " blocks removed"))
  #    ) |>
  #      filter(grepl("year", term)) |>
  #      mutate(true_effect = change_per_year, x = x) |>
  #      tibble::as_tibble() |>
  #      dplyr::select(any_of(needed_cols))
  #
  #  } else if (sanity_true(fit_rest) && !sanity_true(fit_squo)){
  #    ret <- tidy(fit_rest, conf.int = TRUE) |>
  #      mutate(type = paste0("restricted", drop_sequence, " blocks removed"))  |>
  #      filter(grepl("year", term)) |>
  #      mutate(true_effect = change_per_year, x = x) |>
  #      tibble::as_tibble() |>
  #      dplyr::select(any_of(needed_cols))
  #  } else if (!sanity_true(fit_rest) && sanity_true(fit_squo)){
  #    ret <- tidy(fit_squo, conf.int = TRUE) |>
  #      mutate(type = "status quo") |>
  #      filter(grepl("year", term)) |>
  #      mutate(true_effect = change_per_year, x = x) |>
  #      tibble::as_tibble() |>
  #      dplyr::select(any_of(needed_cols))
  #  } else {
  #    NULL
  #  }
  # }

  print("finished one")

  ret_list[[x]]     <- ret
  index_list[[x]] <- indexf

  # return both lists for this species
  return(list(
    ret   = ret_list,
    index = index_list
  ))

}


#load outside HBLL data

#drop_sequence <- c(48)

N_ITER <- 5L
#N_ITER <- 2L

species_list <- c("Quillback", "Yelloweye")

mi <- list()
#mi$spatiotemporal <- "rw"
mi$spatiotemporal <- "off"
mi$family <- delta_gamma()

grid_dog <- gfplot::dogfish_grid$grid %>%
  mutate(UTM.lat = X / 1e3, UTM.lon = Y / 1e3) |>
  distinct()

years <- seq(min(d$year), max(d$year), 1)

grid <- purrr::map_dfr(years, ~ tibble(grid_dog, year = .x))
grid <- grid |> mutate(year_zero =  year - mean(year))
ggplot(grid, aes(UTM.lon, UTM.lat)) + geom_point()

for (spp in species_list) {

  results <- list()
  out_list <- list()
  index_list <- list()
  outtest <- list()

  out <- data.frame()


  ret_list <- list()
  index_list <- list()


  if (spp == "Quillback") {

    ind <- readRDS("data-raw/full_data_qb_outside.rds")
    df <- readRDS("data-raw/quillback-sets_clean_formodel_outside.rds")
    ind$cv <- NULL
    ind$cv <- sqrt(exp(ind$se^2) - 1)

    # priors <- sdmTMBpriors( #quillback
    #   matern_s = pc_matern(range_gt = 100, sigma_lt = 10),
    #   matern_st = pc_matern(range_gt = 100, sigma_lt = 1)
    # )

  } else ( spp == "Yelloweye") {
    df <- readRDS("data-raw/yelloweye-sets_clean_formodel_outside.rds")
    ind <- readRDS("data-raw/full_data_ye_outside.rds")
    ind$cv <- NULL
    ind$cv <- sqrt(exp(ind$se^2) - 1)

  }

  cv <- mean(ind$cv)
  cv

  ind <- ind |>
    mutate(type = ifelse(num_obs_removed == 0, "Status quo", "restricted")) |>
    mutate(anisotropy = "TRUE", spatiotemporal = "rw", family = "betabinomial(link = cloglog)")

  #ind_spp <- filter(ind, species_common_name == spp, type == "Status quo", survey_abbrev == survey) |>
  ind_spp <- filter(ind, type == "Status quo") |> # could put all of the indices together for each of the species and then filter
    select(family, anisotropy, spatiotemporal) |>
    distinct() # index from the full dataset?


  surv_dat <- df # all data
  weights <- surv_dat$lglsp_hook_count

  mesh <- make_mesh(surv_dat, xy_cols = c("UTM.lon", "UTM.lat"), cutoff = cutoff) # LD change

  fit <- # get the params
  sdmTMB(
      catch_count ~ depth_f * survey_f + poly(julian, 2),
      #catch_count ~ survey_f + poly(julian, 2), #quillback
      mesh = mesh,

      spatiotemporal = "rw", #mi$spatiotemporal
      time = "year",
      data = d,
      offset = d$offset,

      #yelloweye
      family = delta_gamma(), #yelloweye
      spatial = "on",

      #quillback
      #family = nbinom2(), #quillback
      #spatial = "off",

      control = sdmTMBcontrol(multiphase = FALSE)
    )

  sanity(fit)

  surv_dat$resids <- residuals(fit, type = "mle-mvn") # randomized quantile residuals
  qqnorm(surv_dat$resids)
  abline(0, 1)

  for (z in drop_sequence) {
  #z = 48

  message("Species: ", spp, " | increasing ", z, " observations")

  for (x in seq_len(N_ITER)) {

    indexf <- data.frame()
    ret <- data.frame()

    print(paste0("iteration ", x, " ", spp))

    #if (z == 0) {
    #  temp_df <- df
    #} else {
    # temp_df <- df |>
    #   group_by(year, survey_abbrev) |>
    #   mutate(
    #     count = n(),
    #     sample_num = case_when(
    #       count - z > 10 ~ count - z,
    #       count - z <= 10 ~ 10,
    #       TRUE ~ 10
    #     )
    #   ) |>
    #   nest(data = -c(year, sample_num)) |>
    #   mutate(
    #     sampled_data = map2(
    #       data, sample_num,
    #       \(d, n_val) slice_sample(d, n = n_val)
    #     )
    #   ) |>
    #   select(year, sampled_data) |>
    #   unnest(sampled_data)
    # #}

    # results[[spp]][[paste0("drop_", z)]][[s]] <- temp_df


    d <- temp_df

    #d |> group_by(year) |> tally()

    # find the blocks that were removed
    #glimpse(d)
    d$restricted <- "restricted"
    d2 <- left_join(df, d)


    surv_dat <- d2 # all data

    datr <- filter(surv_dat, restricted == "restricted")
    meshr <- make_mesh(datr, xy_cols = c("UTM.lon", "UTM.lat"), mesh = mesh_all$mesh)
    weightsr <- datr$lglsp_hook_count


    # figure out decline to test:
    yrs <- sort(unique(surv_dat$year))
    yrs <- yrs - min(yrs)
    yrs
    cv


    if (decline == "no") {FRAC_TEST = 1.3} else {
      FRAC_TEST <- if (cv > 0.5) { # 50% decline for species with average status quo CVs of >0.25 and 30% decline for species with CVs ≤0.25 over the span of the surveys (15–18 years).
        0.5 # same as next...
      } else if (cv <= 0.5 & cv > 0.25) {
        0.5
      } else if (cv <= 0.25 & cv > 0.15) {
        0.7
      } else if (cv <= 0.15 & cv > 0) {
        0.7
      } else {
        stop("???")
      }
    }


    get_change_per_year <- function(x, ny = max(yrs)) {
      log(x^(1 / ny))
    }

    out <- furrr::future_map_dfr(
      seq_len(1),
      do_sim_check,
      change_per_year = get_change_per_year(FRAC_TEST),
      .options = furrr::furrr_options(seed = TRUE)
    )

    indexfinal <- do.call(rbind, out$index)
    ptest <- do.call(rbind, out$ret)

    if (nrow(ptest) > 0L) {
      ptest$species_common_name <- spp
      ptest$fract_tested <- FRAC_TEST
      ptest$dropped <- z
      ptest$iter <- x
      ptest <- ptest |>
        group_by(dropped, type) |>
        filter(!is.na(conf.high)) |>
        mutate(
          power_zero = mean(conf.high < 0), #detects a decline
          power_decline = mean(conf.high > true_effect), #overlaps with true decline
          coverage = mean(conf.high > true_effect & conf.low < true_effect),
          mean_se = mean(std.error),
          m_error = mean(estimate / true_effect),
          s_error = mean(estimate > 0),
          s_error2 = mean(conf.low > 0)
        ) #|>
      # knitr::kable(digits = 2L)

      # g <-
      # out |>
      #   mutate(sig = conf.high < 0) |>
      #   ggplot(aes(x, estimate, ymin = conf.low, ymax = conf.high, colour = sig)) +
      #   geom_pointrange(pch = 21) +
      #   geom_hline(yintercept = out$true_effect[1], lty = 2) +
      #   # geom_hline(yintercept = 0, lty = 1) +
      #   coord_flip() +
      #   scale_colour_manual(values = c("TRUE" = "grey40", "FALSE" = "red")) +
      #   xlab("Iteration") +
      #   facet_wrap(~type) #+
      # # ggtitle(spp)

    }

    out_list[[x]] <- ptest
    index_list[[x]] <- indexfinal

  }


  saveRDS(out_list, file = paste0("data-generated/power-", spp, "-" ,decline, ".rds"))
  saveRDS(index_list, file = paste0("data-generated/index-", spp, "-", decline, ".rds"))

}



out_list

ind_list <- readRDS(paste0("data-generated/index-", "Quillback", ".rds"))
ind <- dplyr::bind_rows(ind_list)

out_list <- readRDS(paste0("data-generated/power-", "Quillback", ".rds"))
out <- dplyr::bind_rows(out_list)

offset <- 0.10

out <- out |> mutate(x = ifelse(type == "status quo", x - offset, x))

out |>
  mutate(sig = conf.high < 0) |>
  ggplot(aes(as.factor(x), estimate, ymin = conf.low, ymax = conf.high, colour = type, group = type, fill = type)) +
  geom_pointrange(pch = 21) +
  geom_hline(yintercept = out$true_effect[1], lty = 2) +
  geom_hline(yintercept = 0, lty = 1) +
  coord_flip() +
  # scale_colour_manual(values = c("TRUE" = "grey40", "FALSE" = "red")) +
  xlab("Iteration") +
  scale_colour_manual(values = c("bisque4", "cadetblue")) +
  scale_fill_manual(values = c("bisque4", "cadetblue")) +
  theme_classic()


# end LD


# plan(sequential)

# saveRDS(out_list, file = "data-generated/power-cached-output-2023-06-06-eps-null-spatial.rds")
# out_list <- readRDS("data-generated/power-cached-output-2023-06-06-eps-null-spatial.rds")



d <- out
# d <- dplyr::bind_rows(out_list)

# cvs <- m |>
#   select(species_common_name, survey_abbrev, orig_cv_mean) |>
#   distinct() |>
#   mutate(species_common_name = tolower(species_common_name))
#
# tokeep <- metrics_wide |>
#   filter(type == "Restricted and shrunk", est_type == "geostat") |>
#   select(species_common_name, survey_abbrev, prop_mpa) |>
#   filter(prop_mpa >= 0.15) |>
#   distinct() |>
#   select(-prop_mpa) |>
#   mutate(species_common_name = tolower(species_common_name))
#
# # https://stackoverflow.com/questions/72741439/how-to-show-arrows-in-backward-and-forward-directions-in-a-ggplot2-legend
# draw_key_arrow_left <- function(data, params, size, dir) {
#   if (is.null(data$linetype)) {
#     data$linetype <- 0
#   } else {
#     data$linetype[is.na(data$linetype)] <- 0
#   }
#   grid::segmentsGrob(0.9, 0.5, 0.1, 0.5,
#                      gp = grid::gpar(
#                        col = alpha(data$colour %||% data$fill %||% "black", data$alpha),
#                        fill = alpha(data$colour %||% data$fill %||% "black", data$alpha),
#                        lwd = (data$size %||% 0.5) * .pt,
#                        lty = data$linetype %||% 1,
#                        lineend = "butt"
#                      ),
#                      arrow = params$arrow
#   )
# }
#
# make_power_fig <- function(survs, return_data = FALSE, show_all = FALSE) {
#
#   if (isFALSE(show_all)) {
#     x <- d |> right_join(tokeep)
#   } else {
#     x <- d
#   }
#
x <- x |>
  group_by(species_common_name) |>
  filter(!is.na(conf.high)) |>
  mutate(n_converged = sum(type == "status quo")) |>
  # filter(n_converged > 100) |>
  # filter(survey_abbrev %in% survs) |>
  group_by(species_common_name, type) |>
  summarise(
    power_zero = mean(conf.high < 0), # conf high is less than zero which means estimates trend is not different htan zero or should it be less than the decline value
    power_decline = mean(conf.high < 0), # conf high is less than zero which means estimates trend is not different htan zero or should it be less than the decline value
    coverage = mean(conf.high > true_effect & conf.low < true_effect), # is the true value within the confidence intervasl
    fract_tested = mean(fract_tested)
  ) |>
  ungroup() |>
  group_by(species_common_name) |>
  mutate(power_diff = power[type == "restricted and shrunk"] - power[type == "status quo"]) |>
  # left_join(cvs) |>
  ungroup() |>
  arrange(fract_tested, power_diff, species_common_name, type) |>
  select(-coverage)

x

x <- select(x, -power_diff) |>
  tidyr::pivot_wider(names_from = type, values_from = power)
table_dat <<- x |> select(-orig_cv_mean)

under <- filter(x, `status quo` <= 0.2)
if (nrow(under) > 0L) {
  cat("Power less than 0.2 and omitted for space\n")
  print(paste0(under$species_common_name))
  cat("\n")
}

x <- filter(x, `status quo` > 0.2)

# viridisLite::plasma(3, end = 0.85)
pal <- c("20%" = "#0D0887FF", "30%" = "#B7318AFF", "50%" = "#FEBA2CFF")
pal <- c("20%" = "#0D0887FF", "30%" = "#B7318AFF", "50%" = "#0D0887FF")

x <- x |>
  mutate(sp = stringr::str_to_title(species_common_name)) |>
  mutate(sp = paste0(sp, " (", sdmTMB:::mround(orig_cv_mean, 2), ")")) |>
  filter(!grepl("Blacksp", sp)) |>
  mutate(sp = gsub("Complex", "", sp)) |>
  mutate(sp = forcats::fct_inorder(sp)) |>
  mutate(sp = forcats::fct_rev(sp))
g <- ggplot(x, aes(
  xend = `restricted and shrunk`,
  x = `status quo`,
  y = sp,
  yend = sp,
  colour = as.factor(paste0((1 - fract_tested) * 100, "%"))
)) +
  geom_segment(arrow = arrow(length = unit(6, "pt")), key_glyph = "arrow_left") +
  scale_colour_manual(values = pal, guide = guide_legend(reverse = TRUE)) +
  theme(axis.title.y = element_blank()) +
  xlab("Power to detect decline") +
  scale_x_continuous(expand = c(0, 0), limits = c(min(x$`restricted and shrunk`) - 0.02, 1)) +
  labs(colour = "Simulated\ndecline") +
  theme(
    legend.position = c(0.28, 0.17),
    plot.margin = margin(11 / 2, 11 / 2 + 4, 11 / 2, 11 / 2 - 2),
    axis.title = element_text(size = 10)
  )
if (!return_data) {
  return(g)
} else {
  return(x)
}
}

lims <- scale_x_continuous(expand = c(0, 0), limits = c(0.15, 1))
gwchg <- make_power_fig("SYN WCHG") +
  geom_hline(yintercept = c(13.5), lty = 2, col = "grey50") +
  lims +
  ggtitle("SYN WCHG") +
  # theme(legend.position = "none")
  theme(legend.position = c(0.23, 0.17))

# NUMBERS FOR PAPER:
table_dat |>
  filter(species_common_name %in% c("redstripe rockfish", "redbanded rockfish")) |>
  as.data.frame()

ghbll <- make_power_fig("HBLL OUT N") +
  geom_hline(yintercept = c(13.5), lty = 2, col = "grey50") +
  lims +
  ggtitle("HBLL OUT N") +
  theme(legend.position = "none")

s <- c("SYN WCHG", "HBLL OUT N", "SYN HS", "SYN QCS")
nspp <- purrr::map(s, make_power_fig, return_data = TRUE) |>
  purrr::map_int(nrow)

ghs <- make_power_fig("SYN HS") +
  geom_hline(yintercept = c(6.5), lty = 2, col = "grey50") +
  lims +
  ggtitle("SYN HS") +
  theme(legend.position = c(0.29, 0.17)) +
  theme(legend.position = "none")

gqcs <- make_power_fig("SYN QCS") +
  geom_hline(yintercept = c(2.5), lty = 2, col = "grey50") +
  lims +
  ggtitle("SYN QCS") +
  theme(legend.position = c(0.29, 0.17)) +
  theme(legend.position = "none")

p <- 5 # padding
g <- cowplot::plot_grid(
  gwchg + ggplot2::theme(axis.title.x.bottom = element_blank()),
  ghbll + ggplot2::theme(axis.title.x.bottom = element_blank()),
  ghs + ggplot2::theme(axis.title.x.bottom = element_blank()),
  gqcs,
  ncol = 1L, align = "v", rel_heights = nspp + c(p, p, p, p + 1)
)
g
ggsave("figs/power-fig7.png", width = 4, height = 8.5)
ggsave("figs/power-fig7.pdf", width = 4, height = 8.5)

# full one for supplement:
gall <- purrr::map(s, make_power_fig, show_all = TRUE)
gall <- purrr::map2(s, gall, function(.s, .g) .g + ggtitle(.s))
nspp <- purrr::map(s, make_power_fig, return_data = TRUE, show_all = TRUE) |>
  purrr::map_int(nrow)

p <- 5 # padding
g <- cowplot::plot_grid(
  plotlist = gall,
  ncol = 2L, align = "v", rel_heights = c(2.2, 3)
)
g
ggsave("figs/power-supp.png", width = 8.5, height = 8.5)
ggsave("figs/power-supp.pdf", width = 8.5, height = 8.5)


# dogfish HBLL:
# so yeah, there's a bias based on the sampling locations for dogfish which
# makes the true decline steeper if you ignore the MPA area
# It's not a pure power analysis. It is whether you
# would detect a significant decline if you imposed a given true decline in the
# full survey domain. Sometimes restricting the survey imposes a bias itself
# making the realized trend steeper or shallower.

# I guess, the simplest explanation is that if a population becomes
# increasingly concentrated in the MPAs, obviously we will be prone to
# overestimating its decline. Pretty intuitive actually.

# In outlining the discussion of the GF-NSB MPA project I realized it would be
# useful to do a 'small' power analysis to be able to ascribe meaning to the
# precision effects. Here's where I currently am. I'm running another version
# now. Start of the arrow is the power with the full dataset (probability of a
# continuous year predictor detecting a significant negative slope). Pointy part
# of arrow is the power if removing the NSB areas. Different stocks get
# different simulated declines depending on index CV. The simulation comes from
# the models fitted to the full dataset with estimated random field values and
# observation error.
# It started as a back of the envelope thing for a species or two. It's
# ballooned a bit. But I think it's useful in turning these abstract % increases
# in CV into something concrete.
# Sometimes 2 wrongs make a right: removing the NSB biases the index negative
# making it easier to detect a decline despite fewer samples (dogfish in HBLL is
# a clear one, not shown in this version).
