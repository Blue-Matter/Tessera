library(dplyr)
library(sdmTMB)
library(ggplot2)

# grab the synoptic trawl survey data from surveyjoin:
synoptic <- surveyjoin::get_data("pacific cod", regions = "pbs") |>
  mutate(year = lubridate::year(lubridate::ymd(date))) |>
  select(survey_name, year, lon_start, lat_start, effort, catch_weight, stratum, depth_m) |>
  tidyr::drop_na() # drop a small number with missing catch weight or depth, we should substitute a different dataset eventually

# surveys <- c("SYN QCS", "SYN HS")
surveys <- c("SYN QCS")

# for a simple example, focus here on SYN QCS
# you can easily add "SYN HS" in the vector here since they are typically
# run in the same year, the script will just take a bit longer to run
dat <- filter(synoptic, survey_name %in% surveys) |>
  add_utm_columns(ll_names = c("lon_start", "lat_start"), utm_crs = 32609)

nrow(dat)

mesh <- make_mesh(dat, c("X", "Y"), cutoff = 10)

# a simple independent year model with IID spatiotemporal fields:
fit <- sdmTMB(
  catch_weight ~ factor(year),
  data = dat,
  mesh = mesh,
  spatial = "on",
  spatiotemporal = "iid",
  time = "year",
  offset = log(dat$effort),
  family = delta_gamma(type = "poisson-link"),
  silent = FALSE,
  share_range = TRUE, # often set to FALSE, but convergence problems here
  anisotropy = TRUE #
)

# if you wanted a model for the entire biennial synoptic survey we'd need a different model form to avoid space-time confusion in the model and a 'seesaw' in the index

sanity(fit)
print(fit)
plot_anisotropy(fit)

simulate(fit, nsim = 300L, type = "mle-mvn") |>
  dharma_residuals(fit)

# grab the survey grid from surveyjoin... we should eventually update with the very latest version
grid <- surveyjoin::dfo_synoptic_grid |>
  filter(survey %in% surveys) |>
  select(-survey_domain_year) |>
  sdmTMB::add_utm_columns(ll_names = c("lon", "lat"), utm_crs = 32609) |>
  sdmTMB::replicate_df(time_name = "year", time_values = unique(dat$year))

# index in tons (surveyjoin has kg and ha):
index <- get_index(fit, newdata = grid, offset = 0, area = grid$area / 1000)
ggplot(index, aes(year, ymin = lwr, ymax = upr, y = est)) +
  geom_ribbon(alpha = 0.4) +
  geom_line() +
  labs(x = "Year", y = "Biomass index")

# demo simulating new data from our conditioned model in various ways:

set.seed(1)

# new observations with all random effects at their empirical Bayes values:
sim1 <- simulate(fit, nsim = 1)

# 5 new sets of observations with all random effects as MVN draws from their conditional distribution:
sim2 <- simulate(fit, nsim = 5, type = "mle-mvn", mle_mvn_samples = "multiple")

# 5 new sets of observations with spatial random effects as MVN draws from their conditional distribution (and a new draw per replicate) and entirely new spatiotemporal random fields based on the estimated spatial variance and range:
sim3 <- simulate(fit, nsim = 5, type = "mle-mvn", simulate_re = c("spatiotemporal"), mle_mvn_samples = "multiple")

# simulate at new survey locations with constant effort:

# just as an example, same 100 sets per year for all replicates from
# randomly sampled grid cells:
new_dat <- grid |>
  mutate(row = row_number()) |>
  slice_sample(n = 100, by = year)
new_offset <- rep(log(median(dat$effort)), nrow(new_dat))

ggplot(new_dat, aes(X, Y)) + geom_point() + facet_wrap(~year)

# as in sim3 but on the full grid; the report has the observations (y_i) and true
# linear predictors without the offset (eta_i) from the same random field draws:
set.seed(1)
grid_sims <- simulate(fit, nsim = 2, newdata = grid, offset = rep(new_offset[1], nrow(grid)), type = "mle-mvn", simulate_re = "spatiotemporal", mle_mvn_samples = "multiple", return_tmb_report = TRUE)

# true index in tons, Poisson-link mean density is exp(eta1 + eta2):
true_indexes <- lapply(grid_sims, \(s) {
  grid |>
    mutate(biomass = exp(rowSums(s$eta_i)) * area / 1000) |>
    summarise(est = sum(biomass), .by = year)
})

# observed catch (encounter * positive catch) in the sampled cells only:
sim4 <- sapply(grid_sims, \(s) (s$y_i[, 1] * s$y_i[, 2])[new_dat$row])

# same model configuration and mesh vertices as the original fit:
new_mesh <- make_mesh(new_dat, c("X", "Y"), mesh = mesh$mesh)

future::plan(future::multisession, workers = 2)

indexes <- furrr::future_map(seq_len(ncol(sim4)), \(i) {
  new_dat$catch_weight <- sim4[, i]
  m <- update(fit, data = new_dat, mesh = new_mesh, offset = new_offset)
  get_index(m, newdata = grid, offset = 0, area = grid$area / 1000)
}, .options = furrr::furrr_options(packages = "sdmTMB", seed = TRUE))

true_indexes <- bind_rows(true_indexes, .id = "replicate")

bind_rows(indexes, .id = "replicate") |>
  ggplot(aes(year, ymin = lwr, ymax = upr, y = est)) +
  geom_ribbon(alpha = 0.4) +
  geom_line() +
  geom_line(aes(year, est), data = true_indexes, inherit.aes = FALSE, colour = "red") +
  facet_wrap(~replicate) +
  labs(x = "Year", y = "Biomass index")

# simulate with new fixed effects (here, new year means):

# this gets a bit more complex

# simulate() has no argument for this, but it accepts full parameter vectors via
# `mcmc_samples`; here, one column per simulation with the random effects as MVN
# draws (as in type = "mle-mvn") and the fixed effects at their MLEs
nsim <- 2
par_new <- sdmTMB:::.posterior_re_sampler(fit)(nsim)
par_names <- names(fit$tmb_obj$env$last.par.best)
years <- sort(unique(dat$year))

# e.g., a 5% per year decline in numbers density and constant weight per number (because we're working with the Poisson-link delta model here)
# the first coefficient is the intercept (first year), the rest are differences from it:
par_new[which(par_names == "b_j")[-1], ] <- log(0.95) * (years[-1] - years[1])
par_new[which(par_names == "b_j2")[-1], ] <- 0

# the spatial field draws in `mcmc_samples` are used as is (one per replicate), but the
# spatiotemporal draws are overridden by new fields because of `simulate_re`:
decline_sims <- simulate(fit, nsim = nsim, newdata = grid, offset = rep(new_offset[1], nrow(grid)), simulate_re = "spatiotemporal", mcmc_samples = par_new, return_tmb_report = TRUE)

# true index in tons; the observations are in y_i as above:
decline_indexes <- lapply(decline_sims, \(s) {
  grid |>
    mutate(biomass = exp(rowSums(s$eta_i)) * area / 1000) |>
    summarise(est = sum(biomass), .by = year)
})

bind_rows(decline_indexes, .id = "replicate") |>
  ggplot(aes(year, est, colour = replicate)) +
  geom_line() +
  labs(x = "Year", y = "True biomass index")

# -----------------------------------------

# A little demo of using the index as a spatially varying coefficient (SVC) to get at density dependent spatial effects

dat$log_total_biomass <- index$log_est[match(dat$year, index$year)]
dat$log_index <- dat$log_total_biomass - mean(index$log_est) # mean center across years

# this will be slower
fit_svc <- sdmTMB(
  catch_weight ~ factor(year),
  data = dat,
  mesh = mesh,
  spatial = "on",
  spatial_varying = ~ 0 + log_index,
  spatiotemporal = "iid",
  time = "year",
  offset = log(dat$effort),
  family = delta_gamma(type = "poisson-link"),
  silent = FALSE,
  share_range = TRUE, # probably makes more sense to be FALSE here
  anisotropy = FALSE
)

fit_svc
fit_svc$sd_report
sanity(fit_svc)

# in this case, the first linear predictor SVC variance is collapsing to zero

# demo plotting the SVC field for the 2nd linear predictor
grid$log_index <- 0
pred <- predict(fit_svc, newdata = filter(grid, year == max(year)))

head(pred)

# so when the total biomass index is high, the areas in blue have higher expected weight per number and therefore higher expected biomass density (than you would expect given all the other effects including the year means); red is reversed to that
ggplot(pred, aes(X, Y, fill = zeta_s_log_index2)) + geom_tile() +
  scale_fill_gradient2()
