# Aim: estimate the effect of model structure on log WIS,
# jointly accounting for other forecaster- and target- specific effects
library(here)
library(dplyr)
library(readr)
library(tidyr)
library(purrr)
library(mgcv)
library(gammit)
library(gratia)
library(ggplot2)
source(here("R", "process-data.R"))
source(here("R", "utils-effects.R"))

# --- Specification ---
# Shared joint-model RHS, setup for reuse by the sensitivity scripts
# Response: WIS, modelled with a Tweedie family* and log link on both scales.
m.formula_joint <- wis ~
  # Structure x epidemiological target: model structure (mechanistic,
  # statistical, etc.) and epidemiological outcome (cases, deaths), with their
  # interaction. Fixed effects, sum-to-zero coded (see fit_wis())^
  Structure * Epi_target +
  # Model x epidemiological target: each model's own difference between
  # cases and deaths (random effect)^
  s(Model, Epi_target, bs = "re") +
  # Incidence: log of incidence level, one smooth per outcome
  s(Incidence, by = Epi_target) +
  # Growth: average weekly change in log incidence over the past two
  # weeks, one smooth per outcome
  s(Growth, by = Epi_target) +
  # Location: country location (random effect)
  s(Location, bs = "re") +
  # VariantPhase: dominant variant phase (random effect)
  s(VariantPhase, bs = "re") +
  # Team: the team behind each model, as its models share code, data and people
  # (random effect). One effect per team, not per outcome: only five teams
  # submitted several models, too few to estimate team-by-outcome variation=
  s(Team, bs = "re") +
  # ForecastWeek: week of the forecast date, by outcome (random effect)+
  s(ForecastWeek, Epi_target, bs = "re") +
  # Horizon: shared forecast-horizon curve (smooth)~
  s(Horizon, k = 4) +
  # Model: individual model, as a penalised deviation from the shared
  # horizon curve (factor smooth)~
  s(Horizon, Model, k = 4, bs = "fs")

# * See R/sensitivity/check-family.R
# ^ Note on the structure term:
# Structure * Epi_target is a fixed effect for each structure and outcome, estimated
# without pooling, because the five structures were defined before models were
# allocated to them. A random effect for structure left its variance poorly
# identified with five levels, and estimated it at or near zero, so intervals
# conditional on that variance were too narrow (R/sensitivity/check-covariates.R
# keeps the random-effect version as "structure-random").
# Sum-to-zero contrasts make each coefficient a difference from the unweighted
# average of the five structures (and of the two outcomes), so Epi_target holds
# the overall difference between deaths and cases and the structure terms how
# each structure departs from it. A structure's effect for one outcome is its
# Structure and Structure:Epi_target coefficients; the pooled effect is the equal
# average of its two outcomes, which is its Structure coefficient
# (structure_target_effects(), structure_pooled_effects()). Intervals come from
# vcov(), so they carry the covariance between coefficients.
# s(Model, Epi_target) nests models within each structure-by-outcome cell.
# Without it, a model's own difference between cases and deaths is credited to
# its structure's cell, whose interval then reflects the number of forecasts
# rather than the few models behind it (#218; discussed in #158). Each model
# sits in one structure, so the intervals on structure effects reflect the
# number of models per structure.
# + Note on the forecast week term:
# Producers chose when to forecast, and structures forecast at different times
# (R/dag-check.R; covariate balance in the Supplement), so the forecast week is
# adjusted for directly, as a fourth part of the forecast target with country,
# horizon and outcome. One effect per week and outcome, shared across countries:
# weeks are treated as unrelated, so there is no basis size to choose, and the
# cases and deaths effects are separate because their leftover weekly variation
# barely correlates. Kept out of `effects`; saved as `forecast_week`.
# = Note on the team term:
# Models from one team are clustered, as patients are within a GP practice.
# Team and model effects can only be told apart within teams that submitted
# several models (5 teams, 16 models). For the 31 single-model teams the data
# hold only their sum, split according to the estimated variances. So a model's
# effect is always reported as model + team (model_horizon_effects()), and the
# team term itself only as the within-team correlation
# (within_team_correlation()). Structure is constant within most teams, so the
# term models clustering and does not adjust for confounding by team
# (R/dag-check.R).
# ~ Note on the horizon and model terms:
# Performance is known a priori to worsen with horizon, so s(Horizon) carries
# one curve shared by all models. bs = "fs" gives each model its own curve,
# penalised (intercept and slope included) towards zero deviation from that
# curve, so a model forecasting few horizons is shrunk to the shared shape
# rather than extrapolated. Both terms use k = 4, the maximum basis for four
# horizons, so the penalty rather than the basis limits their shape. The fs
# term includes a per-model level, so there is no separate s(Model, bs = "re").
# A model's effect is its fs deviation averaged over the horizons it forecast,
# plus its s(Model, Epi_target) cells averaged over the outcomes it forecast,
# plus its team's effect (model_horizon_effects()).
# See R/sensitivity/check-horizon-spec.qmd

# --- Fitting ---
# Settings shared by every fit of the joint model, including the sensitivity
# notebooks. tw() deparses its `link` argument, so do.call passes on the value.
# `...` goes to bam(), e.g. `control`.
# Factors in fixed terms (Structure, Epi_target) are sum-to-zero coded, so each
# coefficient is a difference from the unweighted average of the levels. bam()
# takes its contrasts from options(), not an argument, and stores them in the
# fit, so predict() and the effect extractors use the same coding.
fit_wis <- function(formula, data, family_link = "log", ...) {
  old <- options(contrasts = c("contr.sum", "contr.poly"))
  on.exit(options(old))
  bam(
    formula = formula,
    data = data,
    family = do.call(tw, list(link = family_link)),
    method = "fREML",
    discrete = TRUE,
    ...
  )
}

# --- Data ---
# Forecasts as the joint model sees them. Shared by model_wis() and the
# sensitivity scripts, so every fit uses the primary's covariate week unless
# told otherwise.
model_data <- function(scoring_scale = "log",
                       covariate_date = "forecast",
                       covariate_lag_weeks = 1) {
  if (!scoring_scale %in% c("log", "natural")) {
    stop("scoring_scale must be either 'log' or 'natural'")
  }
  m.data <- process_data(scoring_scale = scoring_scale,
                         covariate_date = covariate_date,
                         covariate_lag_weeks = covariate_lag_weeks) |>
    filter(!is_hub_model(Model)) |>
    filter(!is.na(wis)) |> # drop unscored forecasts explicitly
    # complete cases on the joint model's covariates, so the univariate and
    # joint fits use the same forecasts (bam() would otherwise drop NAs per
    # formula). None missing at the target date; a few before the forecast
    # date, where a week the covariates read had a negative count
    filter(!is.na(Incidence), !is.na(Growth), !is.na(VariantPhase)) |>
    mutate(Epi_target = as.factor(epi_target),
           ForecastWeek = as.factor(forecast_date),
           Team = as.factor(model_team(Model)))
  # Incidence per 100,000 population, the units the scores are on
  # (process-score.R). Count keeps the raw weekly count for count-based
  # filters (drop_low_count()). Growth stays on counts: population cancels
  # in its ratio, apart from the +1 offset
  populations <- read_csv(here("data", "populations.csv"), show_col_types = FALSE)
  # lookup rather than join, so Location stays a factor
  m.data <- m.data |>
    mutate(population = populations$population[match(as.character(Location),
                                              populations$location)],
           Count = Incidence,
           Incidence = Incidence / population * 1e5)
  stopifnot(!anyNA(m.data$Incidence))
  # log-transform incidence if scoring on log scale, with the scores' +1 offset
  if (scoring_scale == "log") {
    m.data <- mutate(m.data, Incidence = log(Incidence + 1))
  }
  m.data
}

# --- Functional model ---
# Function: fits the joint model and univariate models, extracts random effects,
# and saves results. Takes a spec_label to archive diagnostics for comparison.
# covariate_date ("target" or "forecast") and covariate_lag_weeks set which
# week incidence, trend and variant phase describe. The primary model uses the
# week ending 8 days before the forecast date; see process_data().
# data_filter: optional function taking and returning the model data, applied
# before fitting (see R/sensitivity/check-anomalies.R).
model_wis <- function(
  scoring_scale = "log",
  family_link = "log",
  output_dir = "output",
  spec_label = NULL,
  covariate_date = "forecast",
  covariate_lag_weeks = 1,
  data_filter = NULL
) {
  # --- Data handling
  m.data <- model_data(scoring_scale, covariate_date, covariate_lag_weeks)
  # Optional subset for sensitivity fits, e.g. dropping Hub data anomalies
  if (!is.null(data_filter)) {
    m.data <- data_filter(m.data)
  }

  # --- Model fitting
  # univariate per effect
  message("--------fitting univariate models")
  m.formulas_uni <- list(
    structure = wis ~ Structure,
    epi_target = wis ~ Epi_target,
    incidence = wis ~ s(Incidence),
    growth = wis ~ s(Growth),
    location = wis ~ s(Location, bs = "re"),
    variant = wis ~ s(VariantPhase, bs = "re"),
    horizon = wis ~ s(Horizon, k = 4),
    model = wis ~ s(Model, bs = "re")
  )
  m.fit <- function(m.formula) {
    fit_wis(m.formula, m.data, family_link,
            control = gam.control(trace = TRUE))
  }
  m.fits_uni <- map(m.formulas_uni, m.fit)

  # Joint; shared RHS defined at file scope
  message("--------fitting joint model")
  m.fits_joint <- m.fit(m.formula_joint)

  # --- Output handling
  # Epi_target is a fixed parametric term, so not returned by extract_ranef.
  # Pull the Deaths-vs-Cases contrast and shape to match the random-effects
  # columns, so downstream plotting/tables treat as pseudo group_var =
  # "Epi_target". Built from the design matrix, so it does not depend on how
  # the factor is coded (sum-to-zero: one coefficient, Deaths - Cases = -2 x it).
  extract_target_effect <- function(fit, model_label) {
    levels_target <- levels(m.data$Epi_target)
    X <- predict(fit,
                 newdata = tibble(Epi_target = factor(c("Deaths", "Cases"),
                                                      levels = levels_target)),
                 type = "lpmatrix")
    bind_cols(
      tibble(group_var = "Epi_target", group = "Deaths"),
      contrast_effects(fit, list(X[1, ] - X[2, ])),
      tibble(model = model_label)
    )
  }

  # Univariate random effects (exclude smooth-only and the fixed-effect fits).
  # Structure is fixed in the univariate fit too, as in the joint model, so it
  # is read as contrasts to the average of the five like the adjusted effect
  random_effects_uni <- m.fits_uni[
    !grepl("horizon|incidence|growth|epi_target|structure", names(m.fits_uni))
  ] |>
    map(extract_ranef_terms) |>
    list_rbind() |>
    bind_rows(structure_unadjusted_effects(m.fits_uni$structure)) |>
    mutate(model = "Unadjusted") |>
    bind_rows(extract_target_effect(m.fits_uni$epi_target, "Unadjusted"))

  # Linear-predictor mean over each outcome's forecasts, for the outcome
  # contrast and the incidence and growth curves (R/utils-effects.R)
  mean_rows <- outcome_mean_rows(m.fits_joint, m.data)

  # Drop the raw interaction cells from `effects`: structure cells are fixed
  # coefficients, reported per target via `structure_by_target` and pooled by
  # structure_pooled_effects(); model cells and team effects are folded into each
  # model's effect by model_horizon_effects()
  random_effects_joint <- extract_ranef_terms(m.fits_joint) |>
    filter(!group_var %in% c("Model:Epi_target", "Team",
                             "ForecastWeek:Epi_target")) |>
    bind_rows(structure_pooled_effects(m.fits_joint)) |>
    bind_rows(model_horizon_effects(m.fits_joint)) |>
    mutate(model = "Adjusted") |>
    # Averaged over each outcome's own forecasts; see outcome_average_contrast()
    bind_rows(outcome_average_contrast(m.fits_joint, mean_rows) |>
                mutate(model = "Adjusted"))

  random_effects <- random_effects_joint |>
    bind_rows(random_effects_uni)

  # Per-target structure effects, one row per Structure x Epi_target cell.
  # Kept out of `effects` so tables that print every group_var do not double-count
  # against the pooled effect derived from the same cells.
  structure_by_target <- structure_target_effects(m.fits_joint) |>
    mutate(model = "Adjusted")

  # Model effects at horizon 1 only, the horizon every model forecast.
  # Kept out of `effects` for the same reason (supplement only).
  model_h1 <- model_horizon_effects(m.fits_joint, horizons = 1) |>
    mutate(model = "Adjusted")

  # Forecast week effects, one row per week and outcome. Kept out of
  # `effects` so tables that print every group_var do not list them
  forecast_week <- extract_ranef_terms(m.fits_joint) |>
    filter(group_var == "ForecastWeek:Epi_target") |>
    separate_wider_delim(group, ":", names = c("ForecastWeek", "Epi_target")) |>
    mutate(ForecastWeek = as.Date(ForecastWeek), model = "Adjusted")

  # Team effects, for checks only: not separable from the model's own effect in
  # single-model teams, so not shown in tables or figures
  team <- extract_ranef_terms(m.fits_joint) |>
    filter(group_var == "Team") |>
    mutate(model = "Adjusted")

  # Incidence and growth curves per outcome, relative to that outcome's
  # average forecast, on the link (log) scale
  smooths <- outcome_smooth_curves(m.fits_joint, m.data, mean_rows)

  # Extract model checks: basis dimension, pairwise concurvity, and variance
  # components for intraclass correlations
  checks <- list(
    k = k.check(m.fits_joint),
    concurvity = concurvity_estimate(m.fits_joint),
    vcomp = variance_components(m.fits_joint)
  )
  formula <- m.fits_joint$formula
  results <- list(
    data = m.data,
    effects = random_effects,
    structure_by_target = structure_by_target,
    model_h1 = model_h1,
    forecast_week = forecast_week,
    team = team,
    smooths = smooths,
    checks = checks,
    formula = formula
  )

  dir.create(here(output_dir, "plots"),
             recursive = TRUE, showWarnings = FALSE)

  saveRDS(results, here(output_dir, "results.rds"))

  # Stripped joint fit, for simulation from coef() and vcov() (e.g.
  # R/term-spread-draws.R). Local only (gitignored); the manuscript never reads it
  fit_small <- strip_fit(m.fits_joint)
  saveRDS(fit_small, here(output_dir, "fit.rds"))
  check_rows <- m.data[unique(round(seq(1, nrow(m.data), length.out = 500))), ]
  stopifnot(all.equal(predict(m.fits_joint, check_rows, type = "lpmatrix"),
                      predict(fit_small, check_rows, type = "lpmatrix"),
                      check.attributes = FALSE),
            identical(vcov(m.fits_joint), vcov(fit_small)))

  # --- Diagnostics ---
  # Observed vs fitted, residuals, and the keys to group residuals by
  # target week or forecast origin
  stopifnot(nrow(m.data) == length(m.fits_joint$y))
  rq <- quantile_residuals(m.fits_joint)
  fit_obs <- tibble::tibble(
    observed = m.fits_joint$y,
    fitted = fitted(m.fits_joint),
    linear_predictor = m.fits_joint$linear.predictors,
    resid_dev = residuals(m.fits_joint, type = "deviance"),
    resid_rq = rq$resid,
    p_zero = rq$p_zero,
    epi_target = m.data$epi_target,
    Location = m.data$Location,
    target_end_date = m.data$target_end_date,
    forecast_date = m.data$forecast_date,
    Horizon = m.data$Horizon,
    Model = m.data$Model
  )
  saveRDS(fit_obs, here(output_dir, "fit_obs.rds"))

  # appraise() plots
  p <- appraise(m.fits_joint)
  ggsave(here(output_dir, "plots", "check_joint.png"), p, dpi = 300)

  # Keep a labelled copy plus summary statistics, so this fit stays comparable
  if (!is.null(spec_label)) {
    archive_diagnostics(m.fits_joint, spec_label, scoring_scale, p,
                        resid_rq = rq$resid)
  }
}

# --- Stripped fit ---
# The joint fit without what grows with the number of forecasts: per-forecast
# slots (response, fitted values, weights) and the discretised design, none of
# which predict(newdata) or vcov() use. The model frame stays: discrete
# predict() takes factor levels from it. Formulas stored inside
# the smooths keep mgcv's construction frames (with data) as environments;
# those are reset to the global environment. Checked against the full fit in
# model_wis() before saving.
strip_fit <- function(fit) {
  per_forecast <- c("y", "fitted.values", "linear.predictors",
                    "residuals", "weights", "prior.weights", "offset", "wt",
                    "working.weights", "z", "hat", "qrx", "R", "Xd", "kd",
                    "ks", "ts", "dt", "v")
  fit[intersect(per_forecast, names(fit))] <- NULL
  reset_env <- function(x) {
    if (inherits(x, "formula")) {
      environment(x) <- globalenv()
    } else if (is.list(x) && !is.data.frame(x)) {
      a <- attributes(x)
      x <- lapply(x, reset_env)
      attributes(x) <- a
    }
    x
  }
  fit$smooth <- reset_env(fit$smooth)
  fit
}

# --- Pairwise concurvity ---
# The "estimate" measure of mgcv::concurvity(full = FALSE), the one the
# supplement reports, computed with mgcv's own formula. mgcv also computes the
# "worst" measure, which inverts each term's block and fails when one term lies
# inside another's span: each s(Model, Epi_target) cell of a model forecasting
# one outcome equals that model's level in the fs horizon term. The estimate
# needs no inversion, so it is defined for every pair.
concurvity_estimate <- function(fit) {
  X <- model.matrix(fit)
  X <- X[rowSums(is.na(X)) == 0, ]
  X <- qr.R(qr(X, tol = 0, LAPACK = FALSE))
  start <- map_int(fit$smooth, "first.para")
  stop <- map_int(fit$smooth, "last.para")
  lab <- map_chr(fit$smooth, "label")
  if (min(start) > 1) {
    start <- c(1L, start)
    stop <- c(min(start) - 1L, stop)
    lab <- c("para", lab)
  }
  m <- length(lab)
  conc <- matrix(1, m, m, dimnames = list(lab, lab))
  for (i in seq_len(m)) {
    Xi <- X[, start[i]:stop[i], drop = FALSE]
    r <- ncol(Xi)
    for (j in seq_len(m)[-i]) {
      Xj <- X[, start[j]:stop[j], drop = FALSE]
      R <- qr.R(qr(cbind(Xi, Xj), LAPACK = FALSE, tol = 0))[, -(1:r),
                                                            drop = FALSE]
      conc[i, j] <- sum(R[1:r, ]^2) / sum(R^2)
    }
  }
  conc
}

# --- Randomised quantile residuals (Dunn & Smyth 1996) ---
# Each score's percentile in the Tweedie distribution the fit predicts for it,
# as a standard normal quantile. Deviance residuals of exact zeros depend only
# on the fitted mean and form a band; here a zero takes a random
# percentile between 0 and its predicted probability of zero.
# Tweedie fits only.
quantile_residuals <- function(fit, seed = 1) {
  stopifnot(grepl("^Tweedie", fit$family$family))
  p <- fit$family$getTheta(TRUE)
  phi <- fit$sig2
  y <- fit$y
  mu <- fitted(fit)
  lower <- ptweedie_cp(y, mu, phi, p)
  upper <- ptweedie_cp(y, mu, phi, p, lower.tail = FALSE)
  p_zero <- ptweedie_cp(0, mu, phi, p)
  zero <- y == 0
  set.seed(seed)
  lower[zero] <- runif(sum(zero), 0, p_zero[zero])
  # Read each residual from the nearer tail, so extreme scores stay finite
  tiny <- .Machine$double.xmin
  low <- lower < 0.5
  resid <- numeric(length(y))
  resid[low] <- qnorm(pmax(lower[low], tiny))
  resid[!low] <- qnorm(pmax(upper[!low], tiny), lower.tail = FALSE)
  list(resid = resid, p_zero = p_zero)
}

# Tweedie distribution function (1 < p < 2) as a compound Poisson-gamma:
# N ~ Poisson(lambda) gamma-distributed jumps, so
# P(Y <= y) = P(N = 0) + sum_n P(N = n) P(Gamma(n alpha, scale) <= y).
# tweedie::ptweedie() is too slow, and fails, on the natural-scale scores;
# this matches it to 1e-5 and returns the upper tail directly.
ptweedie_cp <- function(y, mu, phi, p, lower.tail = TRUE) {
  lambda <- mu^(2 - p) / (phi * (2 - p))
  alpha <- (2 - p) / (p - 1)
  scale <- phi * (p - 1) * mu^(p - 1)
  n_max <- qpois(1 - 1e-15, max(lambda)) + 10
  out <- if (lower.tail) dpois(0, lambda) else numeric(length(mu))
  for (n in seq_len(n_max)) {
    out <- out + dpois(n, lambda) *
      pgamma(y, shape = n * alpha, scale = scale, lower.tail = lower.tail)
  }
  out
}

# --- More diagnostics ---
# Archive under a stable label to compare successive model specs
# Appends to output/diagnostics/fit-summary.csv
archive_diagnostics <- function(fit, spec_label, scoring_scale, plot,
                                resid_rq = NULL,
                                dir = here("output", "diagnostics")) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  ggsave(file.path(dir, paste0(spec_label, "_", scoring_scale, "_check.png")),
         plot, dpi = 300)

  # Get deviance (rather than raw) residuals for comparison across families
  r <- residuals(fit, type = "deviance")
  r <- r[is.finite(r)]
  centred <- r - mean(r)
  # Population (biased) moment estimates
  m2 <- mean(centred^2)
  # Same moments of the randomised quantile residuals, when given
  rq_moments <- c(skew = NA_real_, kurtosis = NA_real_)
  if (!is.null(resid_rq)) {
    q <- resid_rq[is.finite(resid_rq)] - mean(resid_rq[is.finite(resid_rq)])
    rq_moments <- c(skew = mean(q^3) / mean(q^2)^(3 / 2),
                    kurtosis = mean(q^4) / mean(q^2)^2)
  }
  row <- tibble::tibble(
    spec_label = spec_label,
    scale = scoring_scale,
    family = fit$family$family,
    link = fit$family$link,
    formula = paste(deparse(formula(fit)), collapse = " "),
    n = length(fit$y),
    aic = AIC(fit),
    dev_expl = summary(fit)$dev.expl,
    resid_skew = mean(centred^3) / m2^(3 / 2),
    resid_kurtosis = mean(centred^4) / m2^2,
    rq_skew = rq_moments[["skew"]],
    rq_kurtosis = rq_moments[["kurtosis"]],
    fitted_on = as.character(Sys.Date())
  )

  path <- file.path(dir, "fit-summary.csv")
  summary_table <- mutate(row, across(everything(), as.character))
  if (file.exists(path)) {
    summary_table <- read_csv(path, show_col_types = FALSE) |>
      # coerce so a previously-written column type can't block
      mutate(across(everything(), as.character)) |>
      filter(!(spec_label == row$spec_label & scale == row$scale)) |>
      bind_rows(summary_table)
  }
  write_csv(summary_table, path)
  invisible(row)
}

# --- Variance components ---
# What an intraclass correlation (ICC) table needs, on the log-link scale:
#   - sd: gam.vcomp() standard deviations with 95% intervals, one row per
#     penalty (random effects have one; the fs horizon term has three)
#   - term_var: variance of each term's contribution to the linear predictor,
#     within each outcome so that a smooth's level shift does not count. Gives
#     the fs horizon term a single variance, which it has no component for
#   - var_dist: Tweedie variance on the log scale, ln(1 + phi * mu^(p - 2)) at
#     the mean fitted value (Nakagawa et al. 2017, latent-scale ICC)
#   - term_sd_levels: SD of each term's contribution with each distinct value
#     of the term counted once (term_sd_levels())
#   - team: correlation between the effects of two models from one team
#     (within_team_correlation()), for fits with a team term
#   - shares, vpc: additive shares of variance in log expected LWIS plus the
#     residual, and the variance partition coefficient for individual models
#     (variance_shares())
variance_components <- function(fit) {
  vc <- gam.vcomp(fit, rescale = FALSE)
  vc <- if (is.list(vc)) vc$vc else vc
  sd <- tibble(term = rownames(vc), sd = vc[, "std.dev"],
               lower = vc[, "lower"], upper = vc[, "upper"])
  terms <- predict(fit, type = "terms")
  outcome <- fit$model$Epi_target
  term_var <- colnames(terms) |>
    set_names() |>
    map_dbl(\(term) {
      x <- terms[, term]
      sum(tapply(x, outcome, \(v) sum((v - mean(v))^2))) / (length(x) - 1)
    })
  p <- fit$family$getTheta(TRUE)
  phi <- fit$sig2
  mu <- mean(fitted(fit))
  shares <- variance_shares(fit, terms)
  list(sd = sd,
       term_var = term_var,
       tweedie = c(p = p, phi = phi, mu = mu),
       var_dist = log(1 + phi * mu^(p - 2)),
       term_sd_levels = term_sd_levels(fit, terms),
       team = within_team_correlation(fit),
       shares = shares$shares,
       vpc = shares$vpc)
}

# Share of the variance in a forecast's log expected LWIS from each group of
# terms, plus the residual, weighting each forecast equally. Terms are grouped
# into components (individual model = model by outcome + model horizon curve +
# team). Each component's share is cov(component, total) / (var(total) +
# residual variance), so the shares add to exactly 1 even though components
# covary (for example through which targets each model chose); a share can be
# negative. Within an outcome each component is centred on that outcome's
# mean; with both outcomes, the difference between the outcome means is the
# Outcome component. The residual is the latent-scale Tweedie variance,
# ln(1 + phi * mu^(p - 2)) at the mean fitted value of the rows in question
# (Nakagawa et al. 2017), as var_dist.
#
# The variance partition coefficient (VPC) is the share of the variance left
# once the target is accounted for that comes from which model made the
# forecast: var(individual model) / (var(individual model) + residual), and
# with model structure added to the individual model.
#
# Returns shares (outcome: Cases, Deaths or All; component; variance;
# covariance with the total; share) and vpc (outcome; model;
# model_structure).
variance_shares <- function(fit, terms = predict(fit, type = "terms")) {
  term <- colnames(terms)
  component <- case_when(
    grepl("Model|Team", term) ~ "Individual model",
    grepl("Structure", term) ~ "Model structure",
    term == "s(Horizon)" ~ "Horizon",
    term == "s(Location)" ~ "Country",
    grepl("ForecastWeek", term) ~ "Forecast week",
    startsWith(term, "s(Incidence)") ~ "Incidence",
    startsWith(term, "s(Growth)") ~ "Growth",
    term == "s(VariantPhase)" ~ "Variant phase",
    term == "Epi_target" ~ "Outcome"
  )
  if (anyNA(component)) {
    stop("variance_shares(): no component for ",
         paste(term[is.na(component)], collapse = ", "))
  }
  x <- sapply(set_names(unique(component)),
              \(k) rowSums(terms[, component == k, drop = FALSE]))
  for (k in setdiff(c("Outcome", "Individual model", "Model structure"),
                    colnames(x))) {
    x <- cbind(x, matrix(0, nrow(x), 1, dimnames = list(NULL, k)))
  }
  total <- rowSums(x)
  lp <- fit$linear.predictors
  stopifnot(max(abs((total - mean(total)) - (lp - mean(lp)))) < 1e-6)
  outcome <- fit$model$Epi_target
  mu <- fitted(fit)
  p <- fit$family$getTheta(TRUE)
  phi <- fit$sig2

  one <- function(rows, label) {
    o <- droplevels(outcome[rows])
    xs <- x[rows, , drop = FALSE]
    tot <- total[rows]
    within <- apply(xs, 2, \(v) v - ave(v, o))
    within[, "Outcome"] <- ave(tot, o) - mean(tot)
    resid <- log(1 + phi * mean(mu[rows])^(p - 2))
    denom <- var(tot) + resid
    shares <- tibble(outcome = label, component = colnames(within),
                     variance = apply(within, 2, var),
                     covariance = apply(within, 2, \(v) cov(v, tot))) |>
      filter(variance > 0) |>
      bind_rows(tibble(outcome = label, component = "Residual",
                       variance = resid, covariance = resid)) |>
      mutate(share = covariance / denom)
    stopifnot(abs(sum(shares$share) - 1) < 1e-8)
    var_model <- var(within[, "Individual model"])
    var_both <- var(within[, "Individual model"] + within[, "Model structure"])
    list(shares = shares,
         vpc = tibble(outcome = label,
                      model = var_model / (var_model + resid),
                      model_structure = var_both / (var_both + resid)))
  }
  parts <- c(list(one(seq_along(total), "All")),
             lapply(levels(outcome),
                    \(l) one(which(outcome == l), l)))
  list(shares = bind_rows(map(parts, "shares")),
       vpc = bind_rows(map(parts, "vpc")))
}

# Spread of each term with each distinct value counted once: the SD of the
# term's contribution to the linear predictor over the distinct values at
# which the term varies (Gelman 2005, finite-population SD, extended to
# continuous terms). Unlike term_var, a value used by many forecasts counts
# no more than one used by few. Terms that vary by outcome are reported within
# each outcome (`outcome`), as term_var is. Structure and individual models
# are also reported as one value each, averaged over cells as
# structure_pooled_effects() (outcomes equally) and model_horizon_effects()
# (each horizon and outcome the model forecast) do; `outcome` is NA there and
# for terms that do not vary by outcome. Returns term, outcome, sd,
# n_distinct.
term_sd_levels <- function(fit, terms = predict(fit, type = "terms")) {
  mf <- fit$model
  specs <- term_sd_specs(mf, colnames(terms))
  # One row per distinct value of the term's grouping columns; the term's
  # contribution must be constant within each
  cells <- imap(specs, \(spec, term) {
    d <- as_tibble(mf[spec$by]) |>
      mutate(across(everything(), as.character),
             value = rowSums(terms[, spec$cols, drop = FALSE])) |>
      group_by(across(all_of(spec$by))) |>
      summarise(range = diff(range(value)), value = first(value),
                .groups = "drop")
    stopifnot(max(d$range) < 1e-8)
    select(d, -range)
  })
  term_sd_summarise(cells) |>
    select(term, outcome, sd, n_distinct)
}

# Terms term_sd_levels() reports, as the columns of predict(type = "terms")
# each sums (`cols`) and the data columns whose distinct values it varies over
# (`by`). `mf`: the model data; `term_names`: the fit's term labels.
term_sd_specs <- function(mf, term_names) {
  outcomes <- levels(mf$Epi_target)
  by_outcome <- \(stem) paste0(stem, ":Epi_target", outcomes)
  # Incidence and growth take one value per location, forecast week and outcome,
  # and per horizon too when measured in the target week
  # (covariate_date = "target")
  covariate_by <- c("Location", "ForecastWeek", "Epi_target")
  if (nrow(distinct(mf[c(covariate_by, "Incidence", "Growth")])) >
        nrow(distinct(mf[covariate_by]))) {
    covariate_by <- c(covariate_by, "Horizon")
  }
  specs <- list(
    Structure = list(cols = c("Structure", "Structure:Epi_target"),
                     by = c("Structure", "Epi_target")),
    # includes the model's team, which is constant within a model
    Model = list(cols = c("s(Epi_target,Model)", "s(Horizon,Model)",
                          intersect("s(Team)", term_names)),
                 by = c("Model", "Epi_target", "Horizon")),
    "s(Epi_target,ForecastWeek)" = list(cols = "s(Epi_target,ForecastWeek)",
                                        by = c("ForecastWeek", "Epi_target")),
    "s(Incidence)" = list(cols = by_outcome("s(Incidence)"),
                          by = covariate_by),
    "s(Growth)" = list(cols = by_outcome("s(Growth)"),
                       by = covariate_by),
    "s(Location)" = list(cols = "s(Location)", by = "Location"),
    "s(VariantPhase)" = list(cols = "s(VariantPhase)", by = "VariantPhase"),
    "s(Horizon)" = list(cols = "s(Horizon)", by = "Horizon")
  )
  stopifnot(all(unlist(map(specs, "cols")) %in% term_names))
  specs
}

# SD of each term's values from term_sd_levels() cells: a list, named by term,
# of tibbles with the term's `by` columns and `value`, one row per distinct
# value. Also used per simulation draw (R/term-spread-draws.R).
term_sd_summarise <- function(cells) {
  spread <- \(d, term) {
    if ("Epi_target" %in% names(d)) {
      d |>
        group_by(outcome = Epi_target) |>
        summarise(term = term, sd = sd(value), n_distinct = n(),
                  .groups = "drop")
    } else {
      tibble(term = term, outcome = NA_character_, sd = sd(d$value),
             n_distinct = nrow(d))
    }
  }
  # One value per structure and per model, averaged over its cells
  pooled <- list(
    Structure = cells$Structure |>
      group_by(Structure) |>
      summarise(value = mean(value)),
    Model = cells$Model |>
      group_by(Model) |>
      summarise(value = mean(value))
  )
  bind_rows(unname(c(imap(cells, spread), imap(pooled, spread))))
}

# --- Within-team correlation ---
# Correlation between the effects of two models from the same team, each
# forecasting every horizon and both outcomes: the share of the between-model
# variance that models from one team have in common,
#   team variance / (team variance + variance of a model's own effect).
# A model's own effect is as model_horizon_effects() reports it: its horizon
# curve averaged over horizons plus the average of its two outcome effects, so
# its variance comes from both terms, at the fitted smoothing parameters, with
# the s(Model, Epi_target) variance halved by averaging two outcomes.
# `outcome_term_only` is the simpler team / (team + s(Model, Epi_target)), which
# ignores the averaging and the level in the horizon curve.
# The interval is from the covariance of the log smoothing parameters, by the
# delta method on the logit scale (the dispersion cancels).
# `empirical` is a check: variance of the fitted team effects over that of the
# model + team effects, across models in teams with several models. Five teams,
# so a rough one.
within_team_correlation <- function(fit, ci_level = 0.95) {
  team <- keep(fit$smooth, \(s) identical(s$term, "Team"))
  if (length(team) == 0) return(NULL)
  team <- team[[1]]
  mo <- keep(fit$smooth, \(s) inherits(s, "random.effect") &&
               setequal(s$term, c("Model", "Epi_target")))[[1]]
  fs <- keep(fit$smooth, \(s) inherits(s, "fs.interaction"))[[1]]

  # Variance, over the dispersion, of the mean row of each term for one model,
  # per penalty. Each penalty is a multiple of the identity on the coefficients
  # it covers, so coefficients are independent with variance 1 / (sp * S_ii)
  grid <- expand_grid(
    Model = factor(levels(fit$model$Model)[1], levels(fit$model$Model)),
    Horizon = sort(unique(fit$model$Horizon)),
    Epi_target = factor(levels(fit$model$Epi_target),
                        levels(fit$model$Epi_target))
  )
  penalty_var <- function(s) {
    row <- colMeans(PredictMat(s, grid))
    sp <- fit$sp[s$first.sp:s$last.sp]
    map2_dbl(s$S, sp, \(S, lambda) {
      stopifnot(sum(abs(S)) - sum(abs(diag(S))) < 1e-8)
      on <- diag(S) > 0
      sum(row[on]^2 / (lambda * diag(S)[on]))
    })
  }
  v_team <- 1 / fit$sp[team$first.sp]
  v_own <- c(penalty_var(mo), penalty_var(fs))
  logit <- unname(log(v_team / sum(v_own)))

  # d logit / d log(sp): -1 for team, the share of own variance for the others
  grad <- numeric(length(fit$sp))
  grad[team$first.sp] <- -1
  grad[c(mo$first.sp, fs$first.sp:fs$last.sp)] <- v_own / sum(v_own)
  # Hessian of the REML criterion in log(sp), then log(dispersion) if estimated
  H <- fit$outer.info$hess
  if (nrow(H) == length(grad) + 1) grad <- c(grad, 0)
  stopifnot(nrow(H) == length(grad))
  # As gam.vcomp() does, drop directions in which the criterion is flat: a
  # smoothing parameter at its boundary, whose variance is effectively zero and
  # contributes nothing to v_own, makes the Hessian singular
  eig <- eigen(H, symmetric = TRUE)
  keep_eig <- eig$values > max(eig$values) * .Machine$double.eps^0.75
  stopifnot(any(keep_eig))
  se <- sqrt(sum(drop(crossprod(eig$vectors[, keep_eig, drop = FALSE], grad))^2 /
                   eig$values[keep_eig]))
  mult <- stats::qnorm(1 - (1 - ci_level) / 2)

  # Fitted effects in teams with several models
  models <- model_horizon_effects(fit, digits = 10) |>
    mutate(team = model_team(group)) |>
    filter(n() > 1, .by = team)
  team_effect <- extract_ranef_terms(fit, digits = 10) |>
    filter(group_var == "Team") |>
    with(setNames(value, group))

  scale <- fit$sig2
  list(
    estimate = plogis(logit),
    lower = plogis(logit - mult * se),
    upper = plogis(logit + mult * se),
    sd_team = sqrt(scale * unname(v_team)),
    sd_model = sqrt(scale * sum(v_own)),
    outcome_term_only = unname(v_team / (v_team + 1 / fit$sp[mo$first.sp])),
    empirical = var(team_effect[models$team]) / var(models$value),
    n_teams = n_distinct(models$team),
    n_models = nrow(models)
  )
}
