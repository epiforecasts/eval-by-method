# Aim: test the predictive validity of adjusted model effects, by using them as
# out-of-sample ensemble weights and comparing against equal, crude and pairwise
# relative weights. Plan: attic/plan-adjusted-weights.qmd
#
# Sourcing defines functions and settings only; run_adjusted_weights() runs the
# rolling-origin analysis. Effects are cached per forecast date, so a stopped
# run resumes where it left off. The cache folder is named by a fingerprint of
# the data and code behind the effects (aw_fingerprint()), so a change to either
# starts a new folder rather than reusing old effects.
#
# Smoke test, two forecast dates; writes scores-test.csv, not scores.csv:
#   source(here::here("R", "extension-adjusted-weights.R"))
#   smoke <- run_adjusted_weights(test_dates = aw_test_dates(aw_model_data())[1:2])
#   summarise_adjusted_weights(smoke)
#
# First six months of Hub data; writes scores-first-6-months.csv:
#   dates <- aw_test_dates(aw_model_data(), months_of_data = 6)
#   run_adjusted_weights(test_dates = dates, label = "first-6-months")
library(here)
library(dplyr)
library(tidyr)
library(purrr)
library(readr)
library(lubridate)
library(scoringutils)
# m.formula_joint, fit_wis() and model_data(); sourcing fits nothing
source(here("R", "analysis-model.R"))
# get_forecasts()
source(here("R", "utils-data.R"))

# --- Settings ---------------------------------------------------------------
aw.burn_in_weeks <- 8
aw.baseline <- "EuroCOVIDhub-baseline"
aw.output_dir <- here("output", "extension", "adjusted-weights")
aw.outcomes <- c(Cases = "case", Deaths = "death")

# --- Data -------------------------------------------------------------------
# Scores and covariates as the primary model sees them: LWIS, covariates in the
# week ending 8 days before the forecast date, so known in real time
aw_model_data <- function() {
  m.data <- model_data(scoring_scale = "log")
  stopifnot(all(c("target_end_date", "forecast_date", "epi_target") %in%
                  names(m.data)))
  m.data
}

# Models eligible for an ensemble: those in the primary GAMM, with their
# structure and team
aw_models <- function(m.data) {
  m.data |>
    distinct(Model = as.character(Model),
             Structure = as.character(Structure),
             Team = as.character(Team))
}

# Forecast dates scored out of sample: all dates after the burn-in, or only
# those in the first `months_of_data` months of the Hub (burn-in included)
aw_test_dates <- function(m.data, months_of_data = Inf) {
  dates <- sort(unique(m.data$forecast_date))
  test_dates <- dates[dates >= min(dates) + weeks(aw.burn_in_weeks)]
  if (is.finite(months_of_data)) {
    test_dates <- test_dates[test_dates < min(dates) %m+% months(months_of_data)]
  }
  test_dates
}

# Training data at forecast date t: only forecasts whose target week ended
# before t, so every training score was observable at t. Unused factor levels
# dropped so bam() does not fit empty levels, except for VariantPhase: the first
# four dates have only Alpha in training, and bam() fails on a one-level factor.
# Empty VariantPhase levels are estimated at 0 and do not enter the weights
aw_training <- function(m.data, t) {
  m.data |>
    filter(target_end_date < t) |>
    mutate(Structure = as.factor(Structure)) |>
    droplevels(except = which(names(m.data) == "VariantPhase"))
}

# --- Adjusted effects -------------------------------------------------------
# Coefficient indices of the smooth terms that match `pred`
aw_block_cols <- function(fit, pred) {
  keep(fit$smooth, pred) |>
    map(\(s) s$first.para:s$last.para) |>
    unlist()
}

# Model-side linear predictor, eta, for each model and outcome: structure-by-
# outcome fixed effect + team effect + model-by-outcome effect + the model's
# horizon deviation, averaged over horizons 1 to 4. One value per model and
# outcome, so weights are the same at every horizon.
# Terms shared by all models (intercept, outcome, horizon curve, target
# covariates) are left out: they cancel when weights are normalised within a
# target. Models, teams or structures absent from the training fit get 0 for
# that term, so a new model falls back to its structure (and team) effect.
aw_adjusted_eta <- function(fit, models) {
  levs <- map(c("Model", "Team", "Structure", "Epi_target"),
              \(v) levels(fit$model[[v]])) |>
    set_names(c("Model", "Team", "Structure", "Epi_target"))

  grid <- models |>
    cross_join(tibble(Epi_target = levs$Epi_target)) |>
    cross_join(tibble(Horizon = 1:4)) |>
    mutate(in_fit = Model %in% levs$Model,
           team_in_fit = Team %in% levs$Team,
           structure_in_fit = Structure %in% levs$Structure)

  # Placeholder levels for terms that are zeroed below; target covariates at
  # an arbitrary fitted row, as their columns are dropped
  ref <- fit$model[1, ]
  newdata <- grid |>
    transmute(
      Model = factor(if_else(in_fit, Model, levs$Model[1]), levs$Model),
      Team = factor(if_else(team_in_fit, Team, levs$Team[1]), levs$Team),
      Structure = factor(if_else(structure_in_fit, Structure,
                                 levs$Structure[1]), levs$Structure),
      Epi_target = factor(Epi_target, levs$Epi_target),
      Horizon = Horizon,
      Incidence = ref$Incidence,
      Growth = ref$Growth,
      Location = ref$Location,
      VariantPhase = ref$VariantPhase,
      ForecastWeek = ref$ForecastWeek
    )
  X <- predict(fit, newdata = newdata, type = "lpmatrix")

  # Model-side columns
  cols_model <- c(
    aw_block_cols(fit, \(s) inherits(s, "fs.interaction")),
    aw_block_cols(fit, \(s) inherits(s, "random.effect") &&
                    identical(sort(all.vars(s$form)), c("Epi_target", "Model")))
  )
  cols_team <- aw_block_cols(fit, \(s) inherits(s, "random.effect") &&
                               identical(all.vars(s$form), "Team"))
  cols_structure <- which(grepl("^Structure", names(coef(fit))))
  stopifnot(length(cols_model) > 0, length(cols_team) > 0,
            length(cols_structure) > 0)

  # Keep model-side columns only; zero terms a model has no fitted level for
  X[, -c(cols_model, cols_team, cols_structure)] <- 0
  X[!grid$in_fit, cols_model] <- 0
  X[!grid$team_in_fit, cols_team] <- 0
  X[!grid$structure_in_fit, cols_structure] <- 0

  grid |>
    mutate(eta = as.numeric(X %*% coef(fit))) |>
    group_by(Model, Epi_target) |>
    summarise(eta = mean(eta), .groups = "drop") |>
    mutate(method = "adjusted")
}

# --- Crude and pairwise relative effects ------------------------------------
# On the same log scale as eta, so that exp(-eta) is an inverse score.
# Models with no training scores for an outcome take the adjusted fallback:
# their adjusted eta relative to the mean adjusted eta of models that have
# scores, added to the mean eta of those models on this method's scale
aw_fill_new <- function(eta, models, adjusted) {
  models |>
    select(Model) |>
    cross_join(tibble(Epi_target = names(aw.outcomes))) |>
    left_join(eta, by = c("Model", "Epi_target")) |>
    left_join(select(adjusted, Model, Epi_target, eta_adjusted = eta),
              by = c("Model", "Epi_target")) |>
    group_by(Epi_target) |>
    mutate(
      has_history = !is.na(eta),
      eta = coalesce(eta,
                     mean(eta[has_history]) + eta_adjusted -
                       mean(eta_adjusted[has_history]))
    ) |>
    ungroup() |>
    select(Model, Epi_target, eta)
}

# Crude: log of each model's mean training LWIS, per outcome
aw_crude_eta <- function(train, models, adjusted) {
  train |>
    group_by(Model = as.character(Model),
             Epi_target = as.character(Epi_target)) |>
    summarise(eta = log(mean(wis)), .groups = "drop") |>
    aw_fill_new(models, adjusted) |>
    mutate(method = "crude")
}

# Pairwise relative skill on training LWIS, one tournament per outcome, with
# the Hub baseline taking part and as the scale (as relative_lwis() in
# R/plot-model-results.R). Targets the baseline did not forecast are dropped
aw_relative_eta <- function(train, baseline_scores, models, adjusted) {
  keys <- c("epi_target", "Location", "forecast_date", "Horizon")
  input <- train |>
    transmute(epi_target, Location = as.character(Location), forecast_date,
              Horizon, model = as.character(Model), wis)
  reference <- baseline_scores |>
    semi_join(input, by = keys)
  input <- input |>
    semi_join(reference, by = keys) |>
    bind_rows(reference)

  split(input, input$epi_target) |>
    map(\(x) {
      scores <- scoringutils:::new_scores(data.table::as.data.table(x),
                                          metrics = "wis")
      get_pairwise_comparisons(scores, baseline = aw.baseline) |>
        as_tibble() |>
        distinct(Model = model, relative_wis = wis_scaled_relative_skill)
    }) |>
    list_rbind(names_to = "Epi_target") |>
    filter(Model != aw.baseline) |>
    transmute(Model, Epi_target, eta = log(relative_wis)) |>
    aw_fill_new(models, adjusted) |>
    mutate(method = "relative")
}

# Hub baseline LWIS on every target, keyed as in the model data
aw_baseline_scores <- function() {
  imap(aw.outcomes, \(x, outcome) {
    read_csv(here("data", paste0("scores-raw-", x, ".csv")),
             show_col_types = FALSE) |>
      mutate(epi_target = outcome)
  }) |>
    list_rbind() |>
    filter(model == aw.baseline, scale == "log", !is.na(wis)) |>
    transmute(epi_target, Location = location, forecast_date,
              Horizon = horizon, model, wis)
}

# --- Effects at one forecast date, cached -----------------------------------
# Fingerprint of everything the cached effects depend on: model data, baseline
# scores, formula, the functions that make the effects, and package versions.
# Functions are compared as code without comments
aw_fingerprint <- function(m.data, models, baseline_scores) {
  code <- list(fit_wis, aw_training, aw_block_cols, aw_adjusted_eta,
               aw_fill_new, aw_crude_eta, aw_relative_eta, aw_estimate) |>
    map(\(f) deparse(f, control = c("keepNA", "keepInteger")))
  rlang::hash(list(
    m.data, models, baseline_scores, deparse(m.formula_joint), code,
    aw.baseline, aw.outcomes,
    as.character(packageVersion("mgcv")),
    as.character(packageVersion("scoringutils"))
  ))
}

# Adjusted, crude and relative effects from the training data at t
aw_estimate <- function(t, m.data, models, baseline_scores) {
  train <- aw_training(m.data, t)
  # Keep the empty VariantPhase levels aw_training() left in
  fit <- fit_wis(m.formula_joint, train, drop.unused.levels = FALSE)
  adjusted <- aw_adjusted_eta(fit, models)
  bind_rows(
    adjusted,
    aw_crude_eta(train, models, adjusted),
    aw_relative_eta(train, baseline_scores, models, adjusted)
  ) |>
    mutate(forecast_date = t, n_train = nrow(train))
}

# Read the effects at t from `cache_dir`, or estimate and save them. Saved
# under a temporary name then renamed, so a crash cannot leave a partial file
aw_effects <- function(t, m.data, models, baseline_scores, cache_dir) {
  path <- file.path(cache_dir, paste0(t, ".rds"))
  if (file.exists(path)) {
    return(read_rds(path))
  }
  message(format(Sys.time(), "%H:%M:%S"), " Fitting forecast date ", t)
  effects <- aw_estimate(t, m.data, models, baseline_scores)
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  write_rds(effects, paste0(path, ".tmp"))
  file.rename(paste0(path, ".tmp"), path)
  effects
}

# --- Ensembles --------------------------------------------------------------
# Weighted median without interpolation: the lowest value at which cumulative
# normalised weight reaches 0.5
weighted_median <- function(x, w) {
  o <- order(x)
  cw <- cumsum(w[o]) / sum(w)
  x[o][which(cw >= 0.5 - 1e-12)[1]]
}

# Component forecasts at forecast date t, for eligible models, both outcomes.
# Forecasts without all 23 quantiles are dropped, as in the primary GAMM, where
# they have no score: a model missing at one quantile changes the weights there,
# and the ensemble's quantiles can cross
aw_components <- function(forecasts, t, models) {
  forecasts |>
    filter(forecast_date == t, model %in% models$Model) |>
    group_by(model, epi_target, location, horizon) |>
    filter(n_distinct(quantile) == 23) |>
    ungroup()
}

# Component forecasts with each trained weighting. Weights exp(-eta) are
# normalised within each target and quantile, across the models that forecast it
aw_weighted <- function(components, effects) {
  components |>
    inner_join(select(effects, Model, Epi_target, method, eta),
               by = c("model" = "Model", "epi_target" = "Epi_target"),
               relationship = "many-to-many") |>
    group_by(method, epi_target, location, horizon, target_end_date,
             quantile) |>
    mutate(w = exp(-eta) / sum(exp(-eta))) |>
    ungroup()
}

# One weight per model, target and method. Weights are the same at every
# quantile, as every model gives all quantiles, so the median's are kept
aw_target_weights <- function(weighted) {
  weighted |>
    filter(quantile == 0.5) |>
    select(method, epi_target, location, forecast_date, horizon, model, w)
}

# Ensembles at one forecast date. The equal median uses stats::median, as the
# Hub ensemble does; weighted medians use weighted_median()
aw_ensembles <- function(components, weighted) {
  keys <- c("epi_target", "location", "forecast_date", "horizon",
            "target_end_date", "quantile")
  equal <- components |>
    group_by(across(all_of(keys))) |>
    summarise(`equal-median` = median(prediction),
              `equal-mean` = mean(prediction),
              .groups = "drop") |>
    pivot_longer(c(`equal-median`, `equal-mean`), names_to = "model",
                 values_to = "prediction")
  trained <- weighted |>
    group_by(across(all_of(c("method", keys)))) |>
    summarise(mean = sum(w * prediction),
              median = weighted_median(prediction, w),
              .groups = "drop") |>
    pivot_longer(c(mean, median), names_to = "combination",
                 values_to = "prediction") |>
    mutate(model = paste(method, combination, sep = "-")) |>
    select(-method, -combination)

  bind_rows(equal, trained)
}

# --- Scoring ----------------------------------------------------------------
# LWIS of each ensemble, as in R/process-score.R: per 100,000 population, then
# log(x + 1). score() only warns when a metric fails, so stop on missing scores
aw_score <- function(ensembles) {
  pop <- read_csv(here("data", "populations.csv"), show_col_types = FALSE) |>
    rename(pop = population)
  obs <- imap(aw.outcomes, \(x, outcome) {
    read_csv(here("data", paste0("observed-", x, ".csv")),
             show_col_types = FALSE) |>
      transmute(epi_target = outcome, location, target_end_date, observed)
  }) |>
    list_rbind()

  scores <- ensembles |>
    left_join(obs, by = c("epi_target", "location", "target_end_date")) |>
    left_join(pop, by = "location") |>
    filter(!is.na(observed)) |>
    mutate(observed = log(observed / pop * 1e5 + 1),
           prediction = log(prediction / pop * 1e5 + 1),
           quantile = round(quantile, 3)) |>
    select(-pop) |>
    as_forecast_quantile(predicted = "prediction",
                         quantile_level = "quantile") |>
    score(metrics = list(wis = wis)) |>
    as_tibble()
  stopifnot("wis" %in% names(scores), !anyNA(scores$wis))
  scores
}

# --- Run --------------------------------------------------------------------
# Runs the given forecast dates (default all) and returns the ensemble scores.
# A full run writes scores.csv and weights.rds; a run on chosen dates writes
# scores-<label>.csv and weights-<label>.rds, so it cannot replace a full run
run_adjusted_weights <- function(test_dates = NULL, label = "test") {
  m.data <- aw_model_data()
  models <- aw_models(m.data)
  baseline_scores <- aw_baseline_scores()
  suffix <- if (is.null(test_dates)) "" else paste0("-", label)
  if (is.null(test_dates)) {
    test_dates <- aw_test_dates(m.data)
  }
  cache_dir <- file.path(aw.output_dir, "effects",
                         aw_fingerprint(m.data, models, baseline_scores))
  message("Effects cache: ", cache_dir)
  forecasts <- imap(aw.outcomes, \(x, outcome) {
    get_forecasts(data_type = x) |>
      mutate(epi_target = outcome)
  }) |>
    list_rbind()

  runs <- map(test_dates, \(t) {
    effects <- aw_effects(t, m.data, models, baseline_scores, cache_dir)
    components <- aw_components(forecasts, t, models)
    weighted <- aw_weighted(components, effects)
    list(scores = aw_score(aw_ensembles(components, weighted)),
         weights = aw_target_weights(weighted))
  })
  scores <- list_rbind(map(runs, "scores"))
  weights <- list_rbind(map(runs, "weights"))

  write_csv(scores, file.path(aw.output_dir, paste0("scores", suffix, ".csv")))
  write_rds(weights, file.path(aw.output_dir, paste0("weights", suffix, ".rds")),
            compress = "gz")
  scores
}

# --- Summary ----------------------------------------------------------------
# Ratio of mean LWIS to the equal median, on targets every ensemble forecast.
# Point ratios only. `by` adds grouping, e.g. "epi_target" or "horizon"
summarise_adjusted_weights <- function(scores, by = NULL) {
  keys <- c("epi_target", "location", "forecast_date", "horizon")
  n_models <- n_distinct(scores$model)
  scores |>
    group_by(across(all_of(keys))) |>
    filter(n_distinct(model) == n_models) |>
    group_by(across(all_of(c("model", by)))) |>
    summarise(lwis = mean(wis), n = n(), .groups = "drop") |>
    group_by(across(all_of(by))) |>
    mutate(ratio = lwis / lwis[model == "equal-median"]) |>
    ungroup() |>
    arrange(across(all_of(by)), ratio)
}
