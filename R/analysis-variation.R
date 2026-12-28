# Aim: variation in forecast performance between and within the terms of the
# primary fit, in three analyses of the saved fit and the model data:
#
#   1. Spread of each term: the finite-population SD of every term of the
#      adjusted model, with intervals, for the ANOVA graph (Gelman 2005).
#   2. Target mix between models: which features of the forecast target made
#      some models' targets harder than others'.
#   3. Variance between models: how much of the variation between individual
#      models is explained by the targets they forecast, then by their
#      structure (proportional change in variance, PCV).
#   4. Expected difficulty by forecast week: how hard each week was for an
#      average model forecasting every country and horizon.
#   5. Differences between pairs of models: how much two models differ on the
#      targets both forecast, by whether they share a participant or structure.
#      From observed scores, with no fit; computed on render, no driver.
#
# Sourcing only DEFINES functions; call a driver to write an output (all under
# output/log/, committed):
#   run_term_spread()       -> term-spread-draws.rds
#   run_target_terms()      -> target-difficulty-terms.rds
#   run_pcv()               -> model-variance-pcv.rds
#   run_weekly_difficulty() -> weekly-difficulty.rds
# All read output/log/fit.rds (local only, written by model_wis()) and
# output/log/results.rds, so run model_wis("log") first. run_pcv() also needs
# model_total_effects(), so source R/plot-model-results.R before calling it.
# R/sensitivity/run-refits.R runs them as steps.
#
# The SD of a set of effects has no closed-form interval, so each is computed
# once per draw of the coefficients from their posterior (mgcv::rmvn() with
# coef() and vcov() of the saved fit).
library(here)
library(dplyr)
library(purrr)
library(tidyr)
library(tibble)
library(mgcv)
source(here("R", "analysis-model.R"))

# --- Shared ---
# Coefficient columns of each term label in predict(type = "terms")
term_columns <- function(fit) {
  smooth_cols <- set_names(map(fit$smooth, \(s) s$first.para:s$last.para),
                           map_chr(fit$smooth, "label"))
  p_labels <- attr(fit$pterms, "term.labels")
  param_cols <- set_names(map(seq_along(p_labels),
                              \(i) which(fit$assign == i)), p_labels)
  c(smooth_cols, param_cols)
}

# --- Spread of each term ---
# Intervals for the finite-population SD of each term of the adjusted model
# (term_sd_levels() in analysis-model.R), over the same distinct values as
# term_sd_levels(). Writes output/log/term-spread-draws.rds, which the
# manuscript and supplement read: one row per term (and outcome), with the SD
# of the point estimates (`sd_point`, as term_sd_levels()) and quantiles of the
# SD over draws.
#
# `fit`: the saved joint fit; `mf`: its model data, in row order;
# `saved_sd`: term_sd_levels() as saved with the fit, to check the point SDs.
# `keep_draws`: also return the SD of each term in every draw, as
# list(summary, draws), e.g. to pair draws across fits (run_pcv())
term_spread_draws <- function(fit, mf, saved_sd, n_draws = 1000, seed = 1,
                              keep_draws = FALSE) {
  term_cols <- term_columns(fit)
  specs <- term_sd_specs(mf, names(term_cols))

  # One data row per distinct value of each term, predicted once
  first_rows <- map(specs, \(spec) which(!duplicated(mf[spec$by])))
  rows <- sort(unique(unlist(first_rows)))
  X <- predict(fit, newdata = mf[rows, ], type = "lpmatrix")
  stopifnot(nrow(X) == length(rows), ncol(X) == length(coef(fit)))

  set.seed(seed)
  beta <- rbind(coef(fit), rmvn(n_draws, coef(fit), vcov(fit)))

  # Each term's contribution at its distinct values, one column per draw
  # (column 1: point estimates)
  values <- imap(specs, \(spec, term) {
    cols <- unlist(term_cols[spec$cols])
    i <- match(first_rows[[term]], rows)
    X[i, cols, drop = FALSE] %*% t(beta[, cols, drop = FALSE])
  })
  keys <- imap(specs, \(spec, term) {
    mutate(as_tibble(mf[first_rows[[term]], spec$by]),
           across(everything(), as.character))
  })
  sd_draw <- function(j) {
    cells <- imap(keys, \(k, term) mutate(k, value = values[[term]][, j]))
    term_sd_summarise(cells)
  }
  draws <- map(seq_len(nrow(beta)), sd_draw) |>
    list_rbind(names_to = "draw")

  point <- filter(draws, draw == 1)
  # Point SDs must match those saved with the fit
  check <- left_join(saved_sd, point, by = c("term", "outcome"),
                     suffix = c("", "_new"))
  stopifnot(nrow(check) == nrow(saved_sd),
            max(abs(check$sd - check$sd_new)) < 1e-6,
            all(check$n_distinct == check$n_distinct_new))

  summary <- draws |>
    filter(draw > 1) |>
    summarise(q2.5 = quantile(sd, 0.025), q25 = quantile(sd, 0.25),
              q50 = quantile(sd, 0.5), q75 = quantile(sd, 0.75),
              q97.5 = quantile(sd, 0.975),
              .by = c(term, outcome)) |>
    left_join(select(point, term, outcome, sd_point = sd, n_distinct),
              by = c("term", "outcome")) |>
    relocate(sd_point, n_distinct, .after = outcome) |>
    mutate(n_draws = n_draws, seed = seed)
  if (!keep_draws) return(summary)
  list(summary = summary,
       draws = draws |>
         filter(draw > 1) |>
         mutate(draw = draw - 1L) |>
         select(draw, term, outcome, sd))
}

# Spread of each term of the adjusted model with each distinct value counted
# once (term_sd_levels() in analysis-model.R): SD on the log scale, its
# exponential as a ratio, and the number of distinct values. Terms that vary
# by outcome have one row per outcome; structure and individual models also
# have one row averaged over outcomes (and, for models, horizons). `node` is
# the term's node in the DAG (R/dag-check.R): forecast target, observed
# epidemic conditions, or model.
term_spread <- function(results) {
  nodes <- c(
    "Structure" = "Model", "Model" = "Model",
    "s(Epi_target,ForecastWeek)" = "Forecast target",
    "s(Location)" = "Forecast target", "s(Horizon)" = "Forecast target",
    "s(Incidence)" = "Observed epidemic conditions",
    "s(Growth)" = "Observed epidemic conditions",
    "s(VariantPhase)" = "Observed epidemic conditions"
  )
  labels <- c(
    "Structure" = "Model structure",
    # the model's own effect plus its team's
    "Model" = "Individual model",
    "s(Epi_target,ForecastWeek)" = "Forecast week",
    "s(Incidence)" = "Incidence",
    "s(Growth)" = "Growth",
    "s(Location)" = "Country",
    "s(VariantPhase)" = "Variant phase",
    "s(Horizon)" = "Forecast horizon"
  )
  spread <- results$checks$vcomp$term_sd_levels
  stopifnot(!is.null(spread), setequal(spread$term, names(labels)))
  spread |>
    mutate(label = unname(labels[term]),
           node = unname(nodes[term]),
           # per-outcome model rows count model-by-horizon cells
           label = if_else(term == "Model" & !is.na(outcome),
                           "Individual model by horizon", label),
           label = if_else(is.na(outcome), label,
                           paste0(label, ", ", tolower(outcome))),
           ratio = exp(sd))
}

# --- Target mix between models ---
# For each model, the average contribution of each target term of the primary
# fit to log expected LWIS over the forecasts it made, then the
# finite-population SD of those averages between the 47 models. A term that
# moves expected LWIS a lot but takes the same values for every model (e.g.
# horizon, if all models forecast all four horizons) has an SD near zero here.
#
# This is the composition part of a detailed decomposition (Kitagawa 1955;
# Oaxaca 1973; Blinder 1973), taken per term from the one primary fit with its
# coefficients fixed: no term is dropped and nothing is refitted. Per-term SDs
# do not add up to the SD of all target terms together, because terms can be
# correlated between models (e.g. models that forecast early also forecast
# early variant phases).
#
# A model's average contribution is linear in the coefficients, so it is the
# model's average row of the lpmatrix times the coefficients. Writes
# output/log/target-difficulty-terms.rds.

# Target terms, by the predict(type = "terms") labels they sum over
target_term_labels <- function(fit) {
  labels <- c(map_chr(fit$smooth, "label"), attr(fit$pterms, "term.labels"))
  terms <- list(
    "Outcome" = "Epi_target",
    "Forecast week" = "s(Epi_target,ForecastWeek)",
    "Forecast horizon" = "s(Horizon)",
    "Country" = "s(Location)",
    "Variant phase" = "s(VariantPhase)",
    "Incidence" = grep("^s\\(Incidence\\)", labels, value = TRUE),
    "Growth" = grep("^s\\(Growth\\)", labels, value = TRUE)
  )
  stopifnot(all(unlist(terms) %in% labels))
  terms
}

# Each model's average lpmatrix row over its forecasts, built in blocks
model_mean_lpmatrix <- function(fit, mf, block = 10000) {
  model <- as.character(mf$Model)
  starts <- seq(1, nrow(mf), by = block)
  sums <- reduce(starts, \(acc, s) {
    rows <- s:min(s + block - 1, nrow(mf))
    X <- predict(fit, newdata = mf[rows, ], type = "lpmatrix")
    part <- rowsum(X, model[rows])
    acc[rownames(part), ] <- acc[rownames(part), ] + part
    acc
  }, .init = matrix(0, length(unique(model)), length(coef(fit)),
                    dimnames = list(sort(unique(model)), NULL)))
  sums / as.vector(table(model)[rownames(sums)])
}

target_difficulty_terms <- function(fit, mf, n_draws = 1000, seed = 1) {
  terms <- target_term_labels(fit)
  cols <- term_columns(fit)
  Xbar <- model_mean_lpmatrix(fit, mf)
  set.seed(seed)
  beta <- rbind(coef(fit), rmvn(n_draws, coef(fit), vcov(fit)))
  pop_sd <- \(x) sqrt(mean((x - mean(x))^2))
  # Model-by-draw average contribution of each term (column 1: point)
  contrib <- map(terms, \(labels) {
    j <- unlist(cols[labels])
    Xbar[, j, drop = FALSE] %*% t(beta[, j, drop = FALSE])
  })
  contrib[["All target terms"]] <- reduce(contrib, `+`)
  # Check the point contributions against predict(type = "terms")
  tt <- predict(fit, newdata = mf, type = "terms", block.size = 20000)
  per_model <- rowsum(rowSums(tt[, terms[["Country"]], drop = FALSE]),
                      as.character(mf$Model))[, 1] /
    as.vector(table(as.character(mf$Model))[rownames(Xbar)])
  stopifnot(max(abs(per_model[rownames(Xbar)] -
                      contrib[["Country"]][, 1])) < 1e-6)

  sds <- map(contrib, \(m) apply(m, 2, pop_sd))
  summary <- imap(sds, \(s, term) tibble(
    term = term, sd_point = s[1],
    q2.5 = quantile(s[-1], 0.025), q25 = quantile(s[-1], 0.25),
    q50 = quantile(s[-1], 0.5), q75 = quantile(s[-1], 0.75),
    q97.5 = quantile(s[-1], 0.975))) |>
    list_rbind() |>
    mutate(n_models = nrow(Xbar), n_draws = n_draws, seed = seed)
  per_model_point <- as_tibble(map(contrib, \(m) m[, 1])) |>
    mutate(Model = rownames(Xbar), .before = 1)
  list(summary = summary, per_model = per_model_point)
}

# --- Expected difficulty by forecast week ---
# How hard each forecast week was, whoever took part: for each outcome and
# forecast week, the target terms of the primary fit averaged over a standard
# set of targets, every country and horizon (1-4), with covariates joined as
# process_data() does for the model (the week ending 8 days before the forecast
# date). Model terms are left out. Centred within outcome, so exp() is a ratio
# to that outcome's average week. Intervals from draws of the coefficients, as
# target_difficulty_terms(). Also, for comparison, the raw mean LWIS of the
# models that forecast each week, on the same scale, and the median date across
# countries at which each variant phase first appeared among the forecasts.
# Writes output/log/weekly-difficulty.rds.

# Every country x outcome x horizon x forecast week of the model data, with
# covariates as in process_data(covariate_date = "forecast") and model_data()
standard_target_grid <- function(mf, covariate_lag_weeks = 1) {
  # target_end_date is the Saturday ending each horizon's week
  stopifnot(all(mf$target_end_date == mf$forecast_date + 7 * mf$Horizon - 1))
  covariates <- observed_covariates() |>
    mutate(Incidence = log(Incidence + 1)) # as model_data(), log scale
  grid <- expand_grid(forecast_date = as.Date(levels(mf$ForecastWeek)),
                      Location = levels(mf$Location),
                      Epi_target = levels(mf$Epi_target),
                      Horizon = 1:4) |>
    mutate(target_end_date = forecast_date + 7 * Horizon - 1,
           covariate_end_date = target_end_date -
             lubridate::weeks(Horizon + covariate_lag_weeks)) |>
    left_join(covariates, by = c("Epi_target" = "epi_target",
                                 "Location" = "location",
                                 "covariate_end_date" = "target_end_date")) |>
    filter(!is.na(Incidence), !is.na(Growth),
           VariantPhase %in% levels(mf$VariantPhase)) |>
    mutate(ForecastWeek = factor(as.character(forecast_date),
                                 levels = levels(mf$ForecastWeek)),
           Location = factor(Location, levels = levels(mf$Location)),
           Epi_target = factor(Epi_target, levels = levels(mf$Epi_target)),
           VariantPhase = factor(VariantPhase, levels = levels(mf$VariantPhase)),
           # placeholders for predict(); model terms are not used
           Model = mf$Model[1], Team = mf$Team[1], Structure = mf$Structure[1])
  grid
}

weekly_difficulty <- function(fit, mf, n_draws = 1000, seed = 1) {
  grid <- standard_target_grid(mf)
  j <- unlist(term_columns(fit)[unlist(target_term_labels(fit))])
  key <- paste(grid$Epi_target, grid$forecast_date, sep = "|")
  blocks <- split(seq_len(nrow(grid)), ceiling(seq_len(nrow(grid)) / 5000))
  sums <- reduce(blocks, \(acc, rows) {
    X <- predict(fit, newdata = grid[rows, ], type = "lpmatrix")[, j]
    part <- rowsum(X, key[rows])
    acc[rownames(part), ] <- acc[rownames(part), ] + part
    acc
  }, .init = matrix(0, length(unique(key)), length(j),
                    dimnames = list(sort(unique(key)), NULL)))
  Xbar <- sums / as.vector(table(key)[rownames(sums)])

  set.seed(seed)
  beta <- rbind(coef(fit), rmvn(n_draws, coef(fit), vcov(fit)))[, j]
  v <- Xbar %*% t(beta) # week x draw; column 1: point estimate
  weeks <- tibble(key = rownames(Xbar)) |>
    separate(key, c("Epi_target", "forecast_date"), sep = "\\|") |>
    mutate(forecast_date = as.Date(forecast_date))
  for (o in unique(weeks$Epi_target)) {
    i <- weeks$Epi_target == o
    v[i, ] <- sweep(v[i, , drop = FALSE], 2, colMeans(v[i, , drop = FALSE]))
  }
  difficulty <- weeks |>
    mutate(n_targets = as.vector(table(key)[rownames(Xbar)]),
           log_ratio = v[, 1],
           lower = apply(v[, -1], 1, quantile, 0.025),
           upper = apply(v[, -1], 1, quantile, 0.975))

  raw <- mf |>
    group_by(Epi_target = as.character(Epi_target), forecast_date) |>
    summarise(mean_wis = mean(wis), n_forecasts = n(), .groups = "drop_last") |>
    mutate(log_ratio = log(mean_wis / mean(mean_wis))) |>
    ungroup()
  phase_start <- mf |>
    group_by(VariantPhase, Location) |>
    summarise(first = min(forecast_date), .groups = "drop_last") |>
    summarise(start = median(first)) |>
    filter(start > min(mf$forecast_date))

  list(difficulty = difficulty, raw = raw, phase_start = phase_start,
       n_grid = nrow(grid), n_draws = n_draws, seed = seed)
}

run_weekly_difficulty <- function(out_dir = here("output", "log")) {
  out <- weekly_difficulty(
    fit = readRDS(here("output", "log", "fit.rds")),
    mf = readRDS(here("output", "log", "results.rds"))$data
  )
  saveRDS(out, file.path(out_dir, "weekly-difficulty.rds"))
  cmp <- inner_join(out$difficulty, out$raw,
                    by = c("Epi_target", "forecast_date"),
                    suffix = c("", "_raw"))
  message("Standard grid: ", out$n_grid, " targets; correlation with raw ",
          "weekly mean LWIS: ",
          paste(sprintf("%s %.2f", unique(cmp$Epi_target),
                        sapply(split(cmp, cmp$Epi_target),
                               \(d) cor(d$log_ratio, d$log_ratio_raw))),
                collapse = ", "))
  invisible(out)
}

# --- Variance between models (PCV) ---
# Proportional change in variance (PCV; Merlo et al. 2005, JECH 59:729) across
# three fits, each model counted once:
#
#   V0  unadjusted, wis ~ s(Model, bs = "re") (the univariate fit in model_wis())
#   V1  adjusted for the forecast target, without the structure terms, so each
#       model's effect (model + team) absorbs its structure's
#   V2  the primary fit, adjusted for target and structure
#
#   PCV_target    = 1 - V1 / V0  share of between-model variance due to targets
#   PCV_structure = 1 - V2 / V1  share of what remains explained by structure
#   PCV_overall   = 1 - V2 / V0
#
# V1 and V2 are the finite-population variance of the individual model effects,
# the "Model" row with no outcome in term_sd_levels(): model + team, averaged
# over the outcomes and horizons each model forecast. V0 is the variance of the
# 47 model effects of the unadjusted fit, one effect per model pooled over all
# its forecasts, so it has no horizon or outcome cells to average over.
#
# Intervals: the SD between models is computed once per draw of each fit's
# coefficients, and the PCVs per draw, pairing draws of the three fits by
# index. The fits' draws are independent, although the fits share their data,
# so the intervals are approximate.
#
# Caches the two extra fits, stripped, at output/log/no-structure/fit.rds and
# output/log/unadjusted/fit.rds (local only). Writes
# output/log/model-variance-pcv.rds.

formula_unadjusted <- wis ~ s(Model, bs = "re")
formula_nostructure <- update(m.formula_joint,
                              . ~ . - Structure - Structure:Epi_target)

# Fit, or reuse a cached fit with the same formula and number of forecasts.
# Point quantities that need the full fit are computed before stripping.
fit_cached <- function(formula, data, path) {
  form_text <- paste(deparse(formula), collapse = " ")
  if (file.exists(path)) {
    cached <- readRDS(path)
    if (identical(cached$formula, form_text) && cached$n == nrow(data)) {
      message("reusing ", path)
      return(cached)
    }
  }
  message("fitting ", form_text)
  fit <- fit_wis(formula, data)
  has_fs <- any(map_lgl(fit$smooth, \(s) inherits(s, "fs.interaction")))
  out <- list(
    fit = strip_fit(fit),
    vcomp_sd = variance_components_sd(fit),
    term_sd = if (has_fs) term_sd_levels(fit),
    team = within_team_correlation(fit),
    formula = form_text,
    n = nrow(data)
  )
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  saveRDS(out, path)
  out
}

variance_components_sd <- function(fit) {
  vc <- gam.vcomp(fit, rescale = FALSE)
  vc <- if (is.list(vc)) vc$vc else vc
  tibble(term = rownames(vc), sd = unname(vc[, "std.dev"]))
}

# SD between models in each draw, for the adjusted fits: the "Model" row with no
# outcome of term_spread_draws(). Draw 0 holds the point estimate.
model_sd_adjusted <- function(cached, mf, n_draws, seed) {
  out <- term_spread_draws(cached$fit, mf, cached$term_sd,
                           n_draws = n_draws, seed = seed, keep_draws = TRUE)
  point <- filter(cached$term_sd, term == "Model", is.na(outcome))$sd
  draws <- filter(out$draws, term == "Model", is.na(outcome))
  stopifnot(length(point) == 1, nrow(draws) == n_draws)
  tibble(draw = c(0L, draws$draw), sd = c(point, draws$sd))
}

# Same for the unadjusted fit: its model effects are its coefficients, so a
# draw needs no prediction matrix
model_sd_unadjusted <- function(cached, n_draws, seed) {
  fit <- cached$fit
  s <- keep(fit$smooth, \(s) identical(s$term, "Model"))[[1]]
  idx <- s$first.para:s$last.para
  set.seed(seed)
  beta <- rmvn(n_draws, coef(fit)[idx], vcov(fit)[idx, idx])
  tibble(draw = 0:n_draws,
         sd = c(sd(coef(fit)[idx]), apply(beta, 1, sd)))
}

summarise_draws <- function(x, value) {
  x |>
    summarise(point = {{ value }}[draw == 0],
              median = median({{ value }}[draw > 0]),
              lower = quantile({{ value }}[draw > 0], 0.025),
              upper = quantile({{ value }}[draw > 0], 0.975))
}

# Differences between pairs of models ------------------------------------------
# Every pair of models on every target both forecast. One row per pair and
# target. Both models in a pair faced the same targets, so differences between
# them are not confounded by target mix.
model_pairs <- function(data) {
  scores <- data |>
    mutate(across(c(Model, Team, Structure, Epi_target, Location),
                  as.character),
           target = paste(Epi_target, Location, forecast_date, Horizon)) |>
    select(target, Model, Team, Structure, Epi_target, wis)
  scores |>
    inner_join(select(scores, -Epi_target), by = "target",
               suffix = c("_a", "_b"), relationship = "many-to-many") |>
    filter(Model_a < Model_b)
}

# Size of the difference in each pair and outcome:
#   ratio       mean LWIS of model b over that of model a
#   difference  size of the difference in %, whichever model was better
#   b_worse     % of shared targets on which b scored worse than a
# Drops pairs with fewer than `min_targets` shared targets, and pairs of a
# combined model with the models it is made from.
pair_differences <- function(pairs, min_targets = 100,
                             combined = "epiforecasts-EpiExpert",
                             parts = c("epiforecasts-EpiExpert_Rt",
                                       "epiforecasts-EpiExpert_direct")) {
  pairs |>
    filter(!(Model_a == combined & Model_b %in% parts)) |>
    group_by(Epi_target, Model_a, Model_b, Team_a, Team_b,
             Structure_a, Structure_b) |>
    summarise(n_targets = n(),
              ratio = mean(wis_b) / mean(wis_a),
              b_worse = 100 * mean(wis_b > wis_a),
              .groups = "drop") |>
    filter(n_targets >= min_targets) |>
    mutate(difference = 100 * (exp(abs(log(ratio))) - 1),
           participant = if_else(Team_a == Team_b, "Same", "Different"),
           structure = if_else(Structure_a == Structure_b,
                               "Same", "Different"))
}

# Median and interquartile range of the differences, by the given grouping
summarise_differences <- function(differences, ...) {
  differences |>
    group_by(...) |>
    summarise(comparisons = n(),
              pairs = n_distinct(paste(Model_a, Model_b)),
              models = n_distinct(c(Model_a, Model_b)),
              participants = n_distinct(c(Team_a, Team_b)),
              median = median(difference),
              q25 = quantile(difference, 0.25),
              q75 = quantile(difference, 0.75),
              .groups = "drop")
}

# Same-structure models from one participant against same-structure models from
# different participants, on the same targets: for each comparison of the first
# kind, the median difference of the second kind over that pair's own targets
same_target_differences <- function(pairs, differences) {
  differences |>
    filter(participant == "Same", structure == "Same") |>
    select(Epi_target, Model_a, Model_b, difference) |>
    pmap(\(Epi_target, Model_a, Model_b, difference) {
      shared <- pairs$target[pairs$Epi_target == Epi_target &
                               pairs$Model_a == Model_a &
                               pairs$Model_b == Model_b]
      others <- pairs |>
        filter(target %in% shared, Team_a != Team_b,
               Structure_a == Structure_b) |>
        pair_differences()
      tibble(Epi_target, Model_a, Model_b, difference,
             others = median(others$difference), n_others = nrow(others))
    }) |>
    list_rbind()
}

# --- Drivers ---
run_term_spread <- function(out_dir = here("output", "log")) {
  results <- readRDS(here("output", "log", "results.rds"))
  spread_draws <- term_spread_draws(
    fit = readRDS(here("output", "log", "fit.rds")),
    mf = results$data,
    saved_sd = results$checks$vcomp$term_sd_levels
  )
  saveRDS(spread_draws, file.path(out_dir, "term-spread-draws.rds"))
  print(as.data.frame(spread_draws), digits = 3)
  invisible(spread_draws)
}

run_target_terms <- function(out_dir = here("output", "log")) {
  out <- target_difficulty_terms(
    fit = readRDS(here("output", "log", "fit.rds")),
    mf = readRDS(here("output", "log", "results.rds"))$data
  )
  saveRDS(out, file.path(out_dir, "target-difficulty-terms.rds"))
  print(as.data.frame(out$summary), digits = 3)
  invisible(out)
}

# The no-structure fit takes ~10 min, so run detached (see CLAUDE.md):
#   nohup caffeinate -is Rscript -e 'source("R/plot-model-results.R"); run_pcv()' \
#     > outputs/logs/pcv_$(date +%F-%H%M).log 2>&1 &
# Test: run_pcv(subsample = 30000, out_dir = <dir>) refits all three fits on a
# random subsample and writes under <dir>.
run_pcv <- function(n_draws = 1000, subsample = 0,
                    out_dir = here("output", "log"), seed = 1) {
  results <- readRDS(here("output", "log", "results.rds"))
  mf <- results$data

  if (subsample > 0) {
    set.seed(seed)
    mf <- mf[sort(sample(nrow(mf), subsample)), ] |> droplevels()
    primary <- fit_cached(m.formula_joint, mf,
                          file.path(out_dir, "primary", "fit.rds"))
  } else {
    stopifnot("source R/plot-model-results.R first (model_total_effects())" =
                exists("model_total_effects"))
    fit_primary <- readRDS(here("output", "log", "fit.rds"))
    stopifnot(nrow(fit_primary$model) == nrow(mf))
    primary <- list(fit = fit_primary,
                    vcomp_sd = results$checks$vcomp$sd,
                    term_sd = results$checks$vcomp$term_sd_levels,
                    team = results$checks$vcomp$team)
  }
  nostructure <- fit_cached(formula_nostructure, mf,
                            file.path(out_dir, "no-structure", "fit.rds"))
  unadjusted <- fit_cached(formula_unadjusted, mf,
                           file.path(out_dir, "unadjusted", "fit.rds"))
  print(formula(nostructure$fit))
  stopifnot(!"Structure" %in% all.vars(formula(nostructure$fit)),
            "Epi_target" %in% attr(nostructure$fit$pterms, "term.labels"))

  # Unadjusted point effects match those saved by model_wis() (rounded to 3 dp)
  if (subsample == 0) {
    saved <- results$effects |>
      filter(model == "Unadjusted", group_var == "Model")
    new <- extract_ranef_terms(unadjusted$fit, digits = 10) |>
      filter(group_var == "Model")
    check <- inner_join(saved, new, by = "group", suffix = c("", "_new"))
    stopifnot(nrow(check) == nrow(saved), nrow(saved) == 47,
              max(abs(check$value - check$value_new)) < 1e-3)
  }

  message("--------drawing")
  sds <- list_rbind(list(
    V0 = model_sd_unadjusted(unadjusted, n_draws, seed),
    V1 = model_sd_adjusted(nostructure, mf, n_draws, seed),
    V2 = model_sd_adjusted(primary, mf, n_draws, seed)
  ), names_to = "fit")

  sd_summary <- sds |>
    group_by(fit) |>
    summarise_draws(sd) |>
    mutate(label = c(V0 = "Unadjusted", V1 = "Adjusted for target",
                     V2 = "Adjusted for target and structure")[fit],
           .after = fit)

  # Variance = SD^2; PCVs per draw, paired by draw index
  pcv_draws <- sds |>
    mutate(v = sd^2) |>
    select(-sd) |>
    pivot_wider(names_from = fit, values_from = v) |>
    transmute(draw,
              target = 1 - V1 / V0,
              structure = 1 - V2 / V1,
              overall = 1 - V2 / V0) |>
    pivot_longer(-draw, names_to = "pcv")
  pcv_summary <- pcv_draws |>
    group_by(pcv) |>
    summarise_draws(value) |>
    mutate(pcv = factor(pcv, c("target", "structure", "overall"))) |>
    arrange(pcv) |>
    mutate(pcv = as.character(pcv))

  # Checks, printed only
  # Superpopulation: variance components of the model (+ team) effects.
  # V0 from gam.vcomp(); V1, V2 from within_team_correlation(), the variance
  # of a model's own effect averaged over horizons and outcomes, plus team
  super_var <- c(
    V0 = unname(filter(unadjusted$vcomp_sd, term == "s(Model)")$sd^2),
    V1 = nostructure$team$sd_model^2 + nostructure$team$sd_team^2,
    V2 = primary$team$sd_model^2 + primary$team$sd_team^2
  )
  super_pcv <- c(target = 1 - super_var[["V1"]] / super_var[["V0"]],
                 structure = 1 - super_var[["V2"]] / super_var[["V1"]],
                 overall = 1 - super_var[["V2"]] / super_var[["V0"]])
  # Within the primary fit: models' own effects against own + structure
  # (model_total_effects()), the fixed structure estimates carrying noise
  within_primary <- NULL
  if (subsample == 0) {
    totals <- model_total_effects(results) |> filter(model == "Adjusted")
    within_primary <- c(var_model = var(totals$value),
                        var_model_structure = var(totals$total),
                        pcv_structure = 1 - var(totals$value) / var(totals$total))
  }

  pcv <- list(
    sd = sd_summary,
    pcv = pcv_summary,
    checks = list(superpopulation_var = super_var,
                  superpopulation_pcv = super_pcv,
                  within_primary = within_primary),
    n_models = n_distinct(mf$Model),
    n_draws = n_draws,
    seed = seed
  )
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  saveRDS(pcv, file.path(out_dir, "model-variance-pcv.rds"))

  print(as.data.frame(sd_summary), digits = 3)
  print(as.data.frame(pcv_summary), digits = 3)
  print(pcv$checks, digits = 3)
  invisible(pcv)
}
