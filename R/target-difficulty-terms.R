# Aim: which features of the forecast target made some models' targets harder
# than others'. For each model, the average contribution of each target term
# of the primary fit to log expected LWIS over the forecasts it made, then the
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
# model's average row of the lpmatrix times the coefficients. Intervals come
# from draws of the coefficients (mgcv::rmvn() with coef() and vcov()), as in
# R/term-spread-draws.R.
#
# Reads output/log/fit.rds (local only, written by model_wis()) and
# output/log/results.rds. Writes output/log/target-difficulty-terms.rds.
#
# Run: Rscript R/target-difficulty-terms.R   (a few minutes)
library(here)
library(mgcv)
library(dplyr)
library(purrr)

# Target terms, by the predict(type = "terms") labels they sum over
target_terms <- function(fit) {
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

# Coefficient columns of each term label
term_columns <- function(fit) {
  smooth_cols <- set_names(map(fit$smooth, \(s) s$first.para:s$last.para),
                           map_chr(fit$smooth, "label"))
  p_labels <- attr(fit$pterms, "term.labels")
  param_cols <- set_names(map(seq_along(p_labels),
                              \(i) which(fit$assign == i)), p_labels)
  c(smooth_cols, param_cols)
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
  terms <- target_terms(fit)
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

if (sys.nframe() == 0) {
  out <- target_difficulty_terms(
    fit = readRDS(here("output", "log", "fit.rds")),
    mf = readRDS(here("output", "log", "results.rds"))$data
  )
  saveRDS(out, here("output", "log", "target-difficulty-terms.rds"))
  print(as.data.frame(out$summary), digits = 3)
}
