# Sensitivity: covariates that differed between model versions
#
# Earlier versions of the model adjusted for different covariates, each
# reflecting a different assumption about what links model structure to the
# difficulty of the targets forecast. This refits the primary with each
# contested choice reversed, one at a time, on the log scale:
#
#   - single-country: adds s(CountryTargets, bs = "re"), whether a model
#     forecast one country or several (in the primary until it was dropped as a
#     consequence of target choice, constant within each model)
#   - trend: replaces s(Growth, by = Epi_target) with s(Trend, bs = "re"), the
#     categorical rising, stable or falling trend (+/-5%) used before
#     continuous growth
#   - no-variant: drops s(VariantPhase, bs = "re"), added at peer review
#   - structure-random: replaces the fixed Structure * Epi_target with the random
#     effect s(Structure, Epi_target, bs = "re") plus Epi_target, the primary until
#     structure became a fixed effect (five levels leave the between-structure
#     variance poorly identified, so those intervals are conditional on it)
#   - no-outcome-interaction: drops Structure:Epi_target, leaving one fixed effect
#     per structure and a separate outcome effect
#   - horizon-separate: the earlier horizon term, one curve per model with a
#     model random effect and no shared curve
#   - horizon-sz: unpenalised (sum-to-zero) deviations from the shared curve
#     in place of the penalised fs deviations
#
# Individual model effects are every term involving the model, averaged over
# the horizons and outcomes it forecast (model_specific_effects()), so they compare across
# horizon specifications; under fs this equals model_horizon_effects().
#
# Only the joint model is fitted. Each fit is cached under
# output/sensitivity/covariates/<label>.rds with its formula and number of
# forecasts, and reused on rerun when both match, so a crash costs one fit.
# Each cache holds the pooled structure effects, the individual model effects,
# the Tweedie power and n.
#
# Run detached (about 5 minutes per fit):
#   nohup caffeinate -is Rscript R/sensitivity/check-covariates.R \
#     > outputs/logs/covariates_$(date +%F-%H%M).log 2>&1 &

library(here)
source(here("R", "analysis-model.R"))

covariate_dir <- here("output", "sensitivity", "covariates")

covariate_specs <- list(
  "single-country" = update(m.formula_joint,
                            . ~ . + s(CountryTargets, bs = "re")),
  "trend" = update(m.formula_joint,
                   . ~ . - s(Growth, by = Epi_target) + s(Trend, bs = "re")),
  "no-variant" = update(m.formula_joint, . ~ . - s(VariantPhase, bs = "re")),
  # The primary before #218: no model-by-outcome term, so each model's own
  # difference between cases and deaths falls to its structure's cell
  "no-model-outcome" = update(m.formula_joint,
                              . ~ . - s(Model, Epi_target, bs = "re")),
  "no-outcome-interaction" = update(m.formula_joint,
                                    . ~ . - Structure:Epi_target),
  # The primary before the fixed structure term: partial pooling of the
  # structure-by-outcome cells towards zero, with Epi_target as before
  "structure-random" = update(m.formula_joint,
                              . ~ . - Structure * Epi_target +
                                s(Structure, Epi_target, bs = "re") + Epi_target),
  # Horizon terms (see R/sensitivity/check-horizon-spec.qmd). The primary has
  # a shared curve and penalised per-model deviations (fs).
  # Separate curves: the primary specification from February 2025 until the
  # fs term, s(Horizon, by = Model, k = 3, bs = "sz"); mgcv ignores bs = "sz"
  # with by =, so it is fitted as plain thin-plate curves, one per model, with
  # a model random effect and no shared curve
  "horizon-separate" = update(m.formula_joint,
                              . ~ . - s(Horizon, k = 4) -
                                s(Horizon, Model, k = 4, bs = "fs") +
                                s(Model, bs = "re") +
                                s(Horizon, by = Model, k = 3)),
  # Sum-to-zero deviations from the shared curve: each model's intercept and
  # slope unpenalised, the alternative to fs that was considered
  "horizon-sz" = update(m.formula_joint,
                        . ~ . - s(Horizon, Model, k = 4, bs = "fs") +
                          s(Model, Horizon, k = 4, bs = "sz"))
)

# Individual model effects for any horizon specification: every term involving
# Model, averaged over the horizons and outcomes the model forecast, as a linear
# contrast.
# Under the fs term this equals model_horizon_effects().
model_specific_effects <- function(fit, ci_level = 0.95, digits = 3) {
  # One row per horizon and outcome the model forecast, so model-by-outcome
  # cells are averaged over the outcomes it forecast
  grid <- fit$model |>
    group_by(Model, Horizon, Epi_target) |>
    slice(1) |>
    ungroup()
  X <- predict(fit, newdata = grid, type = "lpmatrix")
  model_cols <- grepl("Model", colnames(X))
  models <- levels(droplevels(fit$model$Model))
  contrasts <- map(models, function(m) {
    cvec <- colMeans(X[grid$Model == m, , drop = FALSE])
    cvec[!model_cols] <- 0
    cvec
  })
  bind_cols(
    tibble(group_var = "Model", effect = "Intercept", group = models),
    contrast_effects(fit, contrasts, ci_level, digits)
  )
}

# Pooled structure effects: a contrast across the structure-by-outcome cells,
# from the random-effect term where the fit has one, else from the fixed terms
structure_effects <- function(fit) {
  random <- any(map_lgl(fit$smooth, \(s) inherits(s, "random.effect") &&
                          "Structure" %in% all.vars(s$form)))
  if (random) structure_pooled_effects_re(fit) else structure_pooled_effects(fit)
}

fit_covariate_spec <- function(label, formula, data) {
  path <- file.path(covariate_dir, paste0(label, ".rds"))
  formula_text <- paste(deparse(formula), collapse = " ")
  # Trend is NA wherever a week it reads is missing; drop those forecasts for
  # the trend fit only, and record n so the difference is visible
  if (label == "trend") data <- filter(data, !is.na(Trend))
  if (file.exists(path)) {
    cached <- readRDS(path)
    if (identical(cached$formula, formula_text) && cached$n == nrow(data)) {
      message("== reuse ", label)
      return(cached)
    }
  }
  message("== fit ", label, " ", format(Sys.time()))
  fit <- fit_wis(formula, data)
  out <- list(
    label = label,
    formula = formula_text,
    n = nrow(data),
    tweedie_p = fit$family$getTheta(TRUE),
    structure = structure_effects(fit),
    models = model_specific_effects(fit)
  )
  saveRDS(out, path)
  message("== done ", label, " ", format(Sys.time()))
  out
}

check_covariates <- function(specs = covariate_specs) {
  dir.create(covariate_dir, recursive = TRUE, showWarnings = FALSE)
  data <- model_data("log")
  imap(specs, \(formula, label) fit_covariate_spec(label, formula, data))
}

if (sys.nframe() == 0) {
  check_covariates()
}
