# Sensitivity: alternative specifications of the structure term
#
# Refits the primary with each viable alternative to the structure term, one
# at a time, on the log scale:
#
#   - no-outcome-interaction: drops Structure:Epi_target, leaving one fixed effect
#     per structure and a separate outcome effect
#   - structure-random: replaces the fixed Structure * Epi_target with the random
#     effect s(Structure, Epi_target, bs = "re") plus Epi_target, the primary until
#     structure became a fixed effect (five levels leave the between-structure
#     variance poorly identified, so those intervals are conditional on it)
#
# Other choices from earlier versions are not refitted, because they cannot be
# estimated from these data or omit a term the primary needs (reasons in
# tbl-supp-covariate-choices): single or multi-country, categorical trend,
# no variant phase, no model-by-outcome term, a separate horizon curve per model.
#
# Individual model effects are every term involving the model or its team, averaged over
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
  "no-outcome-interaction" = update(m.formula_joint,
                                    . ~ . - Structure:Epi_target),
  # The primary before the fixed structure term: partial pooling of the
  # structure-by-outcome cells towards zero, with Epi_target as before
  "structure-random" = update(m.formula_joint,
                              . ~ . - Structure * Epi_target +
                                s(Structure, Epi_target, bs = "re") + Epi_target)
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
  model_cols <- grepl("Model|Team", colnames(X))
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
