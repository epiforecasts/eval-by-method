# Aim: how much of the variation between individual models is explained by the
# targets they forecast, and then by their structure. Proportional change in
# variance (PCV; Merlo et al. 2005, JECH 59:729) across three fits, each
# model counted once:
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
# coefficients (mgcv::rmvn() with coef() and vcov()), and the PCVs per draw,
# pairing draws of the three fits by index. The fits' draws are independent,
# although the fits share their data, so the intervals are approximate.
#
# Reads output/log/fit.rds (local only, written by model_wis()) and
# output/log/results.rds. Caches the two extra fits, stripped, at
# output/log/no-structure/fit.rds and output/log/unadjusted/fit.rds (local
# only). Writes output/log/model-variance-pcv.rds.
#
# Run detached (the no-structure fit takes ~10 min):
#   nohup caffeinate -is Rscript R/model-variance-pcv.R \
#     > outputs/logs/pcv_$(date +%F-%H%M).log 2>&1 &
# Test: PCV_SUBSAMPLE=30000 PCV_OUT=<dir> Rscript R/model-variance-pcv.R
# refits all three fits on a random subsample and writes under <dir>;
# PCV_DRAWS sets the number of draws (default 1000).
library(here)
source(here("R", "term-spread-draws.R"))
source(here("R", "plot-model-results.R"))

n_draws <- as.integer(Sys.getenv("PCV_DRAWS", "1000"))
seed <- 1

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
model_sd_adjusted <- function(cached, mf) {
  out <- term_spread_draws(cached$fit, mf, cached$term_sd,
                           n_draws = n_draws, seed = seed, keep_draws = TRUE)
  point <- filter(cached$term_sd, term == "Model", is.na(outcome))$sd
  draws <- filter(out$draws, term == "Model", is.na(outcome))
  stopifnot(length(point) == 1, nrow(draws) == n_draws)
  tibble(draw = c(0L, draws$draw), sd = c(point, draws$sd))
}

# Same for the unadjusted fit: its model effects are its coefficients, so a
# draw needs no prediction matrix
model_sd_unadjusted <- function(cached) {
  fit <- cached$fit
  s <- keep(fit$smooth, \(s) identical(s$term, "Model"))[[1]]
  idx <- s$first.para:s$last.para
  set.seed(seed)
  beta <- mgcv::rmvn(n_draws, coef(fit)[idx], vcov(fit)[idx, idx])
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

if (sys.nframe() == 0) {
  results <- readRDS(here("output", "log", "results.rds"))
  mf <- results$data
  subsample <- as.integer(Sys.getenv("PCV_SUBSAMPLE", "0"))
  out_dir <- Sys.getenv("PCV_OUT", here("output", "log"))

  if (subsample > 0) {
    set.seed(seed)
    mf <- mf[sort(sample(nrow(mf), subsample)), ] |> droplevels()
    primary <- fit_cached(m.formula_joint, mf,
                          file.path(out_dir, "primary", "fit.rds"))
  } else {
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
    V0 = model_sd_unadjusted(unadjusted),
    V1 = model_sd_adjusted(nostructure, mf),
    V2 = model_sd_adjusted(primary, mf)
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
  saveRDS(pcv, file.path(out_dir, "model-variance-pcv.rds"))

  print(as.data.frame(sd_summary), digits = 3)
  print(as.data.frame(pcv_summary), digits = 3)
  print(pcv$checks, digits = 3)
}
