# Extract random-effect coefficients from an mgcv fit.
#
# Replaces gammit::extract_ranef(), which cannot handle a factor-by-factor
# random effect such as s(Model, Epi_target, bs = "re"). gammit takes only the
# last variable name of an interaction term and looks up that factor's levels,
# so it collects 5 labels for a term carrying 10 coefficients and then fails
# with a recycling error -- which takes down extraction for every term in the
# fit, not just the interaction.
#
# For a bs = "re" smooth, mgcv builds the design matrix from a formula stored on
# the smooth object (`$form`, e.g. `~Structure:Epi_target - 1`), so its columns map
# one-to-one onto the coefficient block `$first.para:$last.para`. Rebuilding that
# model matrix and reading its column names therefore recovers the level labels
# exactly, in the right order, without assuming how mgcv orders interactions.
#
# Output matches the columns downstream code expects from gammit:
# group_var, effect, group, value, se, lower_*, upper_*.

library(dplyr)
library(purrr)
library(tibble)

# "MethodStatistical" -> "Statistical"
# "MethodStatistical:Epi_targetCases" -> "Statistical:Cases"
strip_level_labels <- function(labels, varnames) {
  map_chr(strsplit(labels, ":", fixed = TRUE), function(parts) {
    cleaned <- map_chr(parts, function(part) {
      hit <- varnames[startsWith(part, varnames)]
      if (length(hit) == 0) {
        return(part)
      }
      # longest match, so one variable name being a prefix of another
      # (e.g. "Model" and "ModelType") cannot strip the wrong one
      sub(paste0("^", hit[which.max(nchar(hit))]), "", part)
    })
    paste(cleaned, collapse = ":")
  })
}

# --- Fixed structure term (primary) ---
# Describe the structure-by-outcome cells of a fit with fixed structure terms.
#
# The primary model has Structure * Epi_target as fixed effects, sum-to-zero coded
# (fit_wis()), so each coefficient is a difference from the unweighted average
# of the levels. A structure's effect for one outcome is its Structure coefficients
# plus its Structure:Epi_target coefficients in that outcome's cell: its departure
# from the average of the five structures within that outcome. Epi_target's own
# coefficient is left out, as it carries the overall difference between outcomes.
#
# Each cell is a contrast vector over the coefficients: the row of the linear
# predictor matrix for that cell, kept on the columns named Structure*. Building it
# from predict() rather than from coefficient names keeps it correct whatever
# the coding. It also holds for Structure + Epi_target without the interaction,
# where the two cells of a structure are equal.
structure_target_cells <- function(fit) {
  structure_cols <- grepl("^Structure", names(coef(fit)))
  if (!any(structure_cols)) {
    stop("Fit must contain fixed Structure terms, e.g. Structure * Epi_target.")
  }
  cells <- fit$model |>
    group_by(Structure, Epi_target) |>
    slice(1) |>
    ungroup()
  # a structure with no forecasts of one outcome has no cell to average
  stopifnot(nrow(cells) == nlevels(fit$model$Structure) *
              nlevels(fit$model$Epi_target))
  X <- predict(fit, newdata = cells, type = "lpmatrix")
  X[, !structure_cols] <- 0
  tibble(
    Structure = as.character(cells$Structure),
    Epi_target = as.character(cells$Epi_target),
    contrast = map(seq_len(nrow(X)), \(i) X[i, ])
  )
}

# Evaluate a set of contrast vectors against the fitted coefficients and their
# covariance: value = c'b, se = sqrt(c' V c), with V = vcov(fit). Using the full
# covariance matters whenever a contrast spans more than one coefficient, as the
# structure effects do.
contrast_effects <- function(fit, contrasts, ci_level = 0.95, digits = 3) {
  gam_coef <- coef(fit)
  V <- vcov(fit)
  mult <- stats::qnorm(1 - (1 - ci_level) / 2)
  map(contrasts, function(cvec) {
    tibble(
      value = as.numeric(cvec %*% gam_coef),
      se = sqrt(as.numeric(t(cvec) %*% V %*% cvec))
    )
  }) |>
    list_rbind() |>
    mutate(
      !!paste0("lower_", (1 - ci_level) / 2 * 100) := value - mult * se,
      !!paste0("upper_", (1 - (1 - ci_level) / 2) * 100) := value + mult * se
    ) |>
    mutate(across(where(is.numeric), \(x) round(x, digits)))
}

# Effect of each model structure for each epidemiological outcome, relative to
# the unweighted average of the five structures for that outcome: one row per
# cell, with an interval from the covariance of the coefficients involved.
structure_target_effects <- function(fit, ci_level = 0.95, digits = 3) {
  cells <- structure_target_cells(fit)
  bind_cols(
    select(cells, Structure, Epi_target),
    contrast_effects(fit, cells$contrast, ci_level, digits)
  ) |>
    mutate(group_var = "Structure_by_target",
           group = paste(Structure, Epi_target, sep = ":"))
}

# Pooled effect of each model structure: the equal average of its effects for
# the two outcomes, so cases and deaths count the same however many forecasts
# each has. A contrast across the cells, not a separate term, so its interval
# accounts for the covariance between them. With sum-to-zero coding it is the
# structure's Structure coefficient, and the five pooled effects sum to zero.
structure_pooled_effects <- function(fit, ci_level = 0.95, digits = 3) {
  cells <- structure_target_cells(fit)
  structures <- unique(cells$Structure)
  contrasts <- map(structures, \(m) {
    rows <- cells$contrast[cells$Structure == m]
    Reduce(`+`, rows) / length(rows)
  })
  bind_cols(
    tibble(group_var = "Structure", effect = "Intercept", group = structures),
    contrast_effects(fit, contrasts, ci_level, digits)
  )
}

# Unadjusted effect of each model structure, from the univariate fit
# wis ~ Structure (sum-to-zero coded by fit_wis()): each structure's mean against
# the unweighted average of the five, on the same reference as the adjusted
# effects above, so the two columns of the structure table compare like with
# like. Outcomes are not adjusted for, so a structure's value is weighted by
# the cases and deaths it forecast. The intervals are naive on purpose: forecasts
# are treated as independent, as in a plain comparison of mean scores, so they
# ignore clustering within models and are much narrower than the adjusted ones.
structure_unadjusted_effects <- function(fit, ci_level = 0.95, digits = 3) {
  levels_structure <- levels(fit$model$Structure)
  X <- predict(fit,
               newdata = tibble(Structure = factor(levels_structure,
                                                levels = levels_structure)),
               type = "lpmatrix")
  contrasts <- map(seq_along(levels_structure), \(i) X[i, ] - colMeans(X))
  bind_cols(
    tibble(group_var = "Structure", effect = "Intercept", group = levels_structure),
    contrast_effects(fit, contrasts, ci_level, digits)
  )
}

# --- Random-effect structure term ---
# The primary before the fixed effect: s(Structure, Epi_target, bs = "re"). Kept for
# the sensitivity row "structure-random" (R/sensitivity/check-covariates.R).
#
# Locate the s(Structure, Epi_target) random effect and describe its cells.
#
# A separate s(Structure) main effect is deliberately NOT in that specification:
# mgcv's bs = "re" interaction is an unconstrained zero-mean prior over all
# Structure x Epi_target cells, so its target-average is exactly what a Structure main
# effect would represent. With both terms present and both penalised, the split
# between them is set by the relative variance estimates rather than by the
# data, and mgcv shrank the main effect to 0.001 edf while the interaction took
# 4.9. Dropping it removes the aliasing and leaves the cells interpretable.
structure_target_cells_re <- function(fit) {
  re_smooths <- keep(fit$smooth, \(s) inherits(s, "random.effect"))
  is_inter <- map_lgl(
    re_smooths,
    \(s) identical(sort(all.vars(s$form)), sort(c("Structure", "Epi_target")))
  )
  if (!any(is_inter)) {
    stop("Fit must contain an s(Structure, Epi_target) term.")
  }
  inter <- re_smooths[[which(is_inter)[1]]]
  labels <- strip_level_labels(
    colnames(model.matrix(inter$form, fit$model)), all.vars(inter$form)
  )
  idx <- inter$first.para:inter$last.para
  stopifnot(length(labels) == length(idx))

  # Labels read "Structure:Target" or "Target:Structure" depending on the order mgcv
  # wrote the formula, so resolve each part against the known level sets rather
  # than assuming a position.
  structures <- levels(droplevels(fit$model$Structure))
  parts <- strsplit(labels, ":", fixed = TRUE)
  cells <- tibble(
    index = idx,
    Structure = map_chr(parts, \(p) p[p %in% structures][1]),
    Epi_target = map_chr(parts, \(p) p[!p %in% structures][1])
  )
  stopifnot(!anyNA(cells$Structure), !anyNA(cells$Epi_target))
  cells
}

# Pooled effect of each structure under the random-effect term: the average of
# its two cells, with an interval from their covariance.
structure_pooled_effects_re <- function(fit, ci_level = 0.95, digits = 3) {
  cells <- structure_target_cells_re(fit)
  n_coef <- length(coef(fit))
  structures <- unique(cells$Structure)
  contrasts <- map(structures, function(m) {
    rows <- cells$index[cells$Structure == m]
    cvec <- numeric(n_coef)
    cvec[rows] <- 1 / length(rows)
    cvec
  })
  bind_cols(
    tibble(group_var = "Structure", effect = "Intercept", group = structures),
    contrast_effects(fit, contrasts, ci_level, digits)
  )
}

extract_ranef_terms <- function(fit, ci_level = 0.95, digits = 3) {
  re_smooths <- keep(fit$smooth, \(s) inherits(s, "random.effect"))
  if (length(re_smooths) == 0) {
    stop("No random-effect smooths in this fit.")
  }

  gam_coef <- coef(fit)
  gam_se <- sqrt(diag(fit$Vp))
  mult <- stats::qnorm(1 - (1 - ci_level) / 2)
  lower_name <- paste0("lower_", (1 - ci_level) / 2 * 100)
  upper_name <- paste0("upper_", (1 - (1 - ci_level) / 2) * 100)

  re_smooths |>
    map(function(s) {
      idx <- s$first.para:s$last.para
      # `fit$model` is the model frame, so factor levels match those actually fitted
      labels <- colnames(model.matrix(s$form, fit$model))
      # If this ever trips, mgcv's design-matrix construction has changed and the
      # coefficient-to-level mapping can no longer be trusted.
      stopifnot(length(labels) == length(idx))

      varnames <- all.vars(s$form)
      tibble(
        group_var = paste(varnames, collapse = ":"),
        effect = "Intercept",
        group = strip_level_labels(labels, varnames),
        value = unname(gam_coef[idx]),
        se = unname(gam_se[idx])
      ) |>
        mutate(
          !!lower_name := value - mult * se,
          !!upper_name := value + mult * se
        )
    }) |>
    list_rbind() |>
    mutate(across(where(is.numeric), \(x) round(x, digits)))
}

# Per-model effect under s(Horizon, Model, bs = "fs"): each model's deviation
# from the shared horizon curve, averaged over horizons, plus its cells of
# s(Model, Epi_target) and its team's effect s(Team), where the fit has those
# terms. There is no separate s(Model) term, because the fs term already carries
# each model's level. Team is included for every model because the split between
# team and model is not identified in teams with one model.
#
# `horizons = NULL` averages over the horizon and outcome combinations each
# model actually forecast, with equal weight per combination, so a model is
# never judged on a horizon or outcome it did not forecast. A fixed vector
# (e.g. 1) evaluates every model at those horizons, over the outcomes it
# forecast. Each effect is a linear contrast of the fs, model-by-outcome and
# team coefficients, so its interval uses the full posterior covariance.
model_horizon_effects <- function(fit, horizons = NULL, ci_level = 0.95,
                                  digits = 3) {
  fs <- keep(fit$smooth, \(s) inherits(s, "fs.interaction"))
  if (length(fs) != 1) {
    stop("Fit must contain one s(Horizon, Model, bs = \"fs\") term.")
  }
  fs <- fs[[1]]
  # Optional s(Model, Epi_target, bs = "re")
  mo <- keep(fit$smooth, \(s) inherits(s, "random.effect") &&
               identical(sort(all.vars(s$form)), c("Epi_target", "Model")))
  # Optional s(Team, bs = "re")
  team <- keep(fit$smooth, \(s) inherits(s, "random.effect") &&
                 identical(all.vars(s$form), "Team"))
  models <- levels(droplevels(fit$model$Model))

  grid <- if (is.null(horizons)) {
    distinct(fit$model, Model, Horizon, Epi_target)
  } else {
    distinct(fit$model, Model, Epi_target) |>
      cross_join(tibble(Horizon = horizons))
  }
  grid <- mutate(grid,
                 Model = factor(Model, levels = levels(fit$model$Model)),
                 Epi_target = factor(Epi_target,
                                     levels = levels(fit$model$Epi_target)))
  if (length(team) > 0) {
    grid <- mutate(grid, Team = factor(model_team(Model),
                                       levels = levels(fit$model$Team)))
    stopifnot(!anyNA(grid$Team))
  }
  blocks <- c(list(fs), mo, team)
  X <- map(blocks, \(s) PredictMat(s, grid))

  n_coef <- length(coef(fit))
  contrasts <- map(models, function(m) {
    cvec <- numeric(n_coef)
    for (b in seq_along(blocks)) {
      idx <- blocks[[b]]$first.para:blocks[[b]]$last.para
      cvec[idx] <- colMeans(X[[b]][grid$Model == m, , drop = FALSE])
    }
    cvec
  })
  bind_cols(
    tibble(group_var = "Model", effect = "Intercept", group = models),
    contrast_effects(fit, contrasts, ci_level, digits)
  )
}

# Mean row of the linear-predictor matrix over each outcome's own forecasts,
# as a named list (Cases, Deaths). Rows are processed in chunks to limit memory.
# Used to centre the per-outcome smooths and to average the outcome contrast.
outcome_mean_rows <- function(fit, data, chunk = 20000) {
  map(c(Cases = "Cases", Deaths = "Deaths"), \(o) {
    d <- data[data$Epi_target == o, ]
    rows <- split(seq_len(nrow(d)), ceiling(seq_len(nrow(d)) / chunk))
    total <- Reduce(`+`, map(rows, \(i) {
      colSums(predict(fit, newdata = d[i, ], type = "lpmatrix"))
    }))
    total / nrow(d)
  })
}

# Incidence and growth enter as one smooth per outcome (by = Epi_target), and
# mgcv centres a factor-by smooth over the pooled covariate values of both
# outcomes, not within its own. Death counts sit far below case counts, so the
# Epi_target coefficient alone compares the outcomes at an incidence deaths
# rarely reach, and each raw curve carries a level shared with the intercept.
# The two helpers below re-express both against each outcome's own forecasts.

# Deaths-versus-cases contrast averaged over each outcome's own forecasts: the
# outcome coefficient plus each outcome's incidence and growth smooths averaged
# over its own forecasts (other terms held fixed).
outcome_average_contrast <- function(fit, mean_rows, ci_level = 0.95,
                                     digits = 3) {
  cols <- grepl("^Epi_target|^s\\((Incidence|Growth)\\)", names(coef(fit)))
  cvec <- mean_rows$Deaths - mean_rows$Cases
  cvec[!cols] <- 0
  bind_cols(
    tibble(group_var = "Epi_target", group = "Deaths"),
    contrast_effects(fit, list(cvec), ci_level, digits)
  )
}

# Each outcome's incidence and growth curve relative to that outcome's average
# forecast, over its own observed range, on the link (log) scale. Each point
# is a contrast against the outcome's mean row on that smooth's columns, so the
# interval excludes the level shared with the intercept. Same columns as
# gratia::smooth_estimates(): .smooth, Epi_target, the covariate, .estimate, .se.
outcome_smooth_curves <- function(fit, data, mean_rows,
                                  covariates = c("Incidence", "Growth"),
                                  n = 200) {
  b <- coef(fit)
  expand_grid(covariate = covariates, Epi_target = c("Cases", "Deaths")) |>
    pmap(\(covariate, Epi_target) {
      label <- paste0("s(", covariate, "):Epi_target", Epi_target)
      cols <- startsWith(names(b), paste0(label, "."))
      own <- data[data$Epi_target == Epi_target, ]
      x <- seq(min(own[[covariate]]), max(own[[covariate]]), length.out = n)
      grid <- own[rep(1, n), ]
      grid[[covariate]] <- x
      X <- predict(fit, newdata = grid, type = "lpmatrix")[, cols, drop = FALSE]
      C <- sweep(X, 2, mean_rows[[Epi_target]][cols])
      tibble(.smooth = label, Epi_target = Epi_target, !!covariate := x,
             .estimate = as.numeric(C %*% b[cols]),
             .se = sqrt(rowSums((C %*% fit$Vp[cols, cols]) * C)))
    }) |>
    list_rbind()
}
