# Aim: intervals for the finite-population SD of each term of the adjusted
# model (term_sd_levels() in analysis-model.R), for the ANOVA graph
# (Gelman 2005). The SD of a set of effects has no closed-form interval, so it
# is computed once per draw of the coefficients from their posterior
# (mgcv::rmvn() with coef() and vcov() of the saved fit), over the same
# distinct values as term_sd_levels().
#
# Reads output/<scale>/fit.rds (local only, written by model_wis()) and
# output/<scale>/results.rds (for the model data, in the fit's row order).
# Writes output/<scale>/term-spread-draws.rds, which the supplement reads:
# one row per term (and outcome), with the SD of the point estimates
# (`sd_point`, as term_sd_levels()) and quantiles of the SD over draws.
#
# Run: Rscript R/term-spread-draws.R   (a few minutes)
library(here)
source(here("R", "analysis-model.R"))

# `fit`: the saved joint fit; `mf`: its model data, in row order;
# `saved_sd`: term_sd_levels() as saved with the fit, to check the point SDs.
# `keep_draws`: also return the SD of each term in every draw, as
# list(summary, draws), e.g. to pair draws across fits (R/model-variance-pcv.R)
term_spread_draws <- function(fit, mf, saved_sd, n_draws = 1000, seed = 1,
                              keep_draws = FALSE) {

  # Coefficient indices for each term label in predict(type = "terms")
  smooth_cols <- set_names(
    map(fit$smooth, \(s) s$first.para:s$last.para),
    map_chr(fit$smooth, "label")
  )
  p_labels <- attr(fit$pterms, "term.labels")
  param_cols <- set_names(map(seq_along(p_labels),
                              \(i) which(fit$assign == i)),
                          p_labels)
  term_cols <- c(smooth_cols, param_cols)
  specs <- term_sd_specs(mf, names(term_cols))

  # One data row per distinct value of each term, predicted once
  first_rows <- map(specs, \(spec) which(!duplicated(mf[spec$by])))
  rows <- sort(unique(unlist(first_rows)))
  X <- predict(fit, newdata = mf[rows, ], type = "lpmatrix")
  stopifnot(nrow(X) == length(rows), ncol(X) == length(coef(fit)))

  set.seed(seed)
  beta <- rbind(coef(fit), mgcv::rmvn(n_draws, coef(fit), vcov(fit)))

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

if (sys.nframe() == 0) {
  results <- readRDS(here("output", "log", "results.rds"))
  spread_draws <- term_spread_draws(
    fit = readRDS(here("output", "log", "fit.rds")),
    mf = results$data,
    saved_sd = results$checks$vcomp$term_sd_levels
  )
  saveRDS(spread_draws, here("output", "log", "term-spread-draws.rds"))
  print(as.data.frame(spread_draws), digits = 3)
}
