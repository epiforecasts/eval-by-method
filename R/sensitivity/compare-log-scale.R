# Compare the primary log-scale fit under three definitions of the log scale:
#   plus1_per100k     log(rate + 1), rate per 100,000: the primary until Dec 2026
#   plus0.01_per100k  log(rate + 0.01)
#   plus1_count       log(count + 1): the primary, output/log/results.rds
# Each fit's scores and incidence covariate are on the same log scale.
#
# The first two fits are inputs in output/sensitivity/log-offset/, too large to
# commit twice. The first is in git history:
#   git show db4e278:output/log/results.rds \
#     > output/sensitivity/log-offset/baseline-plus1-per100k.rds
# The second was a one-off refit (NEWS, December 2026).
#
# Writes comparison.csv and the incidence and growth curves to
# output/sensitivity/log-offset/.
# Run: Rscript R/sensitivity/compare-log-scale.R
suppressMessages({
  library(here)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(ggplot2)
})
out_dir <- here("output", "sensitivity", "log-offset")
fits <- list(
  plus1_per100k = readRDS(file.path(out_dir, "baseline-plus1-per100k.rds")),
  plus0.01_per100k = readRDS(file.path(out_dir, "plus0.01-per100k.rds")),
  plus1_count = readRDS(here("output", "log", "results.rds"))
)
fit_labels <- c(
  plus1_per100k = "log(rate per 100,000 + 1)",
  plus0.01_per100k = "log(rate per 100,000 + 0.01)",
  plus1_count = "log(count + 1), primary"
)

# Same specification and same forecasts, in the same order
key <- c("Model", "Location", "forecast_date", "Horizon", "epi_target")
walk(fits, \(r) stopifnot(
  identical(deparse(r$formula), deparse(fits$plus1_count$formula)),
  identical(as.data.frame(r$data[key]),
            as.data.frame(fits$plus1_count$data[key]))
))

# --- Effects: ratio (95% CI); * where the interval excludes 1 ---
fmt_ratio <- function(x) {
  with(x, paste0(sprintf("%.2f (%.2f–%.2f)", exp(value), exp(lower_2.5),
                         exp(upper_97.5)),
                 if_else(lower_2.5 > 0 | upper_97.5 < 0, " *", "")))
}
effects <- map(fits, \(r) {
  pooled <- r$effects |>
    ungroup() |>
    filter(group_var %in% c("Structure", "Epi_target")) |>
    transmute(quantity = if_else(group_var == "Structure", "Structure",
                                 "Outcome"),
              group = if_else(group_var == "Structure", as.character(group),
                              "Deaths vs cases"),
              model, value, lower_2.5, upper_97.5)
  cells <- r$structure_by_target |>
    ungroup() |>
    transmute(quantity = "Structure by outcome",
              group = paste(Structure, Epi_target, sep = ", "),
              model, value, lower_2.5, upper_97.5)
  x <- bind_rows(pooled, cells)
  mutate(select(x, quantity, group, model), estimate = fmt_ratio(x))
}) |>
  list_rbind(names_to = "fit")

# --- Scalars ---
adjusted <- function(r, var) {
  r$effects |>
    ungroup() |>
    filter(model == "Adjusted", group_var == var) |>
    select(group, value)
}
# Rank correlation with the same effects in the primary fit
rho_primary <- function(r, var) {
  x <- inner_join(adjusted(r, var), adjusted(fits$plus1_count, var),
                  by = "group")
  cor(x$value.x, x$value.y, method = "spearman")
}
curve_at <- function(r, outcome, p) {
  x <- filter(r$data, Epi_target == outcome)$Incidence
  sm <- filter(r$smooths, Epi_target == outcome, !is.na(Incidence))
  exp(approx(sm$Incidence, sm$.estimate, quantile(x, p))$y)
}
scalars <- map(fits, \(r) {
  by_outcome <- \(f) map_dbl(c(Cases = "Cases", Deaths = "Deaths"),
                             \(o) f(r$data$wis[r$data$epi_target == o]))
  med <- by_outcome(median)
  zero <- by_outcome(\(x) 100 * mean(x == 0))
  team <- r$checks$vcomp$team
  tribble(
    ~quantity, ~group, ~estimate,
    "Median LWIS", "Cases", sprintf("%.3f", med[["Cases"]]),
    "Median LWIS", "Deaths", sprintf("%.3f", med[["Deaths"]]),
    "Zero LWIS (%)", "Cases", sprintf("%.2f", zero[["Cases"]]),
    "Zero LWIS (%)", "Deaths", sprintf("%.2f", zero[["Deaths"]]),
    "Incidence ratio, lower quartile", "Cases",
    sprintf("%.2f", curve_at(r, "Cases", 0.25)),
    "Incidence ratio, upper quartile", "Cases",
    sprintf("%.2f", curve_at(r, "Cases", 0.75)),
    "Incidence ratio, lower quartile", "Deaths",
    sprintf("%.2f", curve_at(r, "Deaths", 0.25)),
    "Incidence ratio, upper quartile", "Deaths",
    sprintf("%.2f", curve_at(r, "Deaths", 0.75)),
    "Within-team correlation", "",
    with(team, sprintf("%.2f (%.2f–%.2f)", estimate, lower, upper)),
    "Rank correlation with primary", "Individual models",
    sprintf("%.2f", rho_primary(r, "Model")),
    "Rank correlation with primary", "Countries",
    sprintf("%.2f", rho_primary(r, "Location"))
  )
}) |>
  list_rbind(names_to = "fit")

comparison <- bind_rows(effects, scalars) |>
  mutate(model = replace_na(model, "")) |>
  pivot_wider(names_from = fit, values_from = estimate)
stopifnot(!anyNA(comparison))
write_csv(comparison, file.path(out_dir, "comparison.csv"))
print(as.data.frame(comparison), right = FALSE)

# --- Curves, each fit on its own covariate axis, over the central 98% ---
plot_curves <- function(covariate) {
  curves <- imap(fits, \(r, nm) {
    limits <- r$data |>
      group_by(Epi_target) |>
      summarise(lo = quantile(.data[[covariate]], 0.01),
                hi = quantile(.data[[covariate]], 0.99))
    r$smooths |>
      ungroup() |>
      filter(!is.na(.data[[covariate]])) |>
      left_join(limits, by = "Epi_target") |>
      filter(.data[[covariate]] >= lo, .data[[covariate]] <= hi) |>
      transmute(fit = factor(fit_labels[[nm]], fit_labels), Epi_target,
                x = .data[[covariate]], .estimate, .se)
  }) |>
    list_rbind()
  ggplot(curves, aes(x, exp(.estimate))) +
    geom_hline(yintercept = 1, linetype = 2, colour = "grey50") +
    geom_ribbon(aes(ymin = exp(.estimate - 1.96 * .se),
                    ymax = exp(.estimate + 1.96 * .se)), alpha = 0.2) +
    geom_line() +
    facet_grid(Epi_target ~ fit, scales = "free_x") +
    scale_y_log10() +
    labs(x = covariate, y = "Ratio of expected LWIS to the outcome's average") +
    theme_classic()
}
walk(c("Incidence", "Growth"), \(v) {
  ggsave(file.path(out_dir, paste0("smooths-", tolower(v), ".png")),
         plot_curves(v), width = 9, height = 5)
})
