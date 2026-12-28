library("here")
library("purrr")
library("dplyr")
library("ggplot2")
library("patchwork")
library("gammit")
source(here("R", "process-data.R"))
source(here("R", "analysis-descriptive.R"))
source(here("R", "analysis-variation.R"))

# Note plot style, to use everywhere: lineranges showing CIs should always be bars (lwd=2) surrounding a point the same colour, with lower alpha; effects shown as forest plots should order in ascending order of the point estimate, except for method (model structure) and epi outcome, which should be shown in the specified order; epi outcome should be coloured as specified throughout

plot_config <- list(
  epi_colours = c("Cases" = "#fe9929", "Deaths" = "#993404"),
  epi_levels = c("Cases", "Deaths"),
  structure_colours = c("Judgement" = "#0c2c84",
                     "Statistical" = "#225ea8",
                     "Semi-mechanistic" = "#1d91c0",
                     "Mechanistic" = "#41b6c4",
                     "Agent-based" = "#41ab5d"),
  structure_levels = structure_levels # set in process-data.R
)

# One colour per model structure, for every plot that maps structure. Models
# are filled circles with a white edge (shape 21), as in plot_model_structure()
scale_structure <- function(aesthetics = "colour") {
  scale_discrete_manual(aesthetics, values = plot_config$structure_colours,
                        breaks = plot_config$structure_levels)
}

# Fit vs observed
plot_fit_obs <- function(fit_obs, scale_label = "WIS") {
  p <- ggplot(fit_obs, aes(observed, fitted)) +
    geom_point(alpha = 0.1, size = 0.4) +
    geom_abline(slope = 1, intercept = 0, lty = 2, colour = "grey40") +
    labs(x = paste("Observed", scale_label), y = paste("Fitted", scale_label)) +
    theme(strip.background = element_blank())
  if ("epi_target" %in% names(fit_obs)) {
    # free scales (case/death WIS ranges differ) are incompatible with a fixed
    # aspect ratio, so omit coord_equal here
    p <- p + facet_wrap(~epi_target, scales = "free")
  } else {
    p <- p + coord_equal()
  }
  return(p)
}

# Partial effect of each model structure, for case and death
plot_structure_target <- function(structure_by_target) {
  structure_by_target |>
    mutate(
      # reversed: coord_flip() puts the first level at the bottom
      Structure = factor(Structure, levels = rev(plot_config$structure_levels)),
      `Epidemiological target` = factor(Epi_target,
                                        levels = c("Cases", "Deaths"))
    ) |>
    ggplot(aes(x = Structure, col = `Epidemiological target`)) +
    geom_point(aes(y = exp(value)), position = position_dodge(width = 0.6),
               size = 1.5, alpha = 0.8)+
    geom_linerange(aes(ymin = exp(lower_2.5), ymax = exp(upper_97.5)),
                   position = position_dodge(width = 0.6), lwd = 2,
                   alpha = 0.6) +
    geom_hline(yintercept = 1, lty = 2, alpha = 0.4) +
    scale_y_log10() +
    scale_colour_manual(values = plot_config$epi_colours) +
    labs(y = "Adjusted performance ratio", x = NULL,
         colour = NULL) +
    theme(legend.position = "bottom", strip.background = element_blank()) +
    coord_flip()
}

# Smooth effect of a continuous covariate (Growth or Incidence), one panel
# per outcome, as a ratio of expected LWIS to that outcome's average forecast.
# `smooths` is results$smooths (outcome_smooth_curves(), already relative to
# each outcome's average); `data` is results$data, used to limit each
# curve to the central `coverage` of that outcome's observed values.
plot_covariate_smooth <- function(smooths, data, covariate = "Growth",
                                  coverage = 0.98) {
  tails <- (1 - coverage) / 2
  observed_range <- data |>
    group_by(Epi_target = as.character(Epi_target)) |>
    summarise(lo = quantile(.data[[covariate]], tails),
              hi = quantile(.data[[covariate]], 1 - tails), .groups = "drop")
  smooths |>
    filter(grepl(paste0("^s\\(", covariate, "\\)"), .smooth)) |>
    mutate(x = .data[[covariate]]) |>
    left_join(observed_range, by = "Epi_target") |>
    filter(between(x, lo, hi)) |>
    mutate(Epi_target = factor(Epi_target, levels = plot_config$epi_levels)) |>
    ggplot(aes(x = x, y = exp(.estimate))) +
    geom_hline(yintercept = 1, lty = 2, alpha = 0.4) +
    geom_ribbon(aes(ymin = exp(.estimate - 1.96 * .se),
                    ymax = exp(.estimate + 1.96 * .se)),
                fill = "grey70", alpha = 0.6) +
    geom_line() +
    facet_wrap(~Epi_target, scales = "free_x") +
    scale_y_log10(breaks = c(0.5, 0.6, 0.7, 0.8, 0.9, 1, 1.25, 1.5, 2)) +
    labs(x = covariate, y = "Adjusted performance ratio") +
    theme(strip.background = element_blank())
}

# Ratio of expected LWIS (95% CI) read off a smooth at given covariate values,
# by linear interpolation on the saved grid
smooth_ratio_at <- function(smooths, covariate = "Growth",
                            at = c(-0.2, 0, 0.2)) {
  smooths |>
    filter(grepl(paste0("^s\\(", covariate, "\\)"), .smooth)) |>
    group_by(Epi_target) |>
    reframe(
      at = at,
      est = approx(.data[[covariate]], .estimate, xout = at)$y,
      se = approx(.data[[covariate]], .se, xout = at)$y
    ) |>
    mutate(ratio = exp(est), lower = exp(est - 1.96 * se),
           upper = exp(est + 1.96 * se),
           ratio_ci = sprintf("%.2f (%.2f-%.2f)", ratio, lower, upper))
}

# Ratios at each outcome's own quantiles of the covariate, labelled by
# quantile (e.g. q25), for quoting in the text
smooth_ratio_quantiles <- function(smooths, data, covariate = "Growth",
                                   probs = c(0.25, 0.5, 0.75)) {
  map(c("Cases", "Deaths"), \(o) {
    x <- data[[covariate]][as.character(data$Epi_target) == o]
    smooth_ratio_at(filter(smooths, Epi_target == o), covariate,
                    at = unname(quantile(x, probs))) |>
      mutate(quantile = paste0("q", probs * 100))
  }) |>
    list_rbind()
}

# Variant phases in temporal order, by the median forecast date of the
# forecasts in each phase (`data` is results$data)
variant_phase_order <- function(data) {
  start <- tapply(as.Date(data$forecast_date), as.character(data$VariantPhase),
                  median)
  names(sort(start))
}

# Group levels listed top to bottom of a forest plot. `order`: NULL keeps the
# order the groups appear in; "value" sorts by the adjusted estimate, best
# (lowest) at the top; a character vector gives the levels directly.
effect_order <- function(effects, order = NULL) {
  if (is.null(order)) {
    return(unique(as.character(effects$group)))
  }
  if (identical(order, "value")) {
    adjusted <- filter(effects, model == "Adjusted")
    return(as.character(adjusted$group[order(adjusted$value)]))
  }
  stopifnot(setequal(order, unique(as.character(effects$group))))
  order
}

# All effects (used in supplement). `models` picks the fits shown ("Adjusted",
# "Unadjusted"); `order` as in effect_order()
plot_effects <- function(random_effects,
                         variables = NULL,
                         models = c("Adjusted", "Unadjusted"),
                         order = NULL,
                         y_label = "Performance ratio vs average") {
  if(is.null(variables)){variables <- unique(random_effects$group_var)}

  # Colour separates the variables when several are shown together
  colour_scale <- if (length(variables) > 1) {
    scale_colour_viridis_d("B", guide = "none")
  } else {
    scale_colour_manual(values = "grey30", guide = "none")
  }

  effects <- random_effects |>
    filter(group_var %in% variables, model %in% models)
  # reversed: coord_flip() puts the first level at the bottom
  levels_top <- effect_order(effects, order)

  effects |>
    mutate(group = factor(group, levels = rev(levels_top)),
           Model = factor(model, levels = c("Adjusted", "Unadjusted"))) |>
    ggplot(aes(x = group, shape = Model, col = group_var)) +
    geom_point(aes(y = exp(value)),
               position = position_dodge(width=1)) +
    geom_linerange(aes(ymin = exp(lower_2.5), ymax = exp(upper_97.5),),
                   position = position_dodge(width=1), lwd = 2, alpha = 0.7) +
    geom_hline(yintercept = 1, lty = 2, alpha = 0.25) +
    scale_y_log10(breaks = c(0.5, 0.6, 0.7, 0.8, 0.9, 1, 1.1, 1.25, 1.5, 2)) +
    scale_shape_manual(values = c("Adjusted" = 16, "Unadjusted" = 1),
                       guide = if (length(models) > 1) "legend" else "none") +
    labs(y = y_label, x = NULL,
         colour = NULL, shape = NULL) +
    colour_scale +
    theme(legend.position = "bottom", strip.background = element_blank()) +
    coord_flip()
}

# The adjusted model's raw partial effects (log scale of the linear predictor,
# 95% CI) as one row per level, with each as a ratio: for
# plot_raw_effects() and the supplement CSV. Terms run outcome, variant phase,
# country, model structure, model; within a term, countries and models from
# lowest (best) estimate, structures in the set order, variant phases in
# `variant_order` (variant_phase_order()). `model_labels`, a vector of labels
# named by model (e.g. `setNames(ranks$label, ranks$group)` from
# rank_models()), replaces model names, to anonymise them.
raw_effects_table <- function(random_effects, variant_order,
                              model_labels = NULL) {
  effects <- filter(random_effects, model == "Adjusted")
  terms <- c(Epi_target = "Outcome", VariantPhase = "Variant phase",
             Location = "Country", Structure = "Model structure",
             Model = "Model")
  stopifnot(setequal(unique(effects$group_var), names(terms)))
  if (!is.null(model_labels)) {
    is_model <- effects$group_var == "Model"
    stopifnot(all(effects$group[is_model] %in% names(model_labels)),
              !anyDuplicated(model_labels[effects$group[is_model]]))
    effects$group[is_model] <- unname(model_labels[effects$group[is_model]])
  }
  orders <- list(Epi_target = NULL, VariantPhase = variant_order,
                 Location = "value", Structure = plot_config$structure_levels,
                 Model = "value")
  map(names(terms), \(v) {
    x <- filter(effects, group_var == v)
    x[match(effect_order(x, orders[[v]]), x$group), ]
  }) |>
    list_rbind() |>
    transmute(term = unname(terms[group_var]),
              level = group,
              estimate = value,
              lower = lower_2.5,
              upper = upper_97.5,
              ratio = round(exp(value), 3),
              ratio_lower = round(exp(lower_2.5), 3),
              ratio_upper = round(exp(upper_97.5), 3))
}

# Forest plot of raw partial effects from raw_effects_table(), one facet per
# term in the table's order: target terms on the left, forecaster terms on
# the right
plot_raw_effects <- function(effects_table) {
  panel <- function(terms) {
    effects <- filter(effects_table, term %in% terms)
    stopifnot(!anyDuplicated(effects$level))
    effects |>
      mutate(level = factor(level, levels = rev(level)),
             term = factor(term, levels = terms)) |>
      ggplot(aes(x = estimate, y = level)) +
      geom_vline(xintercept = 0, lty = 2, alpha = 0.4) +
      geom_linerange(aes(xmin = lower, xmax = upper),
                     linewidth = 2, alpha = 0.4, colour = "grey30") +
      geom_point(colour = "grey30", size = 1.2) +
      facet_grid(term ~ ., scales = "free_y", space = "free_y",
                 switch = "y") +
      labs(x = "Partial effect, log scale", y = NULL) +
      theme(strip.background = element_blank(),
            strip.placement = "outside",
            strip.text.y.left = element_text(angle = 0, hjust = 1),
            axis.text.y = element_text(size = 7))
  }
  panel(c("Outcome", "Variant phase", "Country")) |
    panel(c("Model structure", "Model"))
}

# Individual models before and after adjustment ---------------------------
# Individual-model effects come in two versions: "Unadjusted" from a univariate
# model with s(Model) alone, and "Adjusted" from the joint model
# Adjusted effect of each model, ordered by that effect but labelled by the
# model's unadjusted rank
plot_models <- function(random_effects, ranks, x_labels = TRUE) {
  effects <- random_effects |>
    filter(group_var == "Model") |>
    left_join(select(ranks, group, rank_unadjusted, classification),
              by = "group") |>
    mutate(label = paste("Unadjusted rank", rank_unadjusted))
  # Levels run from worst to best adjusted effect: coord_flip() then puts the
  # best-performing model at the top.
  label_levels <- effects |>
    filter(model == "Adjusted") |>
    arrange(desc(value)) |>
    pull(label)
  plot <- effects |>
    mutate(label = factor(label, levels = label_levels)) |>
    ggplot(aes(x = label, colour = classification, fill = classification)) +
    geom_linerange(aes(ymin = exp(lower_2.5), ymax = exp(upper_97.5)),
                   linewidth = 2, alpha = 0.4) +
    geom_point(aes(y = exp(value)), shape = 21, colour = "white",
               stroke = 0.3, size = 2.4) +
    geom_hline(yintercept = 1, lty = 2) +
    labs(y = "Adjusted performance ratio", x = "",
         colour = NULL, fill = NULL) +
    scale_y_log10() +
    scale_structure(c("colour", "fill")) +
    guides(colour = guide_legend(nrow = 2), fill = guide_legend(nrow = 2)) +
    theme(
      legend.position = "bottom",
      legend.margin = margin(t = 0, b = 0),
      strip.background = element_blank()
    ) +
    coord_flip()
  if (!x_labels) {
    plot <- plot +
      theme(
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank()
      )
  }
  return(plot)
}

# Rank 1 is the best-performing model. The unadjusted and adjusted ranks use
# the model's total difference from average (`total` from
# model_total_effects()): unadjusted, the univariate model effect; adjusted,
# the model's own effect plus its team's and its structure's. Adjustment then
# changes only what is attributed to the targets. The pairwise rank uses
# pairwise relative skill on LWIS (`relative`, from model_relative_lwis()).
# Anonymised labels are the structure and an index within it, in order of
# unadjusted rank: a number by default ("Statistical 3"), or with
# `label_index = "letter"` a letter ("Statistical C"), so that tables of ranks
# carry no number in the label that could be read as a rank.
rank_models <- function(results, relative = model_relative_lwis(results),
                        anonymise = TRUE,
                        label_index = c("number", "letter")) {
  label_index <- match.arg(label_index)
  classification <- classify_models() |>
    select(group = model, classification)
  ranks <- model_total_effects(results) |>
    select(model, group, total) |>
    tidyr::pivot_wider(names_from = model, values_from = total) |>
    left_join(select(relative, group = Model, Pairwise = relative_wis),
              by = "group")
  stopifnot(!anyNA(ranks$Pairwise))
  ranks <- ranks |>
    mutate(
      rank_unadjusted = rank(Unadjusted, ties.method = "first"),
      rank_pairwise = rank(Pairwise, ties.method = "first"),
      rank_adjusted = rank(Adjusted, ties.method = "first"),
      rank_change = rank_unadjusted - rank_adjusted
    ) |>
    left_join(classification, by = "group")
  if (anonymise) {
    ranks <- ranks |>
      arrange(classification, rank_unadjusted) |>
      group_by(classification) |>
      mutate(index = row_number()) |>
      ungroup()
    stopifnot(label_index == "number" || max(ranks$index) <= 26)
    ranks <- ranks |>
      mutate(label = paste(classification,
                           if (label_index == "letter") LETTERS[index]
                           else index)) |>
      select(-index)
  } else {
    ranks <- mutate(ranks, label = group)
  }
  return(ranks)
}

# Summary statistics comparing two rankings from rank_models() (`from`, `to`:
# "unadjusted", "pairwise" or "adjusted"), so the text tracks the fit.
# Kendall's tau is the share of pairs of models that both rankings put in the
# same order minus the share they put in opposite orders: 0 if the rankings
# were unrelated, 1 if identical. Its interval comes from the Fisher
# z-transformation of tau with variance 0.437 / (n - 4) (Fieller, Hartley and
# Pearson 1957). `n_top_both` counts models in the top `top_n` of both.
summarise_ranks <- function(ranks, from = "unadjusted", to = "adjusted",
                            top_n = 10) {
  rank_from <- ranks[[paste0("rank_", from)]]
  rank_to <- ranks[[paste0("rank_", to)]]
  stopifnot(!is.null(rank_from), !is.null(rank_to))
  n <- nrow(ranks)
  tau <- cor(rank_from, rank_to, method = "kendall")
  tau_ci <- tanh(atanh(tau) + c(-1, 1) * qnorm(0.975) * sqrt(0.437 / (n - 4)))
  list(
    n = n,
    kendall = tau,
    kendall_ci = tau_ci,
    # kept for the lab-meeting slides
    spearman = cor(rank_from, rank_to, method = "spearman"),
    top_n = top_n,
    n_top_both = sum(rank_from <= top_n & rank_to <= top_n)
  )
}

# Each model's difference from average, unadjusted and adjusted, as one value
# (`total`, log scale). The adjusted value adds the effect of the model's
# structure to the model's own effect, which already includes its team's, averaged over the horizon and outcome
# combinations it forecast, as model_horizon_effects() does. `outcomes` lists
# the outcomes each model forecast.
model_total_effects <- function(results) {
  structure <- results$data |>
    distinct(Model, Structure, Horizon, Epi_target) |>
    mutate(across(c(Model, Structure, Epi_target), as.character)) |>
    left_join(select(results$structure_by_target, Structure, Epi_target,
                     structure_value = value),
              by = c("Structure", "Epi_target")) |>
    group_by(group = Model, Structure) |>
    summarise(structure_value = mean(structure_value),
              outcomes = paste(sort(unique(Epi_target)), collapse = " and "),
              .groups = "drop")
  stopifnot(!anyNA(structure$structure_value))
  results$effects |>
    filter(group_var == "Model") |>
    left_join(structure, by = "group") |>
    mutate(total = if_else(model == "Adjusted",
                           value + structure_value, value))
}

# ANOVA graph (Gelman 2005): one row per term of term_spread(), the
# finite-population SD of its values with 50% (thick) and 95% (thin) intervals
# from simulation (term_spread_draws() in R/analysis-variation.R;
# `spread_draws`), grouped by DAG node (`node` from term_spread()): forecast
# target and observed epidemic conditions, each sorted by the median; then the
# model terms from the top level down (structure, individual model, individual
# model by horizon); then one approximate row for the individual forecast,
# the Tweedie variance converted to the log scale at the mean expected LWIS
# (`var_dist` from variance_components() in R/analysis-model.R; Nakagawa et
# al. 2017), drawn as an open point with no interval. Structure is shown
# pooled over outcomes only: the SD of its five noisy estimates overstates
# their spread, which its interval and the caption flag.
plot_term_spread <- function(results, spread_draws) {
  model_order <- c("Model structure", "Individual model",
                   "Individual model by horizon, cases",
                   "Individual model by horizon, deaths")
  error_label <- "Individual forecast (approximate)"
  spread <- term_spread(results) |>
    filter(!(term == "Structure" & !is.na(outcome))) |>
    left_join(select(spread_draws, term, outcome, starts_with("q")),
              by = c("term", "outcome"))
  stopifnot(!anyNA(spread$q50), all(model_order %in% spread$label))
  spread <- bind_rows(
    spread,
    tibble(label = error_label, node = "Error",
           q50 = sqrt(results$checks$vcomp$var_dist)))
  # free-y facets draw levels bottom up: within the model facet, structure on
  # top; elsewhere, the largest median on top
  other <- filter(spread, node %in% c("Forecast target",
                                      "Observed epidemic conditions"))
  levels <- c(error_label, rev(model_order), other$label[order(other$q50)])
  spread <- spread |>
    mutate(node = factor(node, levels = c("Forecast target",
                                          "Observed epidemic conditions",
                                          "Model", "Error")),
           label = factor(label, levels = levels),
           error = node == "Error")
  stopifnot(!anyNA(spread$label), !anyNA(spread$node))

  ggplot(spread, aes(y = label)) +
    geom_linerange(aes(xmin = q2.5, xmax = q97.5), linewidth = 0.6,
                   alpha = 0.5, colour = "grey30", na.rm = TRUE) +
    geom_linerange(aes(xmin = q25, xmax = q75), linewidth = 2, alpha = 0.5,
                   colour = "grey30", na.rm = TRUE) +
    geom_point(aes(x = q50, shape = error), size = 2, stroke = 0.8,
               colour = "grey30") +
    facet_grid(rows = vars(node), scales = "free_y", space = "free_y",
               labeller = labeller(node = label_wrap_gen(14))) +
    scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1), guide = "none") +
    scale_x_continuous(
      sec.axis = sec_axis(~ exp(.), name = "As a ratio",
                          breaks = c(1, 1.1, 1.25, 1.5, 2))
    ) +
    expand_limits(x = 0) +
    labs(x = "Standard deviation (log scale)", y = NULL) +
    theme_classic(base_size = 11) +
    theme(strip.background = element_blank(),
          strip.text.y = element_text(angle = 0, hjust = 0),
          panel.spacing.y = unit(0.6, "lines"))
}

# Performance by structure in three steps, in one row sharing the structure
# axis: raw scores (A), the adjusted effect of each structure (B), and what
# remains for each model once its structure is removed (C). A draws one-sided densities of log LWIS above each structure's
# baseline, with height scaled by the square root of the number of forecasts,
# then each model's mean LWIS (point, sized by forecasts) and each structure's
# mean (diamond) on that baseline: a structure's mean weights its models by how
# many forecasts they made. B and C share a ratio axis. Densities exclude
# scores of 0, which a log axis cannot show; the means include them.
plot_model_structure <- function(results) {
  # reversed: first structure at the top
  levs <- rev(plot_config$structure_levels)
  by_structure <- function(x) factor(x, levels = levs)
  baseline <- function(x) match(as.character(x), levs)
  x_lim <- c(0.002, 5)
  ridge_height <- 0.62

  structure_theme <- theme(legend.position = "none",
                           plot.title = element_text(size = 10, hjust = 0.5))
  ref_line <- geom_vline(xintercept = 1, lty = 2, colour = "grey50")
  diamonds <- function(data, mapping) {
    geom_point(data = data, mapping = mapping, shape = 23, colour = "black",
               stroke = 0.5, size = 3.2)
  }
  model_points <- function(data, mapping) {
    geom_point(data = data, mapping = mapping, shape = 21, colour = "white",
               stroke = 0.3, alpha = 0.5)
  }

  scores <- mutate(results$data, Structure = by_structure(Structure))
  model_means <- scores |>
    group_by(Model, Structure) |>
    summarise(wis = mean(wis), n = n(), .groups = "drop") |>
    mutate(y = baseline(Structure))
  structure_means <- scores |>
    group_by(Structure) |>
    summarise(wis = mean(wis), n = n()) |>
    mutate(y = baseline(Structure))
  densities <- scores |>
    filter(wis > 0) |>
    group_by(Structure) |>
    group_modify(\(d, k) {
      dens <- density(log10(d$wis), n = 512,
                      from = log10(x_lim[1]), to = log10(x_lim[2]))
      tibble(x = 10^dens$x, d = dens$y)
    }) |>
    ungroup() |>
    left_join(select(structure_means, Structure, n), by = "Structure") |>
    mutate(h = d * sqrt(n / max(n)),
           h = h / max(h) * ridge_height,
           base = baseline(Structure),
           top = base + h)

  # area by number of forecasts, with a floor so small models stay visible;
  # shared by A and C
  size_scale <- scale_size(range = c(1, 6.5), limits = c(0, max(model_means$n)),
                           breaks = c(100, 1000, 5000, 15000),
                           labels = scales::comma, name = "Forecasts per model")

  # one structure axis for all three panels, on A's ridge baselines
  structure_y <- scale_y_continuous(
    breaks = seq_along(levs), labels = levs,
    limits = c(0.75, length(levs) + ridge_height + 0.05), expand = c(0, 0))

  p_raw <- ggplot() +
    geom_ribbon(data = densities,
                aes(x = x, ymin = base, ymax = top, group = Structure),
                fill = "grey90", colour = "grey60", linewidth = 0.3) +
    model_points(model_means, aes(x = wis, y = y, fill = Structure, size = n)) +
    diamonds(structure_means, aes(x = wis, y = y, fill = Structure)) +
    size_scale +
    scale_x_log10(breaks = c(0.01, 0.1, 1), labels = c("0.01", "0.1", "1"),
                  expand = c(0, 0)) +
    structure_y +
    # crop the long tails; forecasts outside are in the means
    coord_cartesian(xlim = x_lim) +
    scale_structure("fill") +
    guides(fill = "none",
           size = guide_legend(override.aes = list(fill = "grey50",
                                                   alpha = 0.6))) +
    labs(x = "Observed LWIS (unadjusted)", y = NULL,
         title = "Variation in forecast performance,\naveraged per model or structure") +
    structure_theme +
    theme(legend.position = "bottom", legend.direction = "horizontal",
          legend.title = element_text(size = 8),
          legend.text = element_text(size = 7),
          legend.margin = margin(0, 0, 0, 0))

  structure_effects <- results$effects |>
    filter(group_var == "Structure", model == "Adjusted") |>
    mutate(Structure = by_structure(group),
           ratio = exp(value), lower = exp(lower_2.5), upper = exp(upper_97.5))
  # each model's own adjusted effect, averaged over the horizons and outcomes
  # it forecast, without its structure's effect
  model_effects <- results$effects |>
    filter(group_var == "Model", model == "Adjusted") |>
    select(Model = group, value) |>
    inner_join(select(model_means, Model, Structure, n), by = "Model") |>
    mutate(ratio = exp(value))
  stopifnot(nrow(model_effects) == nrow(model_means))

  ratio_x <- scale_x_log10(limits = range(structure_effects$lower,
                                          structure_effects$upper,
                                          model_effects$ratio),
                           breaks = c(0.5, 0.75, 1, 1.5, 2))

  p_structure <- ggplot(structure_effects, aes(y = baseline(Structure))) +
    ref_line +
    geom_linerange(aes(xmin = lower, xmax = upper, colour = Structure),
                   linewidth = 2, alpha = 0.4) +
    diamonds(structure_effects, aes(x = ratio, fill = Structure)) +
    ratio_x +
    structure_y +
    scale_structure("fill") +
    scale_structure("colour") +
    labs(x = "Adjusted ratio", y = NULL,
         title = "Between-structure variation") +
    structure_theme +
    theme(axis.text.y = element_blank())

  p_model <- ggplot(model_effects, aes(x = ratio, y = baseline(Structure))) +
    ref_line +
    model_points(NULL, aes(fill = Structure, size = n)) +
    size_scale +
    guides(size = "none") +
    ratio_x +
    structure_y +
    scale_structure("fill") +
    labs(x = "Adjusted ratio", y = NULL,
         title = "Between-model variation within structures") +
    structure_theme +
    theme(axis.text.y = element_blank())

  # one row: B and C share A's structure axis
  (p_raw | p_structure | p_model) +
    patchwork::plot_layout(widths = c(1.3, 1, 1)) +
    patchwork::plot_annotation(tag_levels = "A")
}

# One row per model for plot_model_variation() and its interactive version:
# ranks from rank_models(), with the model's structure, the outcomes it
# forecast, and whether it is in the top `top_n` of the adjusted ranking, the
# pairwise ranking, or both. Unadjusted and Adjusted are log ratios to the
# average model, including the structure's effect (`total` from
# model_total_effects()).
model_variation_data <- function(results, ranks = rank_models(results),
                                 top_n = 10) {
  totals <- model_total_effects(results) |>
    distinct(group, Structure, outcomes) |>
    mutate(Structure = factor(Structure, levels = plot_config$structure_levels),
           outcomes = recode(outcomes, "Cases and Deaths" = "Both",
                             Cases = "Cases only", Deaths = "Deaths only"),
           outcomes = factor(outcomes,
                             levels = c("Both", "Cases only", "Deaths only")))
  variation <- ranks |>
    left_join(totals, by = "group") |>
    mutate(top_group = case_when(
      rank_adjusted <= top_n & rank_pairwise <= top_n ~ "Both",
      rank_adjusted <= top_n ~ "Adjusted",
      rank_pairwise <= top_n ~ "Pairwise",
      .default = "Neither"
    ),
    top_group = factor(top_group,
                       levels = c("Adjusted", "Pairwise", "Both", "Neither")))
  stopifnot(nrow(variation) == nrow(ranks), !anyNA(variation$outcomes))
  variation
}

# Colours and labels for the top-`top_n` groups in model_variation_data()
top_group_scale <- function(top_n) {
  list(colours = c(Adjusted = "#0072B2", Pairwise = "#E69F00",
                   Both = "#009E73", Neither = "grey75"),
       labels = c(Adjusted = paste("Top", top_n, "adjusted only"),
                  Pairwise = paste("Top", top_n, "pairwise only"),
                  Both = paste("Top", top_n, "in both"),
                  Neither = "Neither"))
}

# model_variation_data() with one row per model and ranking, for the slopegraph
rank_lines <- function(variation) {
  variation |>
    select(group, label, Structure, top_group, Unadjusted = rank_unadjusted,
           Pairwise = rank_pairwise, Adjusted = rank_adjusted) |>
    tidyr::pivot_longer(c(Unadjusted, Pairwise, Adjusted), names_to = "fit",
                        values_to = "rank") |>
    mutate(fit = factor(fit, levels = c("Unadjusted", "Pairwise", "Adjusted")))
}

# Each model's performance before and after adjustment, and the parts between,
# one row per model and part, as log ratios centred on the mean of the 47
# models. `unadjusted` and `adjusted` are the two axes of panel A of
# plot_model_variation() (`adjusted` = structure + own). The parts follow the
# DAG nodes (R/dag-check.R): the forecast target (outcome, forecast week,
# horizon, country) and observed epidemic conditions (variant phase,
# incidence, growth), each the model's average contribution over its own
# forecasts from the shared terms only (`target_terms$per_model`, from
# run_target_terms() in R/analysis-variation.R), which together account for a
# model's distance from the diagonal of panel A; model structure
# (`structure_value` from model_total_effects(), relative to the average
# structure, averaged over the outcomes the model forecast); and the
# individual model (model + participant, relative to its structure, including
# its own horizon curve). Parts are correlated between models, so their SDs do
# not add. `role` separates the two axes from the parts.
model_decomposition <- function(results, target_terms) {
  parts <- c(unadjusted = "Unadjusted\n(panel A, x-axis)",
             target = "Forecast target\n(country, horizon, outcome, week)",
             conditions = "Observed epidemic conditions\n(incidence, growth, variant phase)",
             structure = "Model structure",
             own = "Individual model",
             adjusted = "Adjusted: structure + individual\n(panel A, y-axis)")
  totals <- model_total_effects(results)
  wide <- filter(totals, model == "Unadjusted") |>
    select(Model = group, unadjusted = value) |>
    inner_join(filter(totals, model == "Adjusted") |>
                 select(Model = group, Structure, own = value,
                        structure = structure_value, adjusted = total),
               by = "Model") |>
    inner_join(transmute(target_terms$per_model, Model,
                         target = Outcome + `Forecast week` +
                           `Forecast horizon` + Country,
                         conditions = `Variant phase` + Incidence + Growth),
               by = "Model")
  stopifnot(nrow(wide) == n_distinct(results$data$Model),
            isTRUE(all.equal(wide$adjusted, wide$structure + wide$own)))
  wide |>
    tidyr::pivot_longer(all_of(names(parts)), names_to = "part") |>
    mutate(value = value - mean(value), .by = part) |>
    mutate(label = factor(parts[part], levels = rev(parts)),
           role = if_else(part %in% c("unadjusted", "adjusted"), "axis",
                          "part"),
           Structure = factor(Structure,
                              levels = plot_config$structure_levels))
}

# Variation between individual models before and after adjustment, in three
# panels that build on each other. A: each model's ratio to the average model
# unadjusted (x) against adjusted (y), including its structure's effect
# (`total` from model_total_effects()), shaped by the outcomes it forecast.
# B: the SD between models at three steps, unadjusted, adjusted for the
# forecast target, and adjusted for target and structure, each segment
# labelled with its proportional change in variance (`pcv`, from run_pcv() in
# R/analysis-variation.R). C: each model's ratio unadjusted (A's x-axis) and
# adjusted (A's y-axis), with the parts between (model_decomposition()), a box
# per row across the 47 models.
plot_model_variation <- function(results, pcv, target_terms) {
  panel_theme <- theme(plot.title = element_text(size = 10, hjust = 0.5),
                       legend.position = "bottom",
                       legend.margin = margin(0, 0, 0, 0),
                       legend.text = element_text(size = 8))
  pcv_colour <- "grey30"
  variation <- model_variation_data(results)

  ratio_lim <- exp(range(variation$Unadjusted, variation$Adjusted))
  ratio_breaks <- c(0.25, 0.5, 1, 2, 4)
  p_ratio <- ggplot(variation, aes(x = exp(Unadjusted), y = exp(Adjusted))) +
    geom_hline(yintercept = 1, lty = 3, colour = "grey60") +
    geom_vline(xintercept = 1, lty = 3, colour = "grey60") +
    geom_abline(slope = 1, intercept = 0, lty = 2, colour = "grey50") +
    geom_point(aes(fill = Structure, shape = outcomes), colour = "white",
               stroke = 0.3, size = 2.6) +
    scale_x_log10(limits = ratio_lim, breaks = ratio_breaks) +
    scale_y_log10(limits = ratio_lim, breaks = ratio_breaks) +
    scale_shape_manual(values = c(21, 24, 22)) +
    scale_structure("fill") +
    coord_equal() +
    guides(fill = guide_legend(nrow = 1, override.aes = list(shape = 21)),
           shape = guide_legend(nrow = 1, override.aes = list(fill = "grey50"))) +
    labs(x = "Unadjusted ratio", y = "Adjusted ratio", fill = NULL,
         shape = NULL, title = "Each model's ratio to the average model") +
    theme_classic(base_size = 11) +
    panel_theme

  steps <- c("Unadjusted", "Adjusted\nfor target", "+ model\nstructure")
  sd <- pcv$sd |>
    mutate(step = factor(steps, levels = steps))
  stopifnot(identical(pcv$sd$fit, c("V0", "V1", "V2")),
            identical(pcv$pcv$pcv[1:2], c("target", "structure")))
  seg <- pcv$pcv[1:2, ] |>
    mutate(x = c(1.5, 2.5),
           y = (sd$median[1:2] + sd$median[2:3]) / 2,
           lab = sprintf("%.0f%%\n(%.0f to %.0f)", 100 * median,
                         100 * lower, 100 * upper))
  p_pcv <- ggplot(sd, aes(x = step, y = median)) +
    geom_line(aes(group = 1), colour = pcv_colour, alpha = 0.5) +
    geom_linerange(aes(ymin = lower, ymax = upper), colour = pcv_colour,
                   linewidth = 2, alpha = 0.4) +
    geom_point(colour = pcv_colour, size = 2) +
    geom_text(data = seg, aes(x = x, y = y, label = lab), size = 2.8,
              vjust = -0.3, lineheight = 0.9) +
    expand_limits(y = 0) +
    labs(x = NULL, y = "SD between models (log scale)",
         title = "Change in variance between models") +
    theme_classic(base_size = 11) +
    panel_theme

  # every row is a box over the 47 models, each counted once; the two axes of
  # A in white with a dark outline, the parts between in grey, separated by
  # thin lines
  parts <- model_decomposition(results, target_terms)
  n_rows <- nlevels(parts$label)
  p_parts <- ggplot(parts, aes(x = exp(value), y = label)) +
    geom_vline(xintercept = 1, lty = 2, colour = "grey50") +
    geom_hline(yintercept = c(1.5, n_rows - 0.5), colour = "grey85",
               linewidth = 0.3) +
    geom_boxplot(aes(fill = role, colour = role, linewidth = role),
                 width = 0.45, outlier.size = 0.8) +
    scale_fill_manual(values = c(axis = "white", part = "grey90"),
                      guide = "none") +
    scale_colour_manual(values = c(axis = "black", part = "grey40"),
                        guide = "none") +
    scale_discrete_manual("linewidth", values = c(axis = 0.6, part = 0.35),
                          guide = "none") +
    scale_x_log10(breaks = ratio_breaks) +
    labs(x = "Ratio to the average model", y = NULL,
         title = "Each model's performance, and its parts") +
    theme_classic(base_size = 11) +
    panel_theme

  (p_ratio | p_pcv | p_parts) +
    patchwork::plot_layout(widths = c(1.2, 0.8, 1), guides = "collect") +
    patchwork::plot_annotation(tag_levels = "A") &
    theme(legend.position = "bottom", legend.box = "horizontal")
}

# Target mix between models, per term (Supplement): each model's average
# contribution of each shared target term over its own forecasts
# (`target_terms$per_model`), centred on the mean of the 47 models, as a box
# per term; grouped by DAG node; labelled with the SD between models (median
# and 95% interval over draws of the coefficients, `target_terms$summary`).
plot_target_mix <- function(target_terms) {
  nodes <- c("Outcome" = "Forecast target", "Forecast week" = "Forecast target",
             "Forecast horizon" = "Forecast target",
             "Country" = "Forecast target",
             "Variant phase" = "Observed epidemic conditions",
             "Incidence" = "Observed epidemic conditions",
             "Growth" = "Observed epidemic conditions")
  summ <- target_terms$summary |>
    filter(term %in% names(nodes)) |>
    mutate(node = factor(nodes[term], levels = unique(nodes)),
           lab = sprintf("SD %.2f (%.2f to %.2f)", q50, q2.5, q97.5))
  levs <- summ$term[order(summ$q50)]
  summ <- mutate(summ, term = factor(term, levels = levs))
  per_model <- target_terms$per_model |>
    select(Model, all_of(names(nodes))) |>
    tidyr::pivot_longer(-Model, names_to = "term", values_to = "contrib") |>
    mutate(log_ratio = contrib - mean(contrib), .by = term) |>
    mutate(node = factor(nodes[term], levels = unique(nodes)),
           term = factor(term, levels = levs))
  stopifnot(n_distinct(per_model$Model) == 47)

  ggplot(per_model, aes(x = exp(log_ratio), y = term)) +
    geom_vline(xintercept = 1, lty = 2, colour = "grey50") +
    geom_boxplot(width = 0.4, fill = "grey90", colour = "grey30",
                 linewidth = 0.4, outlier.size = 0.8,
                 outlier.colour = "grey40") +
    geom_text(data = summ, aes(x = Inf, y = term, label = lab), hjust = 1,
              vjust = -0.9, size = 2.6, colour = "grey30") +
    facet_grid(rows = vars(node), scales = "free_y", space = "free_y") +
    scale_x_log10(breaks = c(0.6, 0.75, 1, 1.25, 1.5)) +
    labs(x = "Target difficulty relative to the average model (ratio)",
         y = NULL) +
    theme_classic(base_size = 11) +
    theme(strip.background = element_blank(),
          panel.spacing.y = unit(0.6, "lines"))
}

# Interactive version of plot_model_variation() for the web supplement, with
# plotly. Hovering over a model in either panel shows its label (anonymised
# by rank_models() unless anonymise = FALSE), structure, outcomes and values,
# and highlights the same model in both panels; double-click clears it.
plot_model_variation_interactive <- function(results,
                                             ranks = rank_models(results),
                                             top_n = 10) {
  variation <- model_variation_data(results, ranks, top_n) |>
    mutate(hover = paste0(
      "<b>", label, "</b><br>", Structure, ", ", tolower(outcomes),
      "<br>Ratio unadjusted ", sprintf("%.2f", exp(Unadjusted)),
      ", adjusted ", sprintf("%.2f", exp(Adjusted)),
      "<br>Rank unadjusted ", rank_unadjusted, ", pairwise ", rank_pairwise,
      ", adjusted ", rank_adjusted),
      symbol = c(Both = "circle", "Cases only" = "triangle-up",
                 "Deaths only" = "square")[as.character(outcomes)])
  top_scale <- top_group_scale(top_n)
  lines <- rank_lines(variation) |>
    left_join(select(variation, group, hover), by = "group") |>
    mutate(top_group = factor(top_scale$labels[as.character(top_group)],
                              levels = top_scale$labels))
  n_models <- nrow(variation)
  # one crosstalk group across both panels links the highlighting
  key_group <- "model-variation"
  ratio_lim <- log10(exp(range(variation$Unadjusted, variation$Adjusted))) +
    c(-0.05, 0.05)
  ratio_breaks <- c(0.25, 0.5, 1, 2, 4)
  ref_line <- function(x0, y0, x1, y1, dash) {
    list(type = "line", x0 = x0, y0 = y0, x1 = x1, y1 = y1, xref = "x",
         yref = "y", line = list(color = "grey", width = 1, dash = dash))
  }

  p_ratio <- plotly::highlight_key(variation, ~label, group = key_group) |>
    plotly::plot_ly(
      x = ~exp(Unadjusted), y = ~exp(Adjusted), type = "scatter",
      mode = "markers", color = ~Structure,
      colors = plot_config$structure_colours[plot_config$structure_levels],
      # symbol per point rather than mapped, so legend entries are structures
      marker = list(size = 9, symbol = ~symbol,
                    line = list(color = "white", width = 0.5)),
      text = ~hover, hoverinfo = "text", legendgroup = ~Structure) |>
    plotly::layout(
      xaxis = list(type = "log", range = ratio_lim, tickvals = ratio_breaks,
                   title = "Unadjusted ratio", zeroline = FALSE),
      yaxis = list(type = "log", range = ratio_lim, tickvals = ratio_breaks,
                   title = "Adjusted ratio", zeroline = FALSE,
                   scaleanchor = "x"),
      shapes = list(ref_line(0.2, 1, 5, 1, "dot"),
                    ref_line(1, 0.2, 1, 5, "dot"),
                    ref_line(0.2, 0.2, 5, 5, "dash")))

  p_rank <- plotly::highlight_key(lines, ~label, group = key_group) |>
    plotly::plot_ly(
      x = ~fit, y = ~rank, color = ~top_group,
      colors = setNames(top_scale$colours, top_scale$labels),
      text = ~hover, hoverinfo = "text") |>
    dplyr::group_by(label) |>
    plotly::add_trace(type = "scatter", mode = "lines+markers",
                      line = list(width = 1.5), marker = list(size = 5)) |>
    plotly::layout(
      xaxis = list(title = ""),
      yaxis = list(title = "Rank (1 = best)", autorange = "reversed",
                   tickvals = c(1, seq(10, n_models, by = 10)),
                   zeroline = FALSE))

  plotly::subplot(p_ratio, p_rank, widths = c(0.5, 0.5), margin = 0.06,
                  titleX = TRUE, titleY = TRUE) |>
    plotly::layout(legend = list(orientation = "h", y = -0.2),
                   annotations = list(
                     list(text = "A", x = 0, y = 1.06, xref = "paper",
                          yref = "paper", showarrow = FALSE,
                          font = list(size = 16)),
                     list(text = "B", x = 0.53, y = 1.06, xref = "paper",
                          yref = "paper", showarrow = FALSE,
                          font = list(size = 16)))) |>
    plotly::highlight(on = "plotly_hover", off = "plotly_doubleclick",
                      opacityDim = 0.15, selected = plotly::attrs_selected(
                        showlegend = FALSE)) |>
    plotly::config(displaylogo = FALSE)
}


# Standard-practice comparison ----
# Pairwise relative WIS, as Forecast Hubs report it (Cramer et al. 2022;
# Sherratt et al. 2023): for each pair of models, the ratio of their mean WIS
# on the targets both forecast; each model's geometric mean of those ratios,
# divided by the baseline's. Below 1 is better than the baseline.
# scoringutils has no exported constructor for a scores object read from disk;
# new_scores() sets the class and metric attribute. Every column other than
# model and wis is the forecast unit.
relative_wis <- function(scores, baseline = "EuroCOVIDhub-baseline") {
  scores <- scoringutils:::new_scores(data.table::as.data.table(scores),
                                      metrics = "wis")
  scoringutils::get_pairwise_comparisons(scores, baseline = baseline) |>
    as_tibble() |>
    distinct(Model = model, relative_wis = wis_scaled_relative_skill)
}

# Each forecast in the GAMM, with the baseline's LWIS on the same target
# (outcome, country, forecast date, horizon). The baseline is outside the
# structures compared, and must have forecast every one of their targets.
match_baseline <- function(results, baseline = "EuroCOVIDhub-baseline") {
  keys <- c("epi_target", "Location", "forecast_date", "Horizon")
  forecasts <- results$data |>
    mutate(across(c(Model, Location), as.character)) |>
    select(all_of(keys), Model, Structure, wis)
  stopifnot(!baseline %in% forecasts$Model)
  reference <- c(Cases = "case", Deaths = "death") |>
    map(\(x) readr::read_csv(here("data", paste0("scores-raw-", x, ".csv")),
                             show_col_types = FALSE)) |>
    list_rbind(names_to = "epi_target") |>
    filter(model == baseline, scale == "log", !is.na(wis)) |>
    select(epi_target, Location = location, forecast_date, Horizon = horizon,
           baseline_wis = wis)
  matched <- left_join(forecasts, reference, by = keys,
                       relationship = "many-to-one")
  stopifnot(!anyNA(matched$baseline_wis))
  matched
}

# Pairwise relative skill on LWIS as Forecast Hubs report it: one tournament
# per outcome, pooled over countries and horizons, on the forecasts in the GAMM
# with the baseline taking part and as the scale. One row per model and outcome.
relative_lwis <- function(results, baseline = "EuroCOVIDhub-baseline") {
  matched <- match_baseline(results, baseline)
  keys <- c("epi_target", "Location", "forecast_date", "Horizon")
  reference <- matched |>
    distinct(across(all_of(keys)), wis = baseline_wis) |>
    mutate(model = baseline)
  input <- matched |>
    select(all_of(keys), model = Model, wis) |>
    bind_rows(reference)
  n_input <- table(input$epi_target)
  stopifnot(all(n_input == table(matched$epi_target) +
                  table(reference$epi_target)))
  skill <- split(input, input$epi_target) |>
    map(\(x) relative_wis(x, baseline = baseline)) |>
    list_rbind(names_to = "epi_target")
  own <- skill$relative_wis[skill$Model == baseline]
  stopifnot(length(own) == 2, all(abs(own - 1) < 1e-9))
  skill |>
    filter(Model != baseline) |>
    left_join(distinct(matched, Model, Structure), by = "Model")
}

# Pairwise relative skill on LWIS for each model in the GAMM: the geometric
# mean of relative_lwis() over the outcomes it forecast. One row per model.
model_relative_lwis <- function(results, baseline = "EuroCOVIDhub-baseline") {
  relative_lwis(results, baseline) |>
    group_by(Model) |>
    summarise(relative_wis = exp(mean(log(relative_wis))))
}

# Relative WIS for each model in the GAMM: on LWIS, the geometric mean over the
# outcomes it forecast of relative_lwis(), on the GAMM's forecasts; and on
# natural-scale WIS per outcome from all scored forecasts, as in Sherratt et al.
# 2023. Joined to each model's unadjusted and adjusted total effect
# (model_total_effects()). The baseline, at 1 by construction, is dropped.
compare_relative_wis <- function(results,
                                 baseline = "EuroCOVIDhub-baseline") {
  effects <- model_total_effects(results) |>
    select(Model = group, gamm = model, total)
  rel_log <- model_relative_lwis(results, baseline) |>
    mutate(scores = "LWIS, both outcomes")
  rel_natural <- c(Cases = "case", Deaths = "death") |>
    map(\(x) readr::read_csv(here("data", paste0("scores-raw-", x, ".csv")),
                             show_col_types = FALSE)) |>
    list_rbind(names_to = "epi_target") |>
    # the baseline is not in the GAMM, but is the reference here
    filter(model %in% c(effects$Model, baseline), scale == "natural",
           !is.na(wis)) |>
    select(epi_target, location, target_end_date, horizon, model, wis) |>
    split(~epi_target) |>
    map(\(x) relative_wis(x, baseline = baseline)) |>
    list_rbind(names_to = "outcome") |>
    mutate(scores = paste("Natural-scale WIS,", outcome)) |>
    select(-outcome)
  own <- rel_natural$relative_wis[rel_natural$Model == baseline]
  stopifnot(length(own) == 2, all(abs(own - 1) < 1e-9))
  rel <- bind_rows(rel_log, rel_natural)

  structures <- results$data |>
    distinct(Model = as.character(Model), Structure)
  rel |>
    filter(Model != baseline) |>
    inner_join(effects, by = "Model", relationship = "many-to-many") |>
    left_join(structures, by = "Model") |>
    mutate(scores = factor(scores, levels = unique(rel$scores)),
           gamm = factor(gamm, levels = c("Unadjusted", "Adjusted")))
}

# The LWIS expected for each forecast in the GAMM had an average model made it
# (`expected`). Every forecast of a target gets the same value, whichever model
# made it, estimated from all models. The fitted linear predictor splits
# exactly into a target part (outcome, country, forecast week, horizon,
# incidence, growth, variant phase) and a forecaster part (structure, model,
# team), because forecaster terms vary only with model, outcome and horizon. An
# average model has a forecaster part averaging zero within each outcome and
# horizon, weighting structures equally, then models within structures.
target_difficulty <- function(results, fit_obs) {
  stopifnot(
    identical(as.character(fit_obs$Model), as.character(results$data$Model)),
    identical(as.character(fit_obs$Location),
              as.character(results$data$Location)),
    all(fit_obs$forecast_date == results$data$forecast_date),
    all(fit_obs$Horizon == results$data$Horizon),
    all(fit_obs$observed == results$data$wis)
  )
  forecasts <- results$data |>
    transmute(Structure, Model = as.character(Model), epi_target,
              Location = as.character(Location), forecast_date, Horizon,
              lp = fit_obs$linear_predictor)
  target <- with(forecasts, as.integer(
    interaction(epi_target, Location, forecast_date, Horizon, drop = TRUE)))
  forecaster <- with(forecasts, as.integer(
    interaction(Model, epi_target, Horizon, drop = TRUE)))
  group_mean <- \(x, g) (rowsum(x, g)[, 1] / tabulate(g))[g]
  forecaster_part <- 0
  for (i in 1:100) {
    target_part <- group_mean(forecasts$lp - forecaster_part, target)
    forecaster_part <- group_mean(forecasts$lp - target_part, forecaster)
  }
  stopifnot(max(abs(forecasts$lp - target_part - forecaster_part)) < 1e-8)
  forecasts <- mutate(forecasts, target_part = target_part,
                      forecaster_part = forecaster_part)
  average_model <- forecasts |>
    distinct(epi_target, Horizon, Structure, Model, forecaster_part) |>
    group_by(epi_target, Horizon, Structure) |>
    summarise(forecaster_part = mean(forecaster_part), .groups = "drop_last") |>
    summarise(average = mean(forecaster_part), .groups = "drop")
  forecasts |>
    left_join(average_model, by = c("epi_target", "Horizon")) |>
    mutate(expected = exp(target_part + average)) |>
    select(Structure, Model, epi_target, Location, forecast_date, Horizon,
           expected)
}

# Model structures from raw scores to the adjusted effect, one row each:
#   - crude: mean LWIS
#   - pairwise: geometric mean of the structure's models' relative skill for
#     each outcome (relative_lwis()), averaged equally over outcomes on the log
#     scale as structure_pooled_effects() does
#   - difficulty: mean LWIS expected from an average model on the same
#     forecasts (target_difficulty())
#   - adjusted, lower, upper: pooled structure effect from the GAMM
# Every ratio is relative to the unweighted geometric mean of the five
# structures, the GAMM's reference. Crude and difficulty weight each
# forecast equally; pairwise and adjusted weight models roughly equally.
structure_progression <- function(results, difficulty,
                                  baseline = "EuroCOVIDhub-baseline") {
  to_average <- \(x) x / exp(mean(log(x)))
  scores <- results$data |>
    mutate(Model = as.character(Model)) |>
    group_by(Structure) |>
    summarise(models = n_distinct(Model),
              teams = n_distinct(model_team(Model)),
              crude = mean(wis), .groups = "drop") |>
    mutate(crude = to_average(crude))
  difficulty <- difficulty |>
    group_by(Structure = as.character(Structure)) |>
    summarise(difficulty = mean(expected)) |>
    mutate(difficulty = to_average(difficulty))
  pairwise <- relative_lwis(results, baseline) |>
    group_by(Structure, epi_target) |>
    summarise(skill = mean(log(relative_wis)), .groups = "drop_last") |>
    summarise(n_outcomes = n(), pairwise = exp(mean(skill))) |>
    mutate(pairwise = to_average(pairwise))
  effects <- filter(results$effects, group_var == "Structure")
  adjusted <- filter(effects, model == "Adjusted") |>
    transmute(Structure = group, adjusted = exp(value),
              lower = exp(lower_2.5), upper = exp(upper_97.5))
  unadjusted <- filter(effects, model == "Unadjusted")

  out <- scores |>
    mutate(Structure = as.character(Structure)) |>
    left_join(mutate(pairwise, Structure = as.character(Structure)),
              by = "Structure") |>
    left_join(difficulty, by = "Structure") |>
    left_join(adjusted, by = "Structure") |>
    arrange(match(Structure, structure_levels))
  stopifnot(
    identical(out$Structure, structure_levels), !anyNA(out),
    all(out$n_outcomes == 2),
    # the crude ratio is the GAMM's unadjusted effect of structure
    all(abs(out$crude -
              exp(unadjusted$value[match(out$Structure, unadjusted$group)])) <
          0.01)
  )
  select(out, -n_outcomes)
}

# Kendall's rank correlation between relative WIS and the GAMM effect, per
# score and adjustment, with a Fisher z 95% CI as in summarise_ranks()
summarise_relative_wis <- function(comparison) {
  comparison |>
    group_by(scores, gamm) |>
    summarise(kendall = cor(relative_wis, total, method = "kendall"),
              n = n(), .groups = "drop") |>
    mutate(se = sqrt(0.437 / (n - 4)),
           kendall_lo = tanh(atanh(kendall) - qnorm(0.975) * se),
           kendall_hi = tanh(atanh(kendall) + qnorm(0.975) * se)) |>
    select(-se)
}

plot_relative_wis <- function(comparison) {
  rho <- summarise_relative_wis(comparison)
  ratio_breaks <- c(0.25, 0.5, 1, 2, 4)
  ggplot(comparison, aes(x = log(relative_wis), y = exp(total))) +
    geom_point(aes(fill = Structure), shape = 21, colour = "white",
               size = 2.2) +
    geom_text(data = rho,
              aes(label = paste0("Kendall's tau ", sprintf("%.2f", kendall),
                                 ", n = ", n)),
              x = -Inf, y = Inf, hjust = -0.05, vjust = 1.3, size = 3,
              inherit.aes = FALSE) +
    scale_structure("fill") +
    scale_x_continuous(breaks = log(ratio_breaks), labels = ratio_breaks) +
    scale_y_log10() +
    facet_grid(scores ~ gamm, scales = "free") +
    labs(x = "Pairwise relative skill, scaled to the baseline (log axis)",
         y = "GAMM performance ratio (log axis)", fill = NULL) +
    theme(legend.position = "bottom", strip.background = element_blank())
}
