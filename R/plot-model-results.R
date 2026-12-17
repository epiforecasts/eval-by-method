library("here")
library("purrr")
library("dplyr")
library("ggplot2")
library("patchwork")
library("gammit")
source(here("R", "process-data.R"))
source(here("R", "analysis-descriptive.R"))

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

# One colour (and shape) per model structure, for every plot that maps structure
scale_structure <- function(aesthetics = "colour") {
  scale_discrete_manual(aesthetics, values = plot_config$structure_colours,
                        breaks = plot_config$structure_levels)
}
scale_structure_shape <- function() {
  scale_shape_manual(values = c("Judgement" = 16, "Statistical" = 17,
                                "Semi-mechanistic" = 15, "Mechanistic" = 18,
                                "Agent-based" = 8),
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

# All effects (used in supplement)
plot_effects <- function(random_effects,
                         variables = NULL) {
  if(is.null(variables)){variables <- unique(random_effects$group_var)}

  # Colour separates the variables when several are shown together
  colour_scale <- if (length(variables) > 1) {
    scale_colour_viridis_d("B", guide = "none")
  } else {
    scale_colour_manual(values = "grey30", guide = "none")
  }

  random_effects |>
    filter(group_var %in% variables) |>
    mutate(group = factor(group, levels = unique(as.character(rev(group)))),
           Model = factor(model, levels = c("Adjusted", "Unadjusted"))) |>
    ggplot(aes(x = group, shape = Model, col = group_var)) +
    geom_point(aes(y = exp(value)),
               position = position_dodge(width=1)) +
    geom_linerange(aes(ymin = exp(lower_2.5), ymax = exp(upper_97.5),),
                   position = position_dodge(width=1), lwd = 2, alpha = 0.7) +
    geom_hline(yintercept = 1, lty = 2, alpha = 0.25) +
    scale_y_log10() +
    scale_shape_manual(values = c("Adjusted" = 16, "Unadjusted" = 1)) +
    labs(y = "Performance ratio vs average", x = NULL,
         colour = NULL, shape = NULL) +
    colour_scale +
    theme(legend.position = "bottom", strip.background = element_blank()) +
    coord_flip()
}

# Individual models before and after adjustment ---------------------------
# Individual-model effects come in two versions: "Unadjusted" from a univariate
# model with s(Model) alone, and "Adjusted" from the joint model
# Adjusted effect of each model, ordered by that effect but labelled by the
# model's unadjusted rank
plot_models <- function(random_effects, ranks = NULL, x_labels = TRUE) {
  if (is.null(ranks)) ranks <- rank_models(random_effects)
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
    ggplot(aes(x = label, colour = classification, shape = classification)) +
    geom_linerange(aes(ymin = exp(lower_2.5), ymax = exp(upper_97.5)),
                   linewidth = 2, alpha = 0.4) +
    geom_point(aes(y = exp(value)), size = 1.8) +
    geom_hline(yintercept = 1, lty = 2) +
    labs(y = "Adjusted performance ratio", x = "",
         colour = NULL, shape = NULL) +
    scale_y_log10() +
    scale_structure() +
    scale_structure_shape() +
    guides(colour = guide_legend(nrow = 2), shape = guide_legend(nrow = 2)) +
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

# Rank 1 is the best-performing model (lowest partial effect on the score).
rank_models <- function(random_effects, anonymise = TRUE) {
  classification <- classify_models() |>
    select(group = model, classification)
  ranks <- random_effects |>
    filter(group_var == "Model") |>
    select(model, group, value) |>
    tidyr::pivot_wider(names_from = model, values_from = value) |>
    mutate(
      rank_unadjusted = rank(Unadjusted, ties.method = "first"),
      rank_adjusted = rank(Adjusted, ties.method = "first"),
      rank_change = rank_unadjusted - rank_adjusted,
      quartile_unadjusted = ntile(rank_unadjusted, 4),
      quartile_adjusted = ntile(rank_adjusted, 4)
    ) |>
    left_join(classification, by = "group")
  if (anonymise) {
    ranks <- ranks |>
      arrange(classification, rank_unadjusted) |>
      group_by(classification) |>
      mutate(label = paste(classification, row_number())) |>
      ungroup()
  } else {
    ranks <- mutate(ranks, label = group)
  }
  return(ranks)
}

# Summary statistics for the ranking comparison, so the text tracks the fit.
# Quartile changes are set against 75%, the share expected to change quartile
# if the two rankings were unrelated (1 - 1/4).
summarise_ranks <- function(ranks) {
  quartile_change <- abs(ranks$quartile_unadjusted - ranks$quartile_adjusted)
  list(
    n = nrow(ranks),
    spearman = cor(ranks$rank_unadjusted, ranks$rank_adjusted,
                   method = "spearman"),
    n_quartile_changed = sum(quartile_change > 0),
    pct_quartile_changed = 100 * mean(quartile_change > 0),
    pct_quartile_chance = 75,
    n_quartile_2plus = sum(quartile_change >= 2)
  )
}

# Models by quartile of unadjusted (rows) and adjusted (columns) rank
tabulate_rank_quartiles <- function(ranks) {
  quartile_labels <- c("Q1 (best)", "Q2", "Q3", "Q4 (worst)")
  table(
    Unadjusted = factor(ranks$quartile_unadjusted, 1:4, quartile_labels),
    Adjusted = factor(ranks$quartile_adjusted, 1:4, quartile_labels)
  )
}

plot_model_ranks <- function(ranks) {
  # Unadjusted against adjusted rank. Distance from the diagonal is how far a
  # model moved once the difficulty of its targets was accounted for; a
  # scatter avoids the crossing lines of a slope chart at this many models.
  # Faint lines mark quartile boundaries: points off the diagonal blocks
  # changed quartile.
  n_models <- nrow(ranks)
  quartile_breaks <- n_models / 4 * 1:3 + 0.5

  p <- ggplot(
    ranks,
    aes(x = rank_unadjusted, y = rank_adjusted, colour = classification, shape = classification)
  ) +
    geom_vline(xintercept = quartile_breaks, colour = "grey85") +
    geom_hline(yintercept = quartile_breaks, colour = "grey85") +
    geom_abline(slope = 1, intercept = 0, lty = 2, colour = "grey50") +
    geom_point(size = 1.8, alpha = 0.9) +
    scale_x_continuous(
      limits = c(1, n_models),
      breaks = c(1, seq(10, n_models, by = 10))
    ) +
    scale_y_continuous(
      limits = c(1, n_models),
      breaks = c(1, seq(10, n_models, by = 10))
    ) +
    scale_structure() +
    scale_structure_shape() +
    coord_equal() +
    labs(
      x = "Unadjusted rank (1 = best)",
      y = "Adjusted rank (1 = best)",
      colour = NULL,
      shape = NULL
    ) +
    # five structures do not fit on one row at this panel width
    guides(colour = guide_legend(nrow = 2), shape = guide_legend(nrow = 2)) +
    theme(legend.position = "bottom", strip.background = element_blank())

  return(p)
}

# Each model's difference from average, unadjusted and adjusted, as one value
# (`total`, log scale). The adjusted value adds the effect of the model's
# structure to the model's own effect, averaged over the horizon and outcome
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

# Performance by structure in three steps: raw scores (A), the adjusted effect
# of each structure (B), and what remains for each model once its structure is
# removed (C). A draws one-sided densities of log LWIS above each structure's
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

  p_raw <- ggplot() +
    geom_ribbon(data = densities,
                aes(x = x, ymin = base, ymax = top, group = Structure),
                fill = "grey90", colour = "grey60", linewidth = 0.3) +
    model_points(model_means, aes(x = wis, y = y, fill = Structure, size = n)) +
    diamonds(structure_means, aes(x = wis, y = y, fill = Structure)) +
    size_scale +
    scale_x_log10(breaks = c(0.01, 0.1, 1), labels = c("0.01", "0.1", "1"),
                  expand = c(0, 0)) +
    scale_y_continuous(breaks = seq_along(levs), labels = levs,
                       limits = c(0.75, length(levs) + ridge_height + 0.05),
                       expand = c(0, 0)) +
    # crop the long tails; forecasts outside are in the means
    coord_cartesian(xlim = x_lim) +
    scale_structure("fill") +
    guides(fill = "none",
           size = guide_legend(override.aes = list(fill = "grey50",
                                                   alpha = 0.6))) +
    labs(x = "LWIS", y = NULL,
         title = "Performance of forecasts (density), averaged per model (point), and per structure (diamond)") +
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

  p_structure <- ggplot(structure_effects, aes(y = Structure)) +
    ref_line +
    geom_linerange(aes(xmin = lower, xmax = upper, colour = Structure),
                   linewidth = 2, alpha = 0.4) +
    diamonds(structure_effects, aes(x = ratio, fill = Structure)) +
    ratio_x +
    scale_structure("fill") +
    scale_structure("colour") +
    labs(x = "Ratio to the average structure", y = NULL,
         title = "Adjusted effect of structure") +
    structure_theme

  p_model <- ggplot(model_effects, aes(x = ratio, y = Structure)) +
    ref_line +
    model_points(NULL, aes(fill = Structure, size = n)) +
    size_scale +
    guides(size = "none") +
    ratio_x +
    scale_structure("fill") +
    labs(x = "Ratio to the model's structure", y = NULL,
         title = "Remaining variation per model") +
    structure_theme +
    theme(axis.text.y = element_blank())

  (p_raw / (p_structure | p_model)) +
    patchwork::plot_annotation(tag_levels = "A")
}

# Individual-model variation as one figure: adjusted effect per model (A), and
# what adjustment does to their ranking (B).
plot_model_variation <- function(effects, ranks = NULL) {
  if (is.null(ranks)) {
    ranks <- rank_models(effects)
  }
  effects_adjusted <- filter(
    effects,
    model == "Adjusted" | group_var != "Model"
  )

  # one legend, from panel B: panel A's keys differ, so collect would keep both
  (plot_models(effects_adjusted, ranks = ranks) +
     guides(colour = "none", shape = "none", fill = "none") |
    plot_model_ranks(ranks)) +
    patchwork::plot_layout(widths = c(1.6, 1), guides = "collect") +
    patchwork::plot_annotation(tag_levels = "A") &
    theme(legend.position = "bottom")
}
