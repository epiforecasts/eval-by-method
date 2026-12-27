# Scope: supplementary descriptive tables
# Load data:
# source(here("R", "process-data.R"))
# scores <- process_data(scoring_scale = "log", covariate_date = "target")
library(here)
library(dplyr)
library(purrr)
library(readr)
library(tidyr)
library(ggplot2)
library(ggridges)
library(forcats)
library(patchwork)
library(janitor)
library(kableExtra)
library(stringr)

# Fit statistics lookup ----
fit_stats <- read_csv(here("output", "diagnostics", "fit-summary.csv"),
                      show_col_types = FALSE)
stat_of <- function(label, scale, col, digits = 1) {
  round(as.numeric(fit_stats[[col]][fit_stats$spec_label == label &
                                      fit_stats$scale == scale]), digits)
}

# Pairs of models from one participant ----
# One row per pair and outcome, from pair_differences(); models named
table_participant_pairs <- function(differences) {
  differences |>
    filter(participant == "Same") |>
    arrange(desc(structure), Team_a, Model_a, Model_b, Epi_target) |>
    transmute(`Model A` = Model_a,
              `Model B` = Model_b,
              `Structure A` = Structure_a,
              `Structure B` = Structure_b,
              Outcome = Epi_target,
              `Shared targets` = format(n_targets, big.mark = ","),
              `LWIS ratio (B / A)` = sprintf("%.2f", ratio),
              `B worse (% of targets)` = sprintf("%.0f", b_worse))
}

# Detailed participation table ----
table_confint <- function(scores, group_var = NULL) {
  total_forecasts <- nrow(scores)
  total_models <- n_distinct(scores$Model)
  if (!is.null(group_var)) {
    scores <- scores |>
      group_by(.data[[group_var]])
  }

  table <- scores |>
    summarise(
      n_forecasts = format(n(), big.mark = ","),
      p_forecasts = round(n() / total_forecasts * 100, 1),
      n_models = n_distinct(Model),
      p_models = round(n_models / total_models * 100, 1)
    ) |>
    mutate(
      Models = paste0(n_models, " (", p_models, "%)")
    )

  if (!is.null(group_var)) {
    table <- table |>
      rename("Variable" = all_of(group_var)) |>
      mutate(group = group_var)
  }
  return(table)
}

create_raw_table1 <- function(scores) {
  overall <- table_confint(scores, "scale") |>
    mutate(Variable = "Overall", group = "")
  by_structure <- table_confint(scores, "Structure")
  bind_rows(overall, by_structure)
}

print_table1 <- function(scores, caption = NULL) {
  # Totals
  n_available_targets <- 104 * 2 * 4 * 32
  total_models <- n_distinct(scores$Model)

  # Participation: median, across models in each group
  # of each model's share of available forecast targets
  participation_by_model <- scores |>
    group_by(Model, Structure) |>
    summarise(n_forecasts = n(), .groups = "drop") |>
    mutate(p_participation = n_forecasts / n_available_targets * 100)

  participation <- bind_rows(
    participation_by_model |>
      summarise(Participation = paste0(round(median(p_participation)), "%")) |>
      mutate(Variable = "Overall", group = ""),
    participation_by_model |>
      group_by(Structure) |>
      summarise(Participation = paste0(round(median(p_participation)), "%"), .groups = "drop") |>
      rename(Variable = Structure) |>
      mutate(group = "Structure")
  ) |>
    select(Variable, group, Participation)

  # Overall Models column: distinct models per group across BOTH epi targets,
  # as a percentage of all distinct models in `scores`
  models_by_structure <- scores |>
    select(Model, Structure) |>
    distinct() |>
    count(Structure, name = "n_models") |>
    mutate(
      p_models = round(n_models / total_models * 100, 1),
      Models_Overall = paste0(n_models, " (", p_models, "%)"),
      Variable = Structure,
      group = "Structure"
    )

  overall_models <- bind_rows(
    scores |>
      summarise(n_models = n_distinct(Model)) |>
      mutate(
        p_models = round(n_models / total_models * 100, 1),
        Models_Overall = paste0(n_models, " (", p_models, "%)"),
        Variable = "Overall",
        group = ""
      ),
    models_by_structure
  ) |>
    select(Variable, group, Models_Overall)

  epi_targets <- unique(scores$epi_target)
  tables <- epi_targets |>
    map(\(outcome) {
      scores <- scores |>
        filter(epi_target == outcome)
      table <- create_raw_table1(scores)

      colnames(table)[!(colnames(table) %in% c("Variable", "group"))] <-
        paste(
          colnames(table)[!(colnames(table) %in% c("Variable", "group"))],
          outcome,
          sep = "_"
        )
      return(table)
    })

  ## merge all epi targets
  table1 <- tables[[1]]
  if (length(epi_targets) > 1) {
    for (i in seq(2, length(epi_targets))) {
      table1 <- inner_join(table1, tables[[i]], by = c("Variable", "group"))
    }
  }

  ## select columns — no WIS
  table1 <- table1 |>
    select(Variable, group, starts_with("Models_"))

  ## reorder epi target columns
  for (outcome in rev(epi_targets)) {
    table1 <- table1 |>
      relocate(ends_with(outcome), .after = Variable)
  }

  ## add the combined-outcome Models column and the Participation column,
  ## both computed once across both epi targets
  table1 <- table1 |>
    left_join(overall_models, by = c("Variable", "group")) |>
    left_join(participation, by = c("Variable", "group"))

  ## build spanning headers — only the per-outcome Models columns sit under
  ## the outcome span; the combined Models column is labelled in its own right
  headers_to_add <- c(" " = 1, vapply(
    epi_targets, \(x) sum(grepl(paste0("_", x, "$"), colnames(table1))),
    1L
  ), "All models" = 1, " " = 1)

  table1 <- table1 |>
    select(-group) |>
    rename(" " = Variable)
  # Word gets a plain table, with the outcome in each column name, since
  # kableExtra's spanning headers stop a docx render (see style_kable())
  if (!(knitr::is_html_output() || knitr::is_latex_output())) {
    return(kable(
      table1,
      col.names = c(" ", paste("Models (%),", c(epi_targets, "all models")),
                    "Targets forecast (%)"),
      align = c("l", rep("r", length(epi_targets) + 1), "r")
    ))
  }
  table1 |>
    kable(
      col.names = c(" ", rep("Models (%)", length(epi_targets) + 1), "Targets forecast (%)"),
      align = c("l", rep("r", length(epi_targets) + 1), "r")
    ) |>
    pack_rows(index = c(
      " " = 1,
      "Model structure" = 5
    )) |>
    add_header_above(headers_to_add)
}

# Table of targets by model -------------
table_targets <- function(scores) {
  table_targets <- scores |>
    select(Model, epi_target, forecast_date, Location) |>
    distinct() |>
    group_by(Model, epi_target, forecast_date) |>
    summarise(target_count = n(), .groups = "drop") |>
    ungroup() |>
    group_by(Model, epi_target) |>
    summarise(
      CountryTargets = all(target_count == 1),
      min_targets = min(target_count),
      max_targets = max(target_count),
      mean = mean(target_count),
      median = median(target_count),
      consistent = min_targets == max_targets
    ) |>
    mutate(CountryTargets = factor(CountryTargets,
                                   levels = c(TRUE, FALSE),
                                   labels = c(
                                     "Single-country",
                                     "Multi-country"
                                   )
    ))
  return(table_targets)
}

# Composition of CountryTargets within each Structure group
table_composition <- function(scores) {
  total_models <- n_distinct(scores$Model)
  scores |>
    select(Model, Structure, CountryTargets) |>
    distinct() |>
    group_by(Structure) |>
    summarise(
      n_single = sum(CountryTargets == "Single-country"),
      n_models = n(),
      .groups = "drop"
    ) |>
    mutate(
      Variable = paste0(n_single, "/", n_models, " (", round(n_single / n_models * 100), "%)"),
      group = "Structure"
    ) |>
    rename("Structure_var" = Structure) |>
    select(Variable, group, Structure_var)
}

# Residual clustering ----------
# Share of the variance of the residuals lying between groups of forecasts, and
# the share expected by chance with that many groups. `cols` names the columns
# of fit_obs that define a group.
between_share <- function(resid, group) {
  group_mean <- ave(resid, group)
  sum((group_mean - mean(resid))^2) / sum((resid - mean(resid))^2)
}

residual_clustering <- function(fit_obs, cols) {
  group <- interaction(fit_obs[cols], drop = TRUE, lex.order = TRUE)
  tibble(groups = nlevels(group),
         share = between_share(fit_obs$resid_rq, group),
         chance = (nlevels(group) - 1) / (nrow(fit_obs) - 1))
}

# Groupings of forecasts reported in the text and tbl-supp-clustering
clustering_groups <- list(
  "Target week" = c("epi_target", "Location", "target_end_date"),
  "Forecast week" = c("epi_target", "Location", "forecast_date"),
  "Forecast week and horizon" =
    c("epi_target", "Location", "forecast_date", "Horizon"),
  "Trajectory" = c("epi_target", "Location", "forecast_date", "Model"),
  "Model" = "Model"
)

# Components of the LWIS ----------
plot_wis_components <- function(scores) {
  wis_comp <- scores |>
    mutate(incidence_pk = Incidence / pop * 100000) |>
    select(target_end_date,
           epi_target, Horizon,
           incidence_pk,
           wis, dispersion, underprediction, overprediction) |>
    pivot_longer(cols = c(dispersion, underprediction, overprediction),
                 names_to = "component", values_to = "value") |>
    # per-target percentage of total WIS, so that the three components sum to 100% per target
    mutate(value_percent = value / wis * 100) |>
    group_by(target_end_date, epi_target, Horizon, incidence_pk, component) |>
    summarise(
      n = n(),
      value_percent = sum(value_percent, na.rm = TRUE) / n,
      .groups = "drop"
    )

  wis_comp |>
    filter(component == "dispersion" & Horizon == 1) |>
    ggplot(aes(x = target_end_date, y = incidence_pk)) +
    geom_tile() +
    scale_x_log10(labels = \(x) format(x, big.mark = ",", trim = TRUE,
                                       scientific = FALSE, drop0trailing = TRUE)) +
    scale_y_log10(labels = \(x) format(x, big.mark = ",", trim = TRUE,
                                       scientific = FALSE, drop0trailing = TRUE)) +
    facet_wrap(~epi_target, scales = "free")


  wis_comp |>
    ggplot(aes(x = incidence_pk, y = value_percent, colour = component)) +
    geom_point() +
    scale_x_log10(labels = \(x) format(x, big.mark = ",", trim = TRUE,
                                       scientific = FALSE, drop0trailing = TRUE)) +
    scale_y_continuous(labels = \(x) paste0(x, "%")) +
    facet_grid(cols = vars(epi_target), rows = vars(Horizon), scales = "free") +
    labs(
      x = "X",
      y = "Score component",
      colour = NULL
    ) +
    theme(legend.position = "bottom")
}

# Observed incidence and ensemble performance ----
# Weekly incidence per 100,000 over the study period, the Hub ensemble's LWIS
# for its one-week-ahead forecast of each week, and Hub anomaly flags. The ensemble is not in the analysis; it forecast almost every
# target, so its score marks how hard each week was in the same way everywhere.
prep_ensemble_curves <- function(ensemble = "EuroCOVIDhub-ensemble") {
  pops <- read_csv(here("data", "populations.csv"), show_col_types = FALSE)
  strip <- c(Cases = "case", Deaths = "death") |>
    map(\(x) read_csv(here("data", paste0("scores-raw-", x, ".csv")),
                      show_col_types = FALSE)) |>
    list_rbind(names_to = "epi_target") |>
    filter(model == ensemble, scale == "log", !is.na(wis))
  date_range <- range(strip$target_end_date)
  strip <- filter(strip, horizon == 1)
  obs <- c(Cases = "case", Deaths = "death") |>
    map(\(x) read_csv(here("data", paste0("observed-", x, ".csv")),
                      show_col_types = FALSE)) |>
    list_rbind(names_to = "epi_target")
  line <- obs |>
    filter(between(target_end_date, date_range[1], date_range[2])) |>
    left_join(pops, by = "location") |>
    mutate(per_100k = observed / population * 1e5)
  ymax <- line |>
    group_by(epi_target, location) |>
    summarise(ymax = max(per_100k, na.rm = TRUE), .groups = "drop")
  list(
    line = line,
    strip = left_join(strip, ymax, by = c("epi_target", "location")),
    hub = read_csv(here("data", "anomalies.csv"), show_col_types = FALSE) |>
      filter(between(target_end_date, date_range[1], date_range[2])) |>
      inner_join(ymax, by = c("epi_target", "location")),
    wis_cap = quantile(strip$wis, 0.98)
  )
}

# One panel per country; the ensemble's score is a strip below zero, scaled to
# each country's own range
plot_ensemble_curves <- function(curves, outcome) {
  pick <- \(x) filter(x, epi_target == outcome)
  ggplot() +
    geom_rect(data = pick(curves$strip),
              aes(xmin = target_end_date - 3.5, xmax = target_end_date + 3.5,
                  ymin = -0.3 * ymax, ymax = -0.08 * ymax, fill = wis)) +
    geom_point(data = pick(curves$hub),
               aes(x = target_end_date, y = -0.04 * ymax),
               shape = "|", colour = "grey50", size = 1.5) +
    geom_line(data = pick(curves$line),
              aes(x = target_end_date, y = per_100k), linewidth = 0.3) +
    scale_fill_viridis_c(option = "magma", direction = -1,
                         limits = c(0, curves$wis_cap),
                         oob = scales::squish) +
    scale_y_continuous(breaks = \(lims) {
      b <- scales::breaks_extended(3)(c(0, lims[2]))
      b[b >= 0]
    }) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    facet_wrap(~location, scales = "free_y", ncol = 4) +
    labs(x = NULL, y = paste(outcome, "per 100,000"),
         fill = "Ensemble LWIS,\n1 week ahead") +
    theme(legend.position = "bottom", strip.background = element_blank())
}
