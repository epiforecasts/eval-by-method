# Display model inclusion criteria in the style of participant flow diagram
# Examples
#   create_model_flow()  # writes output/flowchart.png and
#                        # output/model-flow-counts.csv

library(here)
library(dplyr)
library(tidyr)
library(lubridate)
library(stringr)
library(purrr)
library(flowchart)
source(here("R", "process-data.R")) # is_hub_model()

create_model_flow <- function() {
  forecasts <- arrow::read_parquet(here(
    "data",
    "covid19-forecast-hub-europe.parquet"
  ))
  fc_clean <- forecasts
  # Data cleaning
  fc_clean$horizon = as.numeric(substr(fc_clean$target, 1,2))
  fc_clean$target_variable = str_extract(fc_clean$target, "case|death|hosp")
  # Set forecast date to corresponding submission date
  fc_clean$forecast_date = fc_clean$target_end_date - weeks(fc_clean$horizon) + days(1)

  fc_clean <- fc_clean[c("model", "target_variable", "location", "forecast_date",
                         "horizon", "target_end_date", "quantile", "value")]
  # Study period: between start of hub and until end of JHU data
  fc_clean <- fc_clean[fc_clean$forecast_date >= as.Date("2021-03-07") &
                         fc_clean$target_end_date <= as.Date("2023-03-10"),]
  # Cases and deaths only: hospitalisations changed source data during the
  # study period. One flowchart across both outcomes, as the model is one fit
  fc_clean <- filter(fc_clean, target_variable %in% c("case", "death"))
  models0 <- distinct(fc_clean, target_variable, model)

  # Exclusions -----
  # (1) Only include predictions from models with all quantiles
  rm_quantiles <- fc_clean |>
    group_by(model, target_variable, forecast_date, location) |>
    summarise(q = length(unique(quantile)), .groups = "drop") |>
    filter(q < 23)
  fc_clean <- anti_join(fc_clean, rm_quantiles,
                        by = c("model", "target_variable",
                               "forecast_date", "location")
  )
  models1 <- distinct(fc_clean, target_variable, model) |>
    mutate(inc_quantile = TRUE)

  # (2) Only forecasts up to 4 weeks ahead
  fc_clean <- filter(fc_clean, horizon <= 4)
  models2 <- distinct(fc_clean, target_variable, model) |>
    mutate(inc_horizon = TRUE)

  # (3) Exclude Hub-created ensemble and baseline
  fc_clean <- filter(fc_clean, !is_hub_model(model))
  models3 <- distinct(fc_clean, target_variable, model) |>
    mutate(inc_xhub = TRUE)

  # Each model and outcome, flagged by the steps it passed
  models <- left_join(models0, models1, by = c("target_variable", "model")) |>
    left_join(models2, by = c("target_variable", "model")) |>
    left_join(models3, by = c("target_variable", "model")) |>
    mutate(across(starts_with("inc_"), ~ if_else(is.na(.), FALSE, .)))

  # Each model once: it passes a step if any of its outcomes passed
  models_all <- models |>
    group_by(model) |>
    summarise(across(starts_with("inc_"), any), .groups = "drop") |>
    mutate(target_variable = "all")

  # Model counts at each step, written out so that the flowchart, the Methods
  # and the Supplement all describe participation from one source. Rows for
  # each outcome and for all models (target_variable "all")
  bind_rows(models, models_all) |>
    group_by(target_variable) |>
    summarise(
      submitted = n(),
      quantiles = sum(inc_quantile),
      horizon = sum(inc_quantile & inc_horizon),
      included = sum(inc_quantile & inc_horizon & inc_xhub),
      .groups = "drop"
    ) |>
    pivot_longer(-target_variable, names_to = "step", values_to = "n_models") |>
    readr::write_csv(here("output", "model-flow-counts.csv"))

  flow <- models_all |>
    as_fc(label = "Models forecasting\ncases or deaths",
          text_pattern = "{label}\n{n}") |>
    fc_filter(inc_quantile,
              label = "Provided 23 quantiles",
              show_exc = TRUE, offset_exc = 0.12) |>
    fc_filter(inc_horizon,
              label = "Horizons up to 4 weeks",
              show_exc = TRUE, offset_exc = 0.12) |>
    fc_filter(inc_xhub,
              label = "Not the Hub ensemble\nor baseline",
              show_exc = TRUE, offset_exc = 0.12)

  flow |>
    fc_draw() |>
    fc_export(filename = "flowchart.png", path = here("output"),
              width = 2400, height = 3000, res = 500)
}
