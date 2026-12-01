# Sensitivity: exclude forecasts around Hub data anomalies
#
# The Hub's real-time evaluation dropped (a) forecasts of a target week it had
# flagged as anomalous, mostly large data revisions, and (b) forecasts made
# just after a flagged week (code/evaluation/load_and_score_models.r in the Hub
# repo). The primary analysis keeps both. This refits the primary model with
# the Hub's rule applied, on the log scale.
#
# Flags: data/anomalies.csv, from download_anomalies() in R/utils-data.R.
# Forecast dates in this data are all Sundays, so the last week a forecaster
# could have seen ends the day before the forecast date.
#
# Outputs: output/sensitivity/anomalies/log/ (results.rds, fit_obs.rds,
# plots/check_joint.png); a row labelled "exclude-anomalies" in
# output/diagnostics/fit-summary.csv.
#
# Run detached (about 10 minutes):
#   nohup caffeinate -is Rscript R/sensitivity/check-anomalies.R \
#     > outputs/logs/anomalies_$(date +%F-%H%M).log 2>&1 &

library(here)
source(here("R", "analysis-model.R"))

drop_anomalies <- function(data,
                           anomalies = read_csv(here("data", "anomalies.csv"),
                                                show_col_types = FALSE)) {
  flags <- distinct(anomalies, epi_target, location, target_end_date)
  data |>
    mutate(location = as.character(Location),
           last_week = forecast_date - 1) |>
    # (a) target week flagged
    anti_join(flags, by = c("epi_target", "location", "target_end_date")) |>
    # (b) last week before the forecast flagged
    anti_join(flags, by = c("epi_target", "location",
                            "last_week" = "target_end_date")) |>
    select(-location, -last_week) |>
    droplevels()
}

if (sys.nframe() == 0) {
  model_wis(
    scoring_scale = "log",
    output_dir = here("output", "sensitivity", "anomalies", "log"),
    spec_label = "exclude-anomalies",
    data_filter = drop_anomalies
  )
}
