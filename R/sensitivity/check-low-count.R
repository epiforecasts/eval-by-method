# Sensitivity: exclude low-count forecasts
#
# The primary Tweedie fit has power near 2, so it predicts almost none of the
# forecasts that score exactly zero, and its residuals are most spread where
# counts are low. Forecasts whose covariate week had fewer than 10 counts hold
# 99% of the zero scores and 17% of the largest 1% of residuals, from 10% of
# forecasts. This refits the primary without them, to check whether the misfit
# in that regime drives the structure and individual model effects.
#
# Outputs: output/sensitivity/low-count/log/ (results.rds, fit_obs.rds,
# plots/check_joint.png); a row labelled "exclude-low-count" in
# output/diagnostics/fit-summary.csv.
#
# Run detached (about 10 minutes):
#   nohup caffeinate -is Rscript R/sensitivity/check-low-count.R \
#     > outputs/logs/low-count_$(date +%F-%H%M).log 2>&1 &

library(here)
source(here("R", "analysis-model.R"))

# Count is the raw weekly count in the covariate week (Incidence is per
# 100,000 population, log-transformed on the log scale)
drop_low_count <- function(data, min_count = 10) {
  data |>
    filter(Count >= min_count) |>
    droplevels()
}

if (sys.nframe() == 0) {
  model_wis(
    scoring_scale = "log",
    output_dir = here("output", "sensitivity", "low-count", "log"),
    spec_label = "exclude-low-count",
    data_filter = drop_low_count
  )
}
