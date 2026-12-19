# Refit the primary and the sensitivity analyses the manuscript cites.
#
# Primary: growth by outcome, without single or multi-country (dropped as a
# consequence of selection into target; see NEWS). Then, on the log scale:
# error families, covariates at the target week, excluding the forecasts
# around Hub data anomalies or with fewer than 10 counts in the covariate week,
# and the two viable alternatives to the structure term (check-covariates.R).
#
# Each step leaves a marker in output/sensitivity/refits-done/ when it
# finishes, and is skipped on a rerun, so a crash costs one fit.
#
# Run detached:
#   nohup caffeinate -is Rscript R/sensitivity/run-refits.R \
#     > outputs/logs/refits_$(date +%F-%H%M).log 2>&1 &

library(here)
done_dir <- here("output", "sensitivity", "refits-done")
dir.create(done_dir, recursive = TRUE, showWarnings = FALSE)

step <- function(name, expr) {
  marker <- file.path(done_dir, name)
  if (file.exists(marker)) {
    message("== skip ", name, " (done ", readLines(marker), ")")
    return(invisible())
  }
  message("== start ", name, " ", format(Sys.time()))
  force(expr)
  writeLines(format(Sys.time()), marker)
  message("== done ", name, " ", format(Sys.time()))
}

source(here("R", "analysis-model.R"))

step("primary-log", model_wis(scoring_scale = "log",
                              output_dir = here("output", "log"),
                              spec_label = "primary"))
step("primary-natural", model_wis(scoring_scale = "natural",
                                  output_dir = here("output", "natural"),
                                  spec_label = "primary"))

step("family", {
  source(here("R", "sensitivity", "check-family.R"))
  check_family()
})
step("covariate-date", {
  source(here("R", "sensitivity", "check-covariate-date.R"))
  fit_target_date(scales = "log")
  compare_covariate_date("log")
})

step("anomalies", {
  source(here("R", "sensitivity", "check-anomalies.R"))
  model_wis(scoring_scale = "log",
            output_dir = here("output", "sensitivity", "anomalies", "log"),
            spec_label = "exclude-anomalies",
            data_filter = drop_anomalies)
})

step("low-count", {
  source(here("R", "sensitivity", "check-low-count.R"))
  model_wis(scoring_scale = "log",
            output_dir = here("output", "sensitivity", "low-count", "log"),
            spec_label = "exclude-low-count",
            data_filter = drop_low_count)
})

step("covariates", {
  source(here("R", "sensitivity", "check-covariates.R"))
  check_covariates()
})

message("== all steps finished ", format(Sys.time()))
