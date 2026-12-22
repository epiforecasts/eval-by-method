# Refit the primary and the sensitivity analyses the manuscript cites.
#
# Primary: growth by outcome, without single or multi-country (dropped as a
# consequence of selection into target; see NEWS). Then, on the log scale:
# error families, covariates at the target week, excluding the forecasts
# around Hub data anomalies or with fewer than 10 counts in the covariate week,
# and the two viable alternatives to the structure term (check-covariates.R).
# Also the outputs read from the primary log fit: term spread, the change in
# between-model variance (PCV), the target mix between models, and the
# horizon specifications.
#
# Each step leaves a marker in output/sensitivity/refits-done/ when it
# finishes, and is skipped on a rerun, so a crash costs one fit.
#
# REFITS_ONLY, a comma-separated list of step names, runs only those steps, e.g.
#   REFITS_ONLY=primary-log,term-spread,pcv,target-terms \
#     Rscript R/sensitivity/run-refits.R
# Steps left out get no marker, so a later run without it does the rest.
#
# Run detached:
#   nohup caffeinate -is Rscript R/sensitivity/run-refits.R \
#     > outputs/logs/refits_$(date +%F-%H%M).log 2>&1 &

library(here)
done_dir <- here("output", "sensitivity", "refits-done")
dir.create(done_dir, recursive = TRUE, showWarnings = FALSE)

steps <- c("primary-log", "primary-natural", "term-spread", "pcv",
           "target-terms", "family", "covariate-date", "anomalies", "low-count",
           "covariates", "horizon-spec")
only <- strsplit(Sys.getenv("REFITS_ONLY"), ",", fixed = TRUE)[[1]]
stopifnot(all(only %in% steps))

# Run a script that only acts when it is the top-level script, in its own
# process; stop if it fails
run_script <- function(...) {
  status <- system2(file.path(R.home("bin"), "Rscript"), shQuote(here(...)))
  if (status != 0) stop("failed: ", file.path(...))
}

step <- function(name, expr) {
  stopifnot(name %in% steps)
  if (length(only) > 0 && !name %in% only) {
    message("== not selected ", name)
    return(invisible())
  }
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

# These read output/log/fit.rds and results.rds from primary-log
step("term-spread", run_script("R", "term-spread-draws.R"))
step("pcv", run_script("R", "model-variance-pcv.R"))
step("target-terms", run_script("R", "target-difficulty-terms.R"))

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

step("horizon-spec", {
  source(here("R", "sensitivity", "check-horizon-spec.R"))
  fit_horizon_specs()
})

message("== all steps finished ", format(Sys.time()))
