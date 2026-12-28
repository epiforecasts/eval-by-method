# Project Overview

This is an R-based research project analysing COVID-19 forecast accuracy across European models.

## Abstract

Source of truth: `report/quarto/_abstract.qmd`. Copy below, resync when that file changes.

What makes one forecast more accurate than another?
Forecast performance represents a mix of forecasters' skill, and predictive difficulty of the target.
Many methods are used in infectious disease prediction, but it is not clear whether there are common themes influencing their accuracy.
Forecast Hubs create an observational cohort of many independent forecasters using different methods with differing skill.
Meanwhile, forecasters do not participate evenly across forecast targets of differing difficulty.
This confounds evaluation, making it hard to trace the influence of different forecasting methods.
We propose a multilevel regression approach to adjust for features of forecasters' methods and their targets together.

We evaluated 47 models' forecasts of weekly COVID-19 cases and deaths from over two years across 32 European countries.
We classified each model by structure (agent-based, mechanistic, semi-mechanistic, statistical, or human judgement), and scores forecasts against observed data with the weighted interval score of log-transformed values (LWIS).
We used a generalised additive mixed model to estimate the effect of model structure, adjusted for the epidemiological outcome, its level and recent growth, the dominant pathogen variant, the country, the forecast week and horizon, and differences between individual models.
We assessed the change in variance and remaining variation between individual models.

We found performance was associated more with features of the forecast target, such as its horizon and forecast week, than with model structure.
In our sample, only semi-mechanistic models were notably different from the average of the five model structures, with poorer performance (ratio 1.23, 95% CI 1.03 to 1.45); the other four had ratios of 0.92 to 0.98, all intervals spanning 1.
Adjusting for target difficulty narrowed the range of performance between individual models, but performance still varied widely, suggesting substantial room for undocumented differences in forecasting methods affecting accuracy.

Identifying which methodological choices change predictive accuracy demands a detailed record of underlying forecasting methods, as well as accounting for shared epidemic conditions.
In the absence of controlled study design, we recommend that analysts comparing forecasters observed across many targets make use of methods for high-dimensional observational data.
This includes adjustment for confounding and models for clustered data.
By better accounting for epidemic conditions, evaluation can give a clearer account of varying performance and more interpretable feedback across forecasting methods.


## Project Structure

### Core Analysis Scripts (R/)

- **process-score.R**: Computes forecast scores using the `scoringutils` package
  - Scores forecasts on both natural and log scales: log on weekly counts (log(count + 1)), natural per 100,000 population
  - Calculates weighted interval scores (WIS)
  - Outputs: `data/scores-raw-{case|death}.csv`

- **process-data.R**: Data preparation and integration
  - Combines scores with explanatory variables (model classification, variant phases, country targets)
  - Calls utility functions for metadata, variants, and location data
  - `process_data(covariate_date, covariate_lag_weeks)`: `"forecast"` with lag 1 (the model's setting) joins incidence, trend and variant phase at the week ending 8 days before the forecast date; also the function's default. Descriptive tables and figures pass `"target"`
  - `observed_covariates()`: weekly incidence, trend, growth and variant phase per outcome and location, missing weeks left missing; `process_data()` joins it to each forecast

- **analysis-model.R**: Main statistical analysis using Generalized Additive Mixed Models (GAMM)
  - Models WIS adjusting for: incidence (set in `model_data()` to follow the scores: log(count + 1) on the log fit, per 100,000 on the natural fit; raw count kept as `Count`) and growth on counts (one smooth per outcome), variant phase, location, forecast week by outcome (random effect; saved as `results$forecast_week`, not in `effects`), horizon, model-specific effects (per-model horizon deviation plus a model-by-outcome random effect), team (random effect; `model_team()` in `process-data.R`)
  - Team and model effects are separable only in the five teams with several models, so every model effect is reported as model + team (`model_horizon_effects()`); the team term is reported only as the within-team correlation (`results$checks$vcomp$team`, from `within_team_correlation()`). `results$team` is for checks, not for tables or figures
  - Excludes the Hub ensemble and the Hub baseline (`is_hub_model()` in `process-data.R`); the baseline's scores stay in `data/scores-raw-*.csv` as the reference for relative skill
  - Isolates the impact of model structure as a fixed effect, `Structure * Epi_target`, sum-to-zero coded in `fit_wis()`: each structure is a contrast to the unweighted average of the five, the pooled effect is the equal average of its two outcomes, and intervals come from `vcov()` (`structure_target_effects()`, `structure_pooled_effects()` in `R/utils-effects.R`). The random-effect version is the `structure-random` sensitivity row. The unadjusted structure effect is the univariate fixed effect `wis ~ Structure`, coded the same way (`structure_unadjusted_effects()`). Single or multi-country (`CountryTargets`) is descriptive only, not adjusted for
  - Uses `mgcv`, `gammit`, and `gratia` packages
  - Outputs (per scale, under scale-named subdirs of `output/` — `log/`, `natural/`): `results.rds` (includes fitted `data`; `checks` holds `k`, `concurvity` and `vcomp`, the variance components for intraclass correlations from `variance_components()`), `fit_obs.rds` (observed, fitted, deviance and randomised quantile residuals via `quantile_residuals()`, P(zero), and target-week/origin keys), and diagnostic plots (`plots/check_joint.png`)
  - Defines `model_wis(scoring_scale, family_link = "log", output_dir, spec_label, covariate_date = "forecast", covariate_lag_weeks = 1)`; sourcing alone fits nothing. Covariates are measured in the week ending 8 days before the forecast date (see `process_data()`); `covariate_date = "target"` gives the earlier target-week version. Call it once per scale (`log`, `natural`) to write outputs. Must be run separately before rendering: the report loads its functions (through `plot-model-results.R` and `analysis-variation.R`) but never fits, and only reads `output/log/results.rds`
  - `spec_label` archives that fit's `appraise()` panel and residual/fit statistics under `output/diagnostics/`, upserting a row in `fit-summary.csv` keyed on (`spec_label`, `scale`) so successive model specifications stay comparable. Pass a new label whenever the specification changes.
  - `fit_wis(formula, data, family_link)` holds the shared `bam()` settings (Tweedie, fREML, discrete, sum-to-zero contrasts for factors in fixed terms); used by `model_wis()` and the sensitivity notebooks

- **analysis-descriptive.R**: Descriptive statistics and summary tables
  - Bootstrap confidence intervals
  - Score distributions by model characteristics
  - `print_table_progression()`: main table of structures, from crude score to adjusted effect

- **analysis-variation.R**: Variation in performance between and within the terms of the primary fit; sourcing alone writes nothing. Reads `output/log/fit.rds` (local only) and `results.rds`; run the drivers after `model_wis("log")`, as the `term-spread`, `pcv`, `target-terms` and `weekly-difficulty` steps of `run-refits.R`
  - `term_spread_draws()` / `run_term_spread()`: SD of each term of the adjusted model with each distinct value counted once, intervals over 1000 draws of the coefficients → `output/log/term-spread-draws.rds`. `term_spread()` labels the saved `term_sd_levels()`, with each term's DAG node (`node`), for tables and `plot_term_spread()`, which adds one approximate row for the individual forecast from `results$checks$vcomp$var_dist`. `term_sd_levels()` and its helpers stay in `analysis-model.R`, as `model_wis()` calls them
  - `target_difficulty_terms()` / `run_target_terms()`: target mix between models: per model, the average contribution of each target term over its own forecasts, from the primary fit with coefficients fixed (no refits); SD between models over 1000 draws → `output/log/target-difficulty-terms.rds`. Grouped by DAG node in panel C of `fig-model-variation` (`model_decomposition()` in `plot-model-results.R`); per term in `fig-supp-target-mix` (`plot_target_mix()`)
  - `model_pairs()` / `pair_differences()` / `summarise_differences()`: size of the difference in mean LWIS between two models on the targets both forecast (at least 100), by whether they share a participant or structure. From observed scores, no fit and no intervals; computed on render for Results, Discussion and `tbl-supp-pair-differences`. `same_target_differences()` repeats the same-structure comparison on the same targets
  - `run_pcv(n_draws, subsample, out_dir)`: variance between the 47 models' effects in three fits (unadjusted, adjusted for target without structure, adjusted model) and the proportional change in variance (PCV) between steps → `output/log/model-variance-pcv.rds`. Caches the two extra fits under `output/log/`. Needs `model_total_effects()`, so source `plot-model-results.R` first; takes ~10 min, run detached
  - `weekly_difficulty()` / `run_weekly_difficulty()`: expected difficulty by forecast week: the primary fit's target terms averaged over every country and horizon each week (`standard_target_grid()`, covariates as `process_data()`), whichever models took part; centred within outcome, intervals over 1000 draws; with the raw weekly mean LWIS and variant-phase start dates → `output/log/weekly-difficulty.rds`. Panel C of `fig-participation-time`

- **plot-model-results.R**: Visualization of GAMM model effects
  - Adjusted vs unadjusted effects by model
  - Supports anonymized output for peer review
  - `structure_progression()`: crude score, pairwise relative skill (`relative_lwis()`, one comparison per outcome), target difficulty (`target_difficulty()`, the LWIS expected from an average model on the same forecasts, from the saved GAMM fit) and adjusted effect, each relative to the geometric mean of the five structures

- **plot-model-flow.R**: STROBE-style model-inclusion flowchart (`create_model_flow()` → `output/flowchart.png`)

- **dag-check.R**: Defines and visualises the DAG used to reason about confounding (`ggdag`)

### Sensitivity Scripts (R/sensitivity/)

- **check-family.R**: Gamma against Tweedie on the primary specification, both with a 1e-7 constant so they share a response vector; the Tweedie without the constant is the primary row (Gaussian dropped as misspecified)
- **check-anomalies.R**: Primary refitted without forecasts around Hub-flagged data anomalies (`drop_anomalies()`, flags in `data/anomalies.csv`)
- **check-low-count.R**: Primary refitted without forecasts whose covariate week had fewer than 10 counts, where the Tweedie fits worst (`drop_low_count()`)
- **check-covariates.R**: Primary refitted with the two viable alternatives to the structure term: one structure effect instead of structure by outcome, and the random-effect structure term. Other earlier choices (single or multi-country, categorical trend, no variant phase, no model-by-outcome term, separate per-model horizon curves) are not refitted; reasons in `tbl-supp-covariate-choices`. Joint model only; compact caches in `output/sensitivity/covariates/<label>.rds`, reused when formula and n match
- **run-refits.R**: Runs the primary and every cited sensitivity fit in one detached, resumable batch
- **compare-log-scale.R**: Primary against two fits on rates per 100,000 (log(rate + 1), the primary until December 2026, and log(rate + 0.01)); writes `output/sensitivity/log-offset/comparison.csv` and curves. The two earlier fits are local inputs, see the script header
- **check-covariate-date.R**: Primary (covariates a week before the forecast date) against covariates in the target week. The target-date fit is archived in `output/sensitivity/covariate-date/target/<scale>/` (`fit_target_date()` refits it); writes covariate agreement and effects comparisons
- **check-horizon-spec.R** / **check-horizon-spec.qmd**: Sensitivity to the model-by-horizon specification (reduced model, six specifications; cached fits in `output/sensitivity/horizon-spec/`)
- **model-building.qmd**: Notebook documenting model specifications tried

### Utility Scripts (R/)

- **utils-data.R**: Access forecasts, observations, and population data; `download_obs()` / `download_pop()` also write CSVs to `data/`; `classify_trend()` holds the ±5% trend rule
- **utils-metadata.R**: Model names, submissions, and metadata classification helpers
- **utils-variants.R**: COVID-19 variant phase classification

### Data (data/)

- `covid19-forecast-hub-europe.parquet`: Raw forecast submissions
- `observed-{case|death}.csv`: Observed incidence data
- `model-classification.csv`: Model categorization by structure and specificity
- `populations.csv`: Population data by location
- `scores-raw-{case|death}.csv`: Computed forecast scores (generated)
- `variants/`: Raw variant-surveillance inputs (`ch-hosp.csv`, `ch-wgs.csv`, `eu-ecdc.csv`, `uk-ukhsa.csv`) used by `utils-variants.R`

### Manuscript text (prose and writing)

The manuscript prose lives in per-section Quarto files under `report/quarto/`, assembled by `report/manuscript.qmd`. **Edit the relevant section file for any writing change:**

- `report/quarto/_abstract.qmd` — abstract
- `report/quarto/_background.qmd` — background
- `report/quarto/_methods.qmd` — methods
- `report/quarto/_results.qmd` — results (also holds the analysis code chunks)
- `report/quarto/_discussion.qmd` — discussion
- `report/quarto/_references.qmd` — references
- `report/quarto/supplement/` — supplement prose and code, as seven fragments (`_setup`, `_intro`, `_data`, `_covariates`, `_model`, `_estimates`, `_sensitivity`), one section each. Edit the relevant fragment for any supplement writing change; fragments hold subsections only (no top-level section heading, which the including page supplies).
- `submission/Revision_reviews-response.md` — tracks reviewer suggestions and planned response; X marks completion. Consult when making revision-related changes.
- `submission/first/` — archived original submission (manuscript PDF/DOCX, cover letter, supplement, `reviews.md`, and the `results.rds` from that round).

### Rendered analysis (code and outputs)

- `report/manuscript.qmd` — assembles the `report/quarto/_*.qmd` sections. Not itself a render target: its includes are project-root-relative (`/report/quarto/…`), which only resolve when a file at the repo root is the top-level document. Render `index.qmd` instead (see below).
- `report/quarto/_results.qmd` — results section; sources R scripts and renders figures/tables.
- `report/supplement.qmd` — combined supplement, PDF only. Includes all seven `report/quarto/supplement/_*.qmd` fragments in order and renders to `_site/report/supplement.pdf`. Includes are relative (`quarto/supplement/_x.qmd`), not project-root-relative.
- `report/supplement/` — supplement website pages, one per section (`index`, `data`, `covariates`, `model`, `estimates`, `sensitivity`), each a thin wrapper including the setup fragment and its own section fragment via a relative path (`../quarto/supplement/_x.qmd`). `report/supplement/_metadata.yml` sets the shared front matter (toc, code-fold). `index.qmd` carries an `aliases` entry so the pre-split `report/supplement.html` URL still resolves, landing on the overview page.
- Site build (`quarto render` uses `_quarto.yml` → `_site/`): renders `index.qmd` (a thin wrapper including `report/manuscript.qmd`), `report/supplement.qmd`, and the pages under `report/supplement/`. The navbar's Supplement item is a dropdown linking each page plus the combined PDF. Bibliography `report/references.bib`, style `report/plos-computational-biology.csl`. CI (`render-report.yaml`) installs TinyTeX before rendering, needed for the supplement PDF build.
- Word and PDF: `sh render-docs.sh [docx|pdf|all]` renders the manuscript (`index.qmd`) and the combined supplement (`report/supplement.qmd`) to `outputs/docs/{manuscript,supplement}_<date>_<commit>.<ext>` (gitignored; `-dirty` if `report/` had uncommitted edits, so a returned review copy can be integrated against the commit it came from). Several minutes per format, so run it detached (command in the script header). Tables that use kableExtra must go through `style_kable()` (or skip kableExtra outside HTML and LaTeX), or the docx render stops.
- Pre-print: [medRxiv 10.1101/2025.04.10.25325611](https://doi.org/10.1101/2025.04.10.25325611)

**Note**: manuscript prose and rendered analysis are separate. The section `.qmd` files are not auto-generated — changes to analysis code and changes to manuscript text must be coordinated manually.

## Reproducing the Analysis

### Setup Environment

```r
# Install renv if needed
install.packages("renv")

# Restore package environment
renv::restore()
```

### Run Analysis Pipeline

```r
# 1. Score forecasts on natural and log scales
source(here("R", "process-score.R"))

# 2. Prepare and integrate data
source(here("R", "process-data.R"))

# 3. Fit GAMM to weighted interval scores (run before rendering).
#    Sourcing only DEFINES model_wis(); call it per scale to write output/<scale>/.
source(here("R", "analysis-model.R"))
model_wis(scoring_scale = "log",     output_dir = here("output", "log"),
          spec_label = "primary")
model_wis(scoring_scale = "natural", output_dir = here("output", "natural"),
          spec_label = "primary")

# 3b. Variation outputs read by the manuscript, from the saved log fit
#     (run-refits.R runs these as steps; PCV takes ~10 min, run detached).
source(here("R", "analysis-variation.R"))
source(here("R", "plot-model-results.R"))   # model_total_effects(), for run_pcv()
run_term_spread()
run_target_terms()
run_weekly_difficulty()
run_pcv()

# 4. Render the manuscript alone (supplement is a separate page)
#    Render index.qmd, NOT report/manuscript.qmd — the latter's includes are
#    project-root-relative and fail when it is the top-level document.
# quarto render index.qmd

# Or build the full two-page website (manuscript + supplement, with navbar):
# quarto render   # uses root _quarto.yml; renders index.qmd and report/supplement.qmd
```

## Making Changes

| Task | Where to edit |
|---|---|
| Change manuscript prose (wording, framing, conclusions) | Relevant `report/quarto/_*.qmd` section file |
| Change analysis, model, or figures | Relevant `R/` script. `_results.qmd` sources `process-data.R`, `analysis-descriptive.R`, `plot-model-results.R` at render (which loads the functions of `analysis-variation.R` and `analysis-model.R`). But `model_wis()`, the `run_*()` variation drivers and `plot-model-flow.R` are **not** run — re-run them (and regenerate the flowchart) to refresh `output/` before rendering |
| Respond to a reviewer comment | Check `submission/Revision_reviews-response.md`, update `R/` script if needed, then update the relevant `report/quarto/_*.qmd`, mark as completed in `submission/Revision_reviews-response.md`, and close the relevant Github Issue with a note |
| Add or change a supplementary figure | Relevant `R/` script + the relevant `report/quarto/supplement/_*.qmd` fragment |
| All changes | Update `NEWS.md` (change log; newest first) |

## Dependencies

Major R packages:
- `mgcv` - Generalized Additive Models
- `gammit` - GAMM utilities
- `gratia` - GAM plotting
- `scoringutils` - Forecast scoring
- `arrow` - Parquet file handling
- `tidyverse` ecosystem (dplyr, tidyr, ggplot2, readr, purrr)
- `here` - Path management
- `lubridate` - Date handling

## Task list

Outstanding issues.
Status: [ ] not started, [x] done.
- [x] Update manuscript text to clarify what the structure term reports. Superseded by the structure-by-outcome interaction: the pooled effect is now a contrast across a structure's two cells and carries real estimates, so the text reports imprecision rather than a term shrunk to nothing.
- [ ] Model fitting outputs are labelled `primary` in `output/diagnostics/fit-summary.csv` (previously `forecast-lag1`, and before that `primary-fs`). Pass that `spec_label` when refitting the primary specification, or the Methods chunk reading the Tweedie power parameter finds no row. Rename once the term for the covariate week is settled.
- [ ] Add `crossref` numbering configuration for the `fig-supp-*`/`tbl-supp-*` labels introduced by the modular supplement split, once the chapter-lettered numbering scheme (so labels match between the web pages and the PDF) is finalised in a local spike.

### Verification
After changing `analysis-model.R` (or upstream scoring/data), regenerate the saved model outputs first — the manuscript reads `output/log/results.rds` and `fit_obs.rds`, it does not re-fit. Stale outputs render silently wrong, or break (e.g. the supplement density chunk needs `results$data`). Then run `quarto render index.qmd` for the manuscript alone, or `quarto render` for the full site, and check figures render correctly.
