

[![Zenodo](https://img.shields.io/badge/Code%20DOI-10.5281/zenodo.14903161-blue)](https://doi.org/10.5281/zenodo.14903161)
[![medRxiv](https://img.shields.io/badge/medRxiv-10.1101/2025.04.10.25325611-blue)](https://doi.org/10.1101/2025.04.10.25325611)

## Adjusting for target difficulty in forecast evaluation: model structure in European COVID-19 forecasts

Katharine Sherratt (1), Rok Grah (2), Bastian Prasse (2), Friederike
Becker (3), Jamie McLean (1), Sam Abbott (1), Sebastian Funk (1)

1)  Centre for Mathematical Modelling of Infectious Diseases, London
    School of Hygiene & Tropical Medicine
2)  European Centre for Disease Prevention and Control
3)  Institute of Statistics, Karlsruhe Institute of Technology


Abstract

Improving forecasting methods depends on evaluating and identifying which among many methodological choices influence resulting predictive accuracy.
Recent investment in infectious disease modelling has enabled many modelling teams to contribute predictions for pre-specified targets in standardised format to public forecasting challenges, creating a potential dataset for this evaluation.
However, when forecasting teams contribute opportunistically, comparisons between their forecasts are open to both bias and confounding, whereby the apparent effect of the forecasting method can be misconstrued due to uneven distribution in the difficulty of the forecast target across forecasting methods.
With both high-dimensional data and potential selection effects, evaluation then requires suitable methods for adjustment.
We propose a regression modelling approach that jointly adjusts for features of the forecast and its target together.

We evaluated 48 models' forecasts of weekly COVID-19 cases and deaths from over two years across 32 European countries, scored against observed data with the weighted interval score of log-transformed values (LWIS).
We classified models by structure (agent-based, mechanistic, semi-mechanistic, statistical, or human judgement), and estimated the effect of model structure in a generalised additive mixed model adjusting for the epidemiological outcome, its level and recent growth, the dominant pathogen variant, the country, the forecast week, the forecast horizon, and differences between individual models.

Only semi-mechanistic models were clearly different from the average of the five model structures, with a 24% higher LWIS (ratio 1.24, 95% CI 1.08 to 1.42); the other four had ratios of 0.89 to 1.03, all intervals spanning 1.
Adjustment removed the disadvantage of statistical models (ratio 1.18 before adjustment, 1.00 after) and weakened the advantage of judgement and agent-based models.
Performance was associated more with features of the forecast target, such as its horizon, country and forecast week, than with model structure.
Substantial variation between individual models remained unexplained, and rankings of individual models changed after adjustment (Kendall's rank correlation 0.23 between unadjusted and adjusted rankings).

Forecast Hubs could be better designed to explain causes of variation behind model performance.
Where a Hub is not designed for comparison, comparing its models is an observational study.
This needs the methods used for other high-dimensional observational data, such as adjustment for selection and models for clustered data, which are not yet widely used in infectious disease forecast evaluation.
In particular, comparing a sparse set of forecasts across multiple targets first requires accounting for the epidemiological conditions generating each target.

------------------------------------------------------------------------

### Getting started

#### Read

Read the work as it stands:

- The full paper (background, methods, results, discussion) is in
  [report/manuscript.qmd](./report/manuscript.qmd), which assembles the
  section files in [report/quarto/](./report/quarto/).
- The supplement is assembled from fragments in
  [report/quarto/supplement/](./report/quarto/supplement/);
  [report/supplement.qmd](./report/supplement.qmd) combines them into a
  single PDF, and [report/supplement/](./report/supplement/) renders
  them as separate website pages.
- The pre-print is on
  [medRxiv](https://doi.org/10.1101/2025.04.10.25325611).

#### Reproduce

To re-run the analysis end to end, without editing anything:

1.  Restore the package environment
    ([renv](https://rstudio.github.io/renv/articles/renv.html)):

    ``` r
       renv::restore()
    ```

2.  Data is already in `data/`. To re-download it from public sources,
    see the [data/README](data/README.md).

3.  Score forecasts on the log and natural scales (writes to `data/`):

    ``` r
       source(here("R", "process-score.R"))
    ```

4.  Assemble scores with explanatory variables:

    ``` r
       source(here("R", "process-data.R"))
    ```

5.  Fit the GAMM to the weighted interval score (writes to `output/`):

    ``` r
       source(here("R", "analysis-model.R"))
    ```

6.  Render the manuscript, or the full site (manuscript, supplement PDF,
    and supplement pages):

    ``` sh
       quarto render index.qmd   # manuscript only
       quarto render             # manuscript + supplement PDF + supplement pages
    ```

    Render `index.qmd`, not `report/manuscript.qmd`: the latter’s
    includes are project-root-relative and only resolve when a file at
    the repo root is the top-level document.

    `analysis-model.R` must be run before rendering — it is not sourced
    by the results section.

#### Explore

A guide to the codebase:

- `R/` — analysis and utility scripts:
  - `process-score.R` scores forecasts; `process-data.R` joins scores to
    explanatory variables; `analysis-model.R` fits the GAMM;
    `analysis-descriptive.R` builds summary tables;
    `plot-model-results.R` and `plot-model-flow.R` make the figures;
    `dag-check.R` defines the confounding DAG.
  - `utils-data.R`, `utils-metadata.R`, `utils-variants.R` — data
    access, model metadata, and variant-phase classification.
  - `R/sensitivity/` — robustness checks (autocorrelation, link
    function, log-response model, model-building notebook).
- `data/` — forecasts (`covid19-forecast-hub-europe.parquet`), observed
  incidence, populations, model classification, and computed scores.
- `report/quarto/` — the manuscript section files;
  `report/quarto/supplement/` the supplement.
- `output/` — fitted model results and diagnostic plots, under
  scale-named subdirectories (`log/`, `log-resp/`, `natural/`).

------------------------------------------------------------------------

### Project docs

- [Authorship](https://docs.google.com/spreadsheets/d/18mt6c47MCzLdMAKth6Bv2PC7b10KYgWieExHHWLnP3Q/edit?gid=0#gid=0)