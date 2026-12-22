

[![Zenodo](https://img.shields.io/badge/Code%20DOI-10.5281/zenodo.14903161-blue)](https://doi.org/10.5281/zenodo.14903161)
[![medRxiv](https://img.shields.io/badge/medRxiv-10.1101/2025.04.10.25325611-blue)](https://doi.org/10.1101/2025.04.10.25325611)

## Confounding and variation in forecast performance: a multilevel analysis of European COVID-19 forecasts

Katharine Sherratt (1), Rok Grah (2), Bastian Prasse (2), Friederike
Becker (3), Jamie McLean (1), Sam Abbott (1), Sebastian Funk (1)

1)  Centre for Mathematical Modelling of Infectious Diseases, London
    School of Hygiene & Tropical Medicine
2)  European Centre for Disease Prevention and Control
3)  Institute of Statistics, Karlsruhe Institute of Technology


Abstract

Forecast comparisons show variation in performance, with no clear link to forecasting methods.
Forecast Hubs create an observational cohort of many independent forecasters; however, forecasters choose which targets to forecast, so evaluation is easily confounded by varying difficulty across targets.
We propose a multilevel regression approach to adjust for features of forecasters' methods and their targets together.
We demonstrate this by comparing performance among five forecasting model structures, against remaining variation in performance.

We evaluated 47 models' forecasts of weekly COVID-19 cases and deaths from over two years across 32 European countries.
We scored against observed data with the weighted interval score of log-transformed values (LWIS).
We classified each model by structure (agent-based, mechanistic, semi-mechanistic, statistical, or human judgement), and estimated the effect of model structure in a generalised additive mixed model.
We adjusted for the epidemiological outcome, its level and recent growth, the dominant pathogen variant, the country, the forecast week and horizon, and differences between individual models.

We found performance was associated more with features of the forecast target, such as its horizon and forecast week, than with model structure.
In our sample, only semi-mechanistic models were notably different from the average of the five model structures, with poorer performance (ratio 1.23, 95% CI 1.03 to 1.45); the other four had ratios of 0.92 to 0.98, all intervals spanning 1.
Adjusting for target difficulty narrowed the range of performance between individual models, but performance still varied widely, suggesting substantial room for undocumented differences in forecasting methods affecting accuracy.

Improving forecasting methods depends on identifying which methodological choices change predictive accuracy.
This demands a detailed record of underlying forecasting methods, as well as accounting for shared epidemic conditions.
In the absence of controlled study design, we recommend that analysts comparing forecasters observed across many targets make use of methods for high-dimensional observational data.
This includes adjustment for confounding and models for clustered data.
By better accounting for epidemic conditions, evaluation can give a clearer account of varying performance and more interpretable feedback across forecasting methods.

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