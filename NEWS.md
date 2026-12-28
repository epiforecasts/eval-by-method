# Change log

Notable changes to the analysis, manuscript, and repository.
Newest first.

## Unreleased: edits to Background

`report/quarto/_background.qmd`

- Text edits by the first author: Hub aim moved ahead of comparing methods; evaluation approaches split into averages, shared targets, and relative skill; dependence on the choice of baseline (Stapper and Funk 2025); variation between and within models as a source of insight (Cramer et al. 2022).
- Dropped the sentence that one score per model cannot separate a shared feature from the individual models; the Discussion still makes this point.
- One citation still to add, marked in the source.

## Unreleased: differences between pairs of models

`R/analysis-variation.R`, `R/analysis-supplement.R`, `report/quarto/_methods.qmd`, `report/quarto/_results.qmd`, `report/quarto/_discussion.qmd`, `report/quarto/supplement/_estimates.qmd`, `CLAUDE.md`

- Pairs of models compared on the targets both forecast, by whether they share a participant or structure (`model_pairs()`, `pair_differences()`): median difference in mean LWIS, no adjustment or intervals. Computed on render from `results.rds`; no refit.
- Results: same-structure models from one participant differ about as much as those from different participants (31% and 34%); over all pairs, models from one participant differ less (23% and 35%).
- Discussion: one sentence on the same-structure result, replacing the placeholder on models from one participant performing alike. Methods: paragraph and row in `tbl-variation-methods`. Supplement: new section with `tbl-supp-pair-differences` and `tbl-supp-participant-pairs` (models named).
- New text is marked with suggest notes.

## Unreleased: Hub purpose against this evaluation

`report/quarto/_background.qmd`, `report/quarto/_discussion.qmd`, `report/references.bib`

- Background: comparing methods extends the European Hub's primary aim of reliable near-term information (Sherratt et al. 2023).
- Discussion, closing paragraph: evaluation should depend on intended use (Beven 2025, added to `report/references.bib`); Hubs should communicate whether they serve public health use or model comparison.
- Both drafted from Kath's wording and marked with suggest notes.

## Unreleased: supplement Word review integrated

`report/quarto/supplement/_*.qmd`, `report/supplement.qmd`, `report/supplement/`, `_quarto.yml`, `report/quarto/_methods.qmd`, `R/process-data.R`, `render-docs.sh`

- Kath's tracked changes and comments from the Word supplement (rendered at `f3ad8c4`) applied to the fragments. Prose and layout only; figure and code changes follow separately.
- Dropped: participation map and target-count figure, rater-count table, epidemic growth window comparison (two weeks now justified a priori; comment in `process-data.R`), LLM agreement and disputed-model tables (now a link to `llm-classification.csv`), observed-against-fitted and target-week residual figures, one-week-ahead model effects, natural-scale relative skill rows, anomalies diagnostics, Section column of `tbl-supp-sensitivity`.
- Moved: forecast week with the other target terms; clustering check after the residual checks; Gamma/Tweedie comparison to Error family only; low-count forecasts under data processing; sensitivity list to main Methods.
- Cut where main Methods already says it: covariate selection, relative-skill method. LLM rater paragraph now names the model, prompt and schema.
- "Estimates" section renamed "Estimated performance"; model specification table gains covariate timing and error family rows.
- `render-docs.sh` stamps the source commit in output file names.
- Figures and tables from the same review (`R/plot-model-flow.R`, `R/plot-model-results.R`): one model-inclusion flowchart for both outcomes (55 submitted, 47 included); metadata table gives N forecasts and % participation of the 26,149 targets any model forecast; per-country curves use the Hub baseline; score components and coverage shown over all forecasts, per model, and as the average of models; country and variant phase effects adjusted only, ordered by ratio and by time; forest plot of raw partial effects beside the table; ranking table letters models within structure; human majority first in the rater figure.
- Follow-up decisions: raw partial effects as a forest plot only, numbers in `output/log/raw-partial-effects.csv` (written on render), models anonymised as in the ranking table; variant phase and forecast week effects side by side in one temporal figure after country; flowchart without the horizon box (excludes no model); panel A "Average of all forecasts"; WIS components on a diverging scale (underprediction red, dispersion grey, overprediction blue); suggest notes at the main-text gaps the review left.

## Unreleased: prose review, slimming pass

`report/quarto/_abstract.qmd`, `report/quarto/_methods.qmd`, `report/quarto/_results.qmd`, `report/quarto/supplement/_classification-llm.qmd`, `report/quarto/supplement/_model.qmd`, `report/quarto/supplement/_estimates.qmd`, `report/quarto/supplement/_sensitivity.qmd`, `CLAUDE.md`

- Abstract: Kath's edits to the opening, data and implications paragraphs; copy in `CLAUDE.md` resynced.
- Methods: covariate paragraphs replaced by `tbl-covariates` (term, reason, specification); the four post-fit summaries grouped under "Variation between models" with `tbl-variation-methods`; DAG caption kept to the graph; repeats cut (covariate week, structures forecasting at different times, model-count intervals, natural scale, causal caveat). Moved to the Supplement: LLM rater procedure, outcome-ratio reading, smooth specification, PCV mechanics, sensitivity list (new `tbl-supp-sensitivity`). Unadjusted fits moved to Comparison with current practice; baseline description beside relative skill.
- Results: LLM agreement moved to the Supplement; term-spread SDs beside `fig-term-spread`; relative-skill ranking beside the adjusted ranking; before/after ratio list, restated table values, repeated residual caveat and three sensitivity sentences cut; `tbl-structure` caption points to `tbl-covariates` for the adjustment set; `fig-term-spread` caption sentence split.
- Tables render to Word: Supplement tables go through `style_kable()`, and `print_table1()` and the disputed-models table drop kableExtra styling outside HTML and LaTeX.
- New `render-docs.sh`: manuscript and combined supplement to Word and/or PDF in `outputs/docs/`.

## Unreleased: structure figure in one row

`R/plot-model-results.R`, `report/quarto/_results.qmd`

- `fig-model-structure` panels A, B and C in one row on one shared structure axis (B and C use A's ridge baselines). Titles describe content ("Variation in forecast performance, averaged per model or structure"; "Between-structure variation"; "Between-model variation within structures"); axes carry adjustment ("Observed LWIS (unadjusted)"; "Adjusted ratio").
- `fig-model-variation` caption notes that its adjusted ratio includes the structure's effect, unlike `fig-model-structure` C.

## Unreleased: ANOVA graph by DAG node

`R/plot-model-results.R`, `R/analysis-variation.R`, `report/quarto/_results.qmd`, `report/quarto/_methods.qmd`, `report/quarto/supplement/_estimates.qmd`, `report/references.bib`, `CLAUDE.md`

- `fig-term-spread` grouped by DAG node: forecast target, observed epidemic conditions, model (structure, individual model, individual model by horizon), and one approximate row for the individual forecast, the Tweedie variance on the log scale at the mean expected LWIS (`var_dist`; Nakagawa, Johnson and Schielzeth 2017, added to `report/references.bib`). Model structure added back, pooled over outcomes, with a caption note that noise inflates the SD of five estimates. All rows in grey.
- `term_spread()` gains a `node` column.
- `fig-covariate-smooths` moves to the Supplement as `fig-supp-covariate-smooths`; its ratios stay in a Results chunk, and the two Results references now point to the Supplement.
- Methods placeholder for the individual forecast row.

## Unreleased: each model's performance and its parts in the variation figure

`R/plot-model-results.R`, `report/quarto/_results.qmd`, `report/quarto/_methods.qmd`, `report/quarto/_discussion.qmd`, `report/quarto/supplement/_estimates.qmd`, `CLAUDE.md`

- `fig-model-variation` panel C replaced: in place of the SD of target mix by term, each model's ratio to the average model before adjustment (A's x-axis) and after (A's y-axis), with the parts in between as boxes over the 47 models: forecast target (country, horizon, outcome, week), observed epidemic conditions (incidence, growth, variant phase), model structure and individual model. New `model_decomposition()`. Panel B drawn in grey.
- The per-term target mix moves to the Supplement as `fig-supp-target-mix` (new `plot_target_mix()`), boxes by term grouped by DAG node.
- `Suggest` comments in Results, Methods and Discussion: the horizon term's spread between models comes from the 8 models that did not forecast all four horizons.

## Unreleased: expected difficulty by forecast week in the participation figure

`R/analysis-variation.R`, `R/sensitivity/run-refits.R`, `output/log/weekly-difficulty.rds`, `report/quarto/_results.qmd`, `report/quarto/_methods.qmd`, `CLAUDE.md`

- `fig-participation-time` reordered as incidence (A), weeks each model forecast (B), and a new panel C: expected difficulty of each forecast week, the primary fit's target terms averaged over every country and horizon whichever models took part, as a ratio to the outcome's average week with 95% intervals, against the raw weekly mean LWIS of the models that forecast. Vertical lines mark when each variant phase first appeared (median across countries). The count of active models per week is dropped from the figure; the text still reports it.
- New `weekly_difficulty()` / `run_weekly_difficulty()` (with `standard_target_grid()`) in `analysis-variation.R` write `output/log/weekly-difficulty.rds` from the saved fit, no refit; added as the `weekly-difficulty` step of `run-refits.R`.
- Placeholders in Methods and Results for the sentences describing the new panel.

## Unreleased: discussion in standard order

`report/quarto/_discussion.qmd`, `report/quarto/_background.qmd`, `report/quarto/_methods.qmd`, `report/quarto/_results.qmd`, `report/references.bib`

- Discussion reordered without rewording: principal findings, strengths and limitations, confounding by target mix and current practice, model structure and between-model variation, implications for Hubs, conclusion. Placeholders mark sentences still to write (target mix by horizon and timing, strengths, agreement with pairwise relative skill, within-participant similarity).
- Results: availability of classification metadata (longer methods description, data inputs, GitHub/GitLab link, any DOI), computed from `data/llm-classification/inputs.csv`. Discussion: rater disagreement did not track the amount of methods text; measuring metadata completeness against EPIFORGE items and transparency indicators as further work (cites Heus et al. 2019, Serghiou et al. 2021, added to `report/references.bib`).
- Background: aims stated explicitly (adjust for target mix; estimate how much between-model variation structure explains), led into by why one score per model cannot separate shared features. Grammar fixes and two repeated sentences cut.
- Methods: "effect" defined once as an adjusted association, not a causal claim, so it can stay in use elsewhere.

## Unreleased: variation analyses in one script

`R/analysis-variation.R`, `R/plot-model-results.R`, `R/sensitivity/run-refits.R`, `R/analysis-model.R`, `R/README.md`, `CLAUDE.md`, `report/quarto/_results.qmd`, `report/quarto/supplement/_estimates.qmd`

- New `R/analysis-variation.R` replaces `R/term-spread-draws.R`, `R/target-difficulty-terms.R` and `R/model-variance-pcv.R`. Like `analysis-model.R`, sourcing it only defines functions; `run_term_spread()`, `run_target_terms()` and `run_pcv()` write the same three `output/log/*.rds` files, which the manuscript reads unchanged.
- `run-refits.R` calls the drivers in-process, in place of `run_script()`, which is removed. Step names and markers are unchanged.
- `term_spread()` moved from `plot-model-results.R`, which now sources `analysis-variation.R`.
- `target_terms()` renamed `target_term_labels()`: `_results.qmd` holds a data object of the same name. The `PCV_DRAWS`, `PCV_SUBSAMPLE` and `PCV_OUT` environment variables are now the `n_draws`, `subsample` and `out_dir` arguments of `run_pcv()`.

## Unreleased: between-model variation figure with PCV and target mix

`R/plot-model-results.R`, `R/target-difficulty-terms.R`, `R/sensitivity/run-refits.R`, `output/log/target-difficulty-terms.rds`, `report/quarto/_results.qmd`, `report/quarto/_methods.qmd`, `report/quarto/supplement/_estimates.qmd`, `report/references.bib`, `CLAUDE.md`

- Results: `fig-model-variation` has three panels: (A) each model's ratio before and after adjustment; (B) SD between models unadjusted, adjusted for target, and adjusted for target and structure, labelled with the proportional change in variance (PCV); (C) variation in target mix between models, by target feature. The term-spread panel is its own figure, `fig-term-spread`, under Epidemic context. The ranks panel is dropped; rank results cite the Supplement.
- New `R/target-difficulty-terms.R`: per model, each target term's average contribution over its own forecasts, from the one primary fit with coefficients fixed, and the SD between models over 1000 draws. Added as the `target-terms` step of `run-refits.R`.
- Methods: PCV (finite-population form, over the 47 fitted model effects) and target-mix paragraphs; Merlo et al. 2005 added to `report/references.bib`. Results: paragraph on panels B and C, values inline from the saved outputs with `stopifnot()` guards on each claim. Supplement: structure PCV sentence. Prose drafted by Claude for Kath to revise.
- Supplement: the share of between-model variance from model structure now comes from the PCV. `structure_model_share()` removed: it used the spread of five noisy fixed effects and overstated the share.
- Results: "between models" in place of "across models" in the range sentence.
- Background: the target-mix problem named as compositional confounding, citing Merlo et al. 2005 alongside Nicholl 2007 (citation key corrected from `nicholls2007`). Discussion: variation remaining after adjustment interpreted as methods affecting performance over and above the targets chosen, citing Merlo et al. 2005.
- Panel B titled "Change in variance between models": a PCV can be negative, so not "explained".

## Unreleased: retitled to confounding, variation and multilevel analysis

`_quarto.yml`, `index.qmd`, `README.md`, `report/supplement.qmd`, `report/quarto/supplement/_intro.qmd`, `CLAUDE.md`, `report/quarto/_abstract.qmd`, `report/quarto/_background.qmd`, `report/quarto/_methods.qmd`, `report/quarto/_results.qmd`, `report/quarto/_discussion.qmd`, `report/references.bib`, `submission/development-since-first-submission.md`

No change to the analysis.

- Retitled "Confounding and variation in forecast performance: a multilevel analysis of European COVID-19 forecasts" (manuscript, supplement, site, README, co-author note). The previous title named only target difficulty.
- Methods: a participant's choice of targets is named as confounding the effect of model structure, matching the DAG.
- Discussion: participants' choice of targets is called confounding, not selection bias. Confounding by indication would remain only for difficulty the target features do not capture.
- Discussion: Merkle et al. 2017 cited for modelling forecasters' choice of questions, with the novelty claim narrowed to infectious disease evaluations; Nicholl 2007 cited for the constant risk fallacy, with proxies for difficulty, extrapolation to all targets and untested interactions named as limitations. Both added to `report/references.bib`.
- Discussion: withholding a forecast expected to score poorly is separated from stopping after poor performance, which adjustment can account for.
- "Target mix" introduced in the Background for the set of targets a model forecast, by analogy with case mix; reintroduced at the start of the Discussion, and used in Methods and Results.
- Abstract and Background: "confounding" in place of "selection effects", with the abstract's two sentences on it merged. Same term in the co-author note. Abstract copies in `README.md` and `CLAUDE.md` resynced.
- Discussion: estimates described as applying to the models that joined this Hub.
- Results: the caption of the model structure table calls the adjusted model multilevel.

## Unreleased: consistent terms for participants, targets and forecasts

`report/quarto/_*.qmd`, `report/quarto/supplement/`, `R/dag-check.R`, `R/analysis-descriptive.R`, `R/analysis-supplement.R`, `R/plot-model-results.R`, `CLAUDE.md`

No change to the analysis. One term for each concept:

| Term | Meaning | Replaces |
|---|---|---|
| Participant | The individual or team submitting one or more models to the Hub. The data and code keep `Team` | team, modelling team, forecast producer |
| Forecaster | Anyone who forecasts, in general statements only | |
| Forecast target | One combination of country, outcome, forecast week and horizon | |
| Forecast week | The week a forecast was made, now defined in Methods | forecast origin |
| Target mix | Which targets a model forecast, and how its forecasts were spread across them | case mix, selection |
| Epidemic conditions | Incidence, growth and variant phase; "observed epidemic conditions" in the DAG | target characteristics, time-varying factors |
| Target features | The forecast target and its epidemic conditions | |
| Forecast | One model's submission for one target | prediction |
| Forecast trajectory | One model's forecasts across horizons | |
| Adjusted model | The regression with all terms | joint model, fully adjusted model |
| Unadjusted | Mean LWIS, or a regression with a single covariate | crude |
| Pairwise relative skill | | relative WIS |

- The participation percentage per model is now "Targets forecast (%)".
- Caption of the between-model variation figure lists the three rankings shown (unadjusted, pairwise, adjusted).
- Abstract: "associated more with" in place of "driven by". One escaped citation fixed in the Background.

## Unreleased: "multilevel" as the term for the model

`report/quarto/_background.qmd`, `report/quarto/_methods.qmd`

- The model is called multilevel throughout, following Gelman and Hill (2006), in place of a mix of hierarchical and multilevel. Methods now also names it as a generalised additive mixed model. "Hierarchical" is kept for nesting in the data. No change to the analysis.

## Unreleased: Discussion of correlation across horizons

`report/quarto/_discussion.qmd`

- Limitations: correlation across the horizons of a forecast now notes a longitudinal treatment as future work, and that multivariate scores would remove it. No change to the analysis.

## Unreleased: sensitivity fits on log(count + 1)

`output/sensitivity/`, `output/diagnostics/`, `report/quarto/supplement/_model.qmd`, `report/quarto/supplement/_sensitivity.qmd`, `submission/development-since-first-submission.md`

- Refitted on log(count + 1), to match the primary: error families, covariates at the target week, excluding data anomalies, excluding low counts, one effect per structure, structure as a random effect. The sensitivity sections are no longer stale.
- Semi-mechanistic models remain the only structure whose interval excludes 1 in every refit with structure as a fixed effect.

| Semi-mechanistic, adjusted | log(rate + 1), before | log(count + 1), now |
|---|---|---|
| Primary | 1.20 (1.03–1.39) | 1.23 (1.03–1.45) |
| Excluding anomalies | 1.20 (1.03–1.40) | 1.23 (1.04–1.46) |
| Excluding low counts | 1.19 (1.03–1.38) | 1.23 (1.04–1.46) |
| Covariates at the target week | 1.21 (1.03–1.41) | 1.25 (1.05–1.49) |
| One effect per structure | 1.19 (1.02–1.39) | 1.22 (1.03–1.44) |
| Structure as a random effect | 1.03 (0.96–1.09) | 1.00 (1.00–1.00) |

- Structure as a random effect: the variance between structures is now estimated close to zero, so every ratio is 1.00. Supplement text says so.
- Supplement, error family: the 1e-7 constant no longer "changes the fit very little" (residual skew 0.53 against 0.70). The text explains that zero scores offset the right skew of the rest.
- Co-author note: numbers, list of sensitivity analyses and Appendix B now cover the manuscript and supplement only. Five specifications marked as sensitivity analyses there were not refitted, and are corrected.
- Not refitted: natural-scale fits (unchanged by the switch) and the horizon specification notebook (`check-horizon-spec.qmd`), an exploratory note whose fits stay on log(rate + 1).

## Unreleased: score the log scale on counts

`R/process-score.R`, `R/analysis-model.R`, `R/sensitivity/run-refits.R`, `R/sensitivity/compare-log-scale.R`, `R/sensitivity/check-low-count.R`, `data/scores-raw-*.csv`, `output/log/`, `report/quarto/_abstract.qmd`, `report/quarto/_methods.qmd`, `report/quarto/_results.qmd`, `report/quarto/supplement/`, `slides/lab-meeting.qmd`, `submission/development-since-first-submission.md`, `README.md`, `CLAUDE.md`

- Log-scale scores are on log(count + 1), as in the first submission, in place of log(rate + 1) with rates per 100,000. The natural scale stays per 100,000. On the log fit the incidence covariate is log(count + 1) too; on the natural fit it stays per 100,000.
- Cause: the +1 is a count-scale convention (Bosse et al. 2023) and was carried over when scoring moved to rates. The rescaling was written in `aca4fa7` but errored, so it first took effect in `c0bd509` (27 July 2026). Per 100,000, +1 stands for population / 100,000 counts: about 830 in Germany and 5 in Malta. Observed rates were below 5 per 100,000 for 92% of death forecasts in the primary fit, where log(x + 1) is close to linear; on counts the share below 5 is 13%.
- Rescored and refitted: primary log fit, term spread, proportional change in between-model variance. Row set, natural-scale scores and the 576 zero scores are unchanged. Natural fits not refitted, as neither their scores nor covariates change.
- The sensitivity fits (`output/sensitivity/`, and the `family-*`, `covariate-target-date`, `exclude-*` rows of `fit-summary.csv`) are still on the old scale, so comparisons with the primary in those sections are stale until they are refitted in a separate change.

| | log(rate + 1), before | log(rate + 0.01), check | log(count + 1), now |
|---|---|---|---|
| Semi-mechanistic, adjusted | 1.20 (1.03–1.39) | 1.22 (1.02–1.45) | 1.23 (1.03–1.45) |
| Other four, adjusted | 0.93–0.98, all span 1 | 0.93–0.98, all span 1 | 0.92–0.98, all span 1 |
| Statistical, unadjusted to adjusted | 1.19 to 0.95 | 1.25 to 0.93 | 1.22 to 0.95 |
| Deaths vs cases, adjusted | 0.30 (0.26–0.35) | 0.79 (0.67–0.93) | 0.77 (0.65–0.91) |
| Median LWIS, cases and deaths | 0.27, 0.09 | 0.28, 0.25 | 0.28, 0.23 |
| Deaths, ratio at lower and upper quartile of incidence | 0.79, 1.31 | 1.12, 0.90 | 1.20, 0.91 |
| Within-team correlation | 0.74 (0.50–0.89) | 0.69 (0.33–0.91) | 0.64 (0.27–0.90) |

Share of the variance between individual models explained by their targets: 0.54 (0.41–0.64) before, 0.31 (0.14–0.44) now; then by structure: 0.10 (−0.22 to 0.34) before, 0.07 (−0.25 to 0.28) now (medians; `output/log/model-variance-pcv.rds`, now committed).

Full comparison in `output/sensitivity/log-offset/comparison.csv` (`compare-log-scale.R`).

- Text revised to the refit, with guards to match. Abstract: numbers, and country dropped from the features that mattered more than structure (its spread no longer clearly exceeds structure's). Results: incidence, growth, case and death targets, individual models against countries, deaths-only models, within-team correlation, and numbers for variant phase and pairwise ratios. Dropped: that statistical models' harder targets were partly due to their share of case forecasts (with equal shares their target difficulty is 1.12 against 1.14), and that models from one team "performed alike".
- Methods: scores on log weekly counts plus one; incidence covariate on the same scale; natural scale per 100,000. Supplement: population normalisation section rewritten around the three log scales, with its table computed from `comparison.csv`; reason for separate weekly effects; location of zero scores; residual checks described as they appear.
- `slides/lab-meeting.qmd`, `submission/development-since-first-submission.md`: score definition and current numbers.
- `fig-covariate-smooths` axis and caption say log(count + 1). The supplement's covariate balance table computes incidence per 100,000 from the counts.
- `run-refits.R` gains `term-spread`, `pcv` and `horizon-spec` steps, and `REFITS_ONLY` to run a subset.

## Unreleased: variation in expected LWIS by term

`R/analysis-model.R`, `R/term-spread-draws.R`, `R/model-variance-pcv.R`, `R/plot-model-results.R`, `report/quarto/_methods.qmd`, `report/quarto/_results.qmd`, `attic/variance-shares.qmd`, `.gitignore`

All values are on the log(rate + 1) per 100,000 scale and provisional: the switch to log(count + 1) refits and reruns them.

- `fig-model-variation` gains a panel A: the spread of each term of the adjusted model, each distinct value counted once (finite-population SD, Gelman 2005), median over 1000 draws of the coefficients with 50% and 95% intervals (`plot_term_spread()`; `plot_model_variation(spread_draws = )`). Forecast-target terms and individual model terms are shown separately, model rows in purple. Panel A sits beside the former panel A, now B (ratios before and after adjustment); the former B, now C (ranks), spans the bottom row. Model structure is not shown: its five contrasts are reported directly, and the SD of five noisy fixed-effect estimates overstates their spread.
- New `R/model-variance-pcv.R`: proportional change in the variance of the individual model effects (PCV, Merlo et al. 2006) across three fits, unadjusted, adjusted for the forecast target without structure, and the primary, with intervals from paired coefficient draws. Writes `output/log/model-variance-pcv.rds` (not committed; not yet read by the manuscript) and caches the two extra fits locally. `term_sd_specs()` and `term_sd_summarise()` skip structure terms in a fit without them; `term_spread_draws()` gains `keep_draws`.
- Results: the SDs for horizon, individual models and countries move from Epidemic context to Remaining between-model variation, as medians with 95% intervals; the comparison with model structure is dropped. Methods: one sentence on the intervals.
- `model_wis()` saves a stripped joint fit to `output/<scale>/fit.rds` (`strip_fit()`; model frame kept for discrete `predict()`), checked against the full fit. Local only (gitignored); the manuscript never reads it.
- New `R/term-spread-draws.R` writes `output/log/term-spread-draws.rds` (committed) from the saved fit, checking the point SDs against `term_sd_levels()`. `term_sd_levels()` is split into `term_sd_specs()` and `term_sd_summarise()`, shared with the draws; output unchanged.
- Shares of variance across forecasts and the variance partition coefficient (`variance_shares()`, `fig-variance-shares`) were tried and dropped; recorded in `attic/variance-shares.qmd`, code at commit 80932d2.
- Primary log model refitted; results unchanged apart from `k.check` p-values (random permutations).

## Unreleased: drop rank quartile counts

`R/plot-model-results.R`, `report/quarto/_results.qmd`, `report/quarto/supplement/_estimates.qmd`, `slides/lab-meeting.qmd`

- Removed `tbl-supp-ranks-quartile` and `tbl-supp-ranks-quartile-pairwise`, their captions, and `tabulate_rank_quartiles()`.
- Results: dropped the sentence on models changing quartile of the ranking. `rank_models()` no longer adds `quartile_*` columns, and `summarise_ranks()` no longer returns quartile counts.
- Removed the unused `plot_model_ranks()` and its slide in the lab-meeting deck, with the deck's quartile sentence.

## Unreleased: interactive between-model variation figure

`R/plot-model-results.R`, `report/quarto/supplement/_estimates.qmd`, `renv.lock`

- New `plot_model_variation_interactive()`: plotly version of `fig-model-variation`. Hovering over a model shows its anonymised label, structure, outcomes, ratios and ranks, and highlights it in both panels.
- Shown on the web supplement's estimates page only; skipped in the PDF supplement.
- Data preparation shared with `plot_model_variation()` through `model_variation_data()`, `top_group_scale()` and `rank_lines()`; the static figure is unchanged.
- `renv.lock` records plotly and its missing dependencies (lazyeval, crosstalk, promises, otel).

## Unreleased: pairwise relative skill in the model ranking

`R/plot-model-results.R`, `report/quarto/_results.qmd`, `report/quarto/supplement/_estimates.qmd`

- New `fig-model-variation` for Remaining between-model variation. (A) each model's ratio before against after adjustment, shaped by the outcomes it forecast. (B) rank slopegraph, unadjusted → pairwise relative skill on LWIS → adjusted, coloured by membership of the top 10 adjusted, top 10 pairwise, or both.
- `fig-model-structure` drops panel D (now `fig-model-variation` B) and keeps A-C.
- `rank_models()` adds `rank_pairwise` and `quartile_pairwise` from the new `model_relative_lwis()`, which `compare_relative_wis()` now also uses. `summarise_ranks()` and `tabulate_rank_quartiles()` take `from` and `to`, and `summarise_ranks()` returns `n_top_both`.
- Supplement: pairwise-against-adjusted quartile table; `tbl-supp-ranks` gains a pairwise rank column.
- Results: placeholder comment with inline values for a sentence on pairwise against adjusted ranks. No refit.
## Unreleased: Methods model notation

`report/quarto/_methods.qmd`

- Gelman & Hill indexing (`k[i]`, nested `s[k]`, `t[k]`) and one named random effect per grouping, each with its own variance, in place of the generic `u^g_{j_g(i)}`.
- States the sum-to-zero constraint on the structure-by-outcome effects within each outcome, and the pooled structure effect as the mean of its two outcome effects.
- Corrects the reading of the outcome coefficient: with separate incidence and growth smooths per outcome, it does not compare the outcomes at an equal incidence.
- Notation only; no refit.
## Unreleased: remove stale submission renders

`submission/drafts/`, `submission/pdf/`, `submission/development-since-first-submission.md`

- Removed out-of-date drafts and PDF/Word renders; the current manuscript and supplement are on the website.

## Unreleased: correlation across forecast horizons

`R/analysis-supplement.R`, `report/quarto/_results.qmd`, `report/quarto/_discussion.qmd`, `report/quarto/supplement/_model.qmd`

- Supplement: `tbl-supp-clustering` gains a trajectory row, one model's forecasts across horizons from one forecast origin.
- Results: share of residual variance between trajectories, against the share expected by chance.
- Discussion: regression can account for correlation across horizons but does not assess trajectories; multivariate scores could be the outcome in the same approach, given sampled trajectories over the same horizons.
- `residual_clustering()` and `clustering_groups` shared by the Results text and the table. No refit.

## Unreleased: results from crude score to adjusted effect

`R/plot-model-results.R`, `R/analysis-descriptive.R`, `report/quarto/_results.qmd`, `report/quarto/_methods.qmd`, `report/quarto/supplement/_estimates.qmd`, `report/quarto/supplement/_sensitivity.qmd`

- `tbl-structure` now has one row per structure from crude score, through pairwise relative skill and target difficulty, to the adjusted effect (`structure_progression()`, `print_table_progression()`). Target difficulty is the mean LWIS expected had an average model made the same forecasts, from the target terms of the saved GAMM fit (`target_difficulty()`). The crude ratio matches the GAMM's unadjusted effect within 0.01. The former unadjusted intervals are dropped from the main table, and stay in the supplement's natural-scale table.
- Results: new subsection, Comparison with current practice, on why the columns differ. The sentences on interval coverage and on agreement with relative WIS move there unchanged.
- Methods: definitions of pairwise relative skill, citing the Hub evaluations that report it, and of target difficulty.
- Methods: describes what the Hub baseline model predicts.
- Background and Discussion: log transformation reduces differences in scores due to target size, and adjustment handles the variation that remains.
- Results: four statements corrected after the team refit (spread of models and countries against structures, variant phases, judgement and agent-based ratios, semi-mechanistic models worse than average), with their checks restored.
- The `[companion]` placeholders are removed.
- Background and Discussion: relative skill does not support formal inference, and inference from Hub data is confounded by target choice, which we adjust for, and by how models were built, which needs better documentation of methods.
- Pairwise relative skill on LWIS now runs one comparison per outcome, on the forecasts in the GAMM with the baseline taking part (`relative_lwis()`), averaged over the outcomes each model forecast. It pooled both outcomes before. Kendall's tau with the adjusted effects is 0.78 (was 0.77), and with the unadjusted effects 0.23 (was 0.21).

## Unreleased: sensitivity refits with the team effect

`R/analysis-model.R`, `output/sensitivity/`, `output/diagnostics/`

- Every cited sensitivity analysis refitted with the team random effect and without the Hub baseline (`R/sensitivity/run-refits.R`). Semi-mechanistic models remain the only structure whose interval excludes 1 in every refit, except with structure as a random effect, where none does. The sensitivity text reads these fits, so its numbers update.
- `term_sd_levels()`: covariates measured in the target week vary by horizon, so their spread is computed per horizon too. The covariate-date refit stopped without this. The primary is unchanged.
- The natural-scale target-week fit, not cited, is not refitted.

## Unreleased: team random effect; Hub baseline out of the comparison

`R/analysis-model.R`, `R/process-data.R`, `R/utils-effects.R`, `R/plot-model-flow.R`, `R/plot-model-results.R`, `R/dag-check.R`, `R/sensitivity/check-covariates.R`, `report/quarto/`, `output/`

- `s(Team, bs = "re")` added to the primary: 47 models come from 36 teams, and five teams submitted 2 to 5 models each. The model had treated models from one team as independent. One effect per team, not per outcome. Team is the model-name prefix (`model_team()`), with MUNI and MUNI_DMS as one team and ITWW and itwm as two.
- Every individual model effect is now model + team, because the two can be told apart only within the five multi-model teams. Team effects are saved as `results$team` for checks and not shown.
- `within_team_correlation()`, saved as `results$checks$vcomp$team`: the correlation between the effects of two models from one team, with a 95% CI from the covariance of the smoothing parameters. Reported in Results, defined in the Supplement.
- `EuroCOVIDhub-baseline` excluded wherever the ensemble is (`is_hub_model()`): it is the Hub's reference, not a team's method. 48 models become 47, statistical models 13 become 12. Its scores stay in `data/scores-raw-*.csv` as the reference for relative skill.
- Results: statistical models no longer contribute the largest share of forecasts, so that sentence gives the three shares. Agreement of the language-model classification is computed (43 of 47).
- DAG: the forecast producer is labelled as the team. It stays latent and unadjusted: structure is constant within almost every team, so the random effect models clustering, not confounding.
- Primary refitted on both scales; the previous fits' rows in `fit-summary.csv` are kept as `primary-no-team`. Sensitivity refits are not rerun here.

## Unreleased: score components and calibration by model structure

`report/quarto/supplement/_data.qmd`, `report/quarto/_results.qmd`, `attic/explain-structure.R`, `attic/refit-team-re.R`

- Supplement: mean LWIS split into dispersion, over- and underprediction by structure and outcome, and 50% and 90% interval coverage by structure, outcome and horizon. Descriptive, not adjusted for targets.
- Results: agent-based models forecast only Spain and Poland; case intervals too narrow in every structure, most for mechanistic models; semi-mechanistic case LWIS mostly underprediction. Each claim checked by `stopifnot()`.
- Exploratory scripts (not rendered): indirect standardisation of structure scores (crude ratio = case mix x observed/expected), target overlap and difficulty, and a refit adding a team random effect.

## Unreleased: sensitivity refits limited to viable alternatives

`R/sensitivity/check-covariates.R`, `R/sensitivity/check-family.R`, `R/sensitivity/run-refits.R`, `report/quarto/_methods.qmd`, `report/quarto/_results.qmd`, `report/quarto/supplement/_sensitivity.qmd`, `report/quarto/supplement/_model.qmd`, `output/sensitivity/covariates/`, `output/diagnostics/fit-summary.csv`, `CLAUDE.md`

- Refits kept only where the alternative can be estimated from these data and keeps every term the primary needs: one effect per structure, and structure as a random effect. No longer refitted: single or multi-country (not estimable apart from the individual-model term), categorical trend (coarser coding of growth), no variant phase (a confounder), no model-by-outcome term (intervals too narrow), separate horizon curve per model (slope not estimable for one-horizon models). Their caches are removed.
- Supplement: `tbl-supp-covariate-choices` keeps all seven choices and adds a Refitted column giving the reason for each one not refitted; text and `tbl-supp-covariate-effects` cover the two refits. The separate-horizon paragraph is removed; `check-horizon-spec.qmd` still documents horizon terms.
- Methods and Results sensitivity sentences name the two refits and say why the others were not refitted. Supersedes the Results sentence listing the covariate choices refitted from earlier versions.
- Family check: the Tweedie arm without the constant duplicated the primary fit, so it is dropped and the offset comparison reads the `primary` row. The Tweedie arm with the constant stays as Gamma's like-for-like comparator.
- `R/sensitivity/check-trend-spec.qmd` moved to `attic/` (stale, not rendered).
- No refit: the remaining caches and fit-summary rows are unchanged.

## Unreleased: one thread, adjusting for target difficulty

`report/quarto/_abstract.qmd`, `_background.qmd`, `_methods.qmd`, `_discussion.qmd`, `report/quarto/supplement/_model.qmd`, `CLAUDE.md`, `submission/Revision_reviews-response.md`

- Abstract, Background and Discussion rewritten around one argument (draft in `submission/drafts/thread-alternative-b.md`): Hub data are an observational cohort in which teams choose targets of differing difficulty, so comparing methods needs adjustment for the target; current Hub data record too little about methods to learn about shared choices.
- Background in four paragraphs: Hubs as a source of data; target difficulty and case mix; current approaches (restriction, stratification, pairwise matching) and observational methods; model structure and the aim.
- Discussion: rank correlations left to Results; Hub design (eligibility thresholds, retrospective forecasts, full target sets, diversity) gathered before a pointer to a companion paper on design, cited as a `[companion]` placeholder.
- Methods: the aim names the targets each team chose; the reasoning for a fixed rather than random structure effect moves to the Supplement (model section), leaving one sentence.
- `CLAUDE.md` abstract copy resynced; response row for the matching comment updated to match the Background.

## Unreleased: Results follow the adjustment

`report/quarto/_results.qmd`

- "Epidemic context of forecast performance" now comes before "Effect of model structure", matching the title and abstract: who forecast what, what makes targets hard, then the structure effect. The chunk reading `results.rds` and the term-spread helpers move up with it.
- The two term-spread sentences open the epidemic context section, as the evidence that target features varied more than structure; countries now lead the comparison.
- Cut the two sentences defining the structure ratio, which Methods already defines.
- Figures renumber: covariate smooths are now Figure 3, model structure Figure 4.

## Unreleased: retitled

`_quarto.yml`, `index.qmd`, `README.md`, `report/supplement.qmd`, `report/quarto/supplement/_intro.qmd`

- Retitled "Adjusting for target difficulty in forecast evaluation: model structure in European COVID-19 forecasts" (manuscript, supplement, site, README). Names what the model adjusts for; selection, the reason adjustment is needed, is set out in the abstract.

## Unreleased: spread of each term, each value counted once

`R/analysis-model.R`, `R/plot-model-results.R`, `R/dag-check.R`, `report/quarto/supplement/_estimates.qmd`, `report/quarto/_results.qmd`, `report/quarto/_methods.qmd`, `report/references.bib`

- `term_sd_levels()`, saved as `results$checks$vcomp$term_sd_levels`: the SD of each term's contribution to log expected LWIS over the distinct values at which the term varies, each counted once (Gelman 2005 finite-population SD, extended to continuous terms), within outcome where the term varies by outcome. Structure and individual models also get one value each, averaged over their cells. Counting each forecast once had let models and targets with many forecasts dominate, and shrank the individual-model term towards the Hub baseline, which forecast every target.
- `term_spread()` reads it for the table and text; `structure_model_share()`: share of between-model variance explained by structure, each model once.
- Supplement: `tbl-supp-variation` now gives each term's distinct values, SD and ratio, with no share-of-variance column or unexplained row, and a sentence comparing individual models, country, forecast week and structure.
- Results: two sentences after "We found greater variation between individual models…": horizon varied most, and individual models about as much as countries and about twice as much as model structures (SDs inline, guarded by `stopifnot()`).
- Methods: a paragraph on the spread of each term, after the ratio paragraph.
- "Forecast unit" is now "forecast target" in the DAG and its Methods caption, matching the Results.
- Refit the primary specification on the log scale.

## Unreleased: co-author update on changes since medRxiv

`submission/development-since-first-submission.md`, `submission/pdf/development-since-first-submission.pdf`

- Rewritten for co-authors who last saw the medRxiv version: what we need from them, the current approach, findings then and now, a table of each change with its reason, items open before resubmission, reviewer comments with status re-checked against the current text, and specifications tried and dropped.
- Replaces the 25 August version, which predated the fixed structure effect, forecast week, model-by-outcome term, lagged covariates and continuous growth. No fit statistics reported.

## Unreleased: co-author comments (Kaitlyn Johnson)

`report/quarto/_abstract.qmd`, `_background.qmd`, `_methods.qmd`, `_results.qmd`, `_discussion.qmd`, `supplement/_sensitivity.qmd`, `report/references.bib`, `CLAUDE.md`, `README.md`

- Abstract: Kaitlyn's reword of the confounding sentence, "standardised format to public forecasting challenges", and "regression modelling approach". Copies in `CLAUDE.md` and `README.md` resynced.
- Background: teams choose their targets ("ensemble of opportunity"); structure is often the only consistently documented feature; current practice includes mean or relative scores and minimum-participation thresholds (new reference `johnson2026`); a case-mix analogy and an example of selective submission; the proposed model named as applying the observational methods listed.
- Methods: covariates chosen a priori, not by model selection; what "improve precision" means in the DAG caption; horizon smooth shared by both outcomes; pooled structure ratio averages cases and deaths equally.
- Results: why target week is not modelled; "earlier versions of this analysis" replaces "model versions" (also in the supplement covariate table caption).
- Discussion: forecaster's dilemma explained as loss of propriety, with the growth example spelled out; target-date covariates can still serve explanation; model-importance reference added (`kim2026`).
- Copyedits from tracked changes. Text only, no refit.
- Authors: Kaitlyn Johnson added (held back on 15 December until the PR queue merged). (`report/manuscript.qmd`). Funding goes in the PLOS submission form, not the manuscript (#239).

## Unreleased: ensemble time series and relative skill

`R/analysis-supplement.R`, `R/plot-model-results.R`, `report/quarto/supplement/_data.qmd`, `report/quarto/supplement/_estimates.qmd`, `report/quarto/_results.qmd`

- New supplement figures `fig-supp-ensemble-cases` and `fig-supp-ensemble-deaths` (Data): weekly incidence per 100,000 by country, with the Hub ensemble's one-week-ahead LWIS as a strip below and Hub anomaly flags. Helpers `prep_ensemble_curves()`, `plot_ensemble_curves()`. The ensemble stays out of the analysis.
- New supplement figure `fig-supp-relative-wis` (Estimates, model ranking): pairwise relative WIS scaled to the Hub baseline, on LWIS and on the natural scale per outcome, against each model's unadjusted and adjusted total effect. Helpers `relative_wis()`, `compare_relative_wis()`, `summarise_relative_wis()`, `plot_relative_wis()`.
- Results: one sentence after the ranking comparison giving Kendall's rank correlation (with Fisher z 95% CI, as for the main ranking) of relative WIS on LWIS with the adjusted and unadjusted effects. No refit.

## Unreleased: text under the final model; forecast date in the DAG's forecast unit

`report/quarto/_abstract.qmd`, `_methods.qmd`, `_results.qmd`, `_discussion.qmd`, `supplement/_model.qmd`, `supplement/_estimates.qmd`, `supplement/_sensitivity.qmd`, `R/dag-check.R`, `CLAUDE.md`, `README.md`

- Text updated to the fixed-effect structure model with forecast week (suggested changes reviewed by Kath and applied as written). Semi-mechanistic models are the only structure whose adjusted interval excludes 1, so the abstract, Results, Discussion and supplement no longer say that no structure differed from average. Growth is no longer named as the leading target feature; the BA.2 phase, not BA.1, is the worst variant phase; abstract and Discussion report Kendall's tau 0.23 for the rank correlation (was Spearman 0.42).
- Methods: forecast week by outcome added to the covariate rationale, equation and random-effect set; structure moved from the random effects to a fixed term in the equation; Kath's 15 December rationale for the fixed effect replaces the random-effect paragraph; the unadjusted structure effect and the random-effect sensitivity row are described; the k=20 comparison is dropped (it came from an earlier model).
- New numbers in Results and Discussion are inline from the saved fits, with `stopifnot` guards on each claim (semi-mechanistic the only structure excluding 1, pooled, for deaths, on the natural scale and in every covariate reversal; no structure excluding 1 as a random effect; BA.2 the worst phase).
- `_results.qmd`: the "<3%" and "≥ 0.99" figures exclude the `structure-random` row (`is_reversal`), which otherwise printed "<15%" and "≥ 0.94".
- Supplement: subsections on structure as a fixed effect and on forecast week (`_model.qmd`); k-index sentence from the current fit; a table of the spread in expected LWIS from each model term (`tbl-supp-variation`) and a figure of the forecast week effects (`fig-supp-forecast-week`) in `_estimates.qmd`; the random-effect structure row added to the covariate choices table, with a paragraph on its result (`_sensitivity.qmd`).
- DAG: forecast date is now part of the forecast unit (country, horizon, outcome, forecast date) rather than a separate node, so adjusting for the unit closes the timing path. Caption edited to match.
- Abstract copies in `CLAUDE.md` and `README.md` resynced.

## Unreleased: model fit by structure

`report/quarto/supplement/_model.qmd`

- New supplement figure `fig-supp-fit-obs-structure`: observed against fitted LWIS, by model structure and outcome, with model and forecast counts per structure. The existing fit checks split by outcome only. No refit.

## Unreleased: model structure figure redrawn

`R/plot-model-results.R`, `report/quarto/_results.qmd`, `report/quarto/_methods.qmd`, `report/quarto/supplement/_estimates.qmd`, `report/references.bib`, `slides/lab-meeting.qmd`

- `fig-model-structure` redrawn in three panels, stacked: (A) density of LWIS for each structure, height by the square root of its number of forecasts, with each model's mean LWIS (point, area by forecasts) and each structure's mean (diamond) on the baseline; (B) the adjusted structure effects with 95% CI, as in `tbl-structure`; (C) each model's own adjusted effect, a ratio to its structure, with point area as in A. B and C share the ratio axis. Replaces the boxplots, the unadjusted model panel and the dashed line at the geometric average of the structures.
- A shows the selection problem: a structure's mean weights its models by their number of forecasts, so the diamond sits on the largest models.
- `plot_model_structure()` now takes `results`. `model_total_effects()` is kept for the text.
- The figure moved from "Remaining between-model variation" to follow `tbl-structure` in "Effect of model structure", as it starts from raw performance. Cross-references now name panels B and C. Caption rewritten for the new panels; no other prose changed.
- Panel D added to `fig-model-structure`: each model's rank before and after adjustment as a slope chart, with models that moved two or more quartiles coloured by structure. The separate rank figure (old Fig 5) is gone; the rank sentences cite Fig 4D. The forest plot of adjusted ratios per model (old Fig 5A) moved to the Supplement as `fig-supp-model-effects`. `plot_model_variation()` removed; `plot_model_ranks()` kept for the lab-meeting slides.
- Ranks now compare like with like: the adjusted rank orders each model's own effect plus its structure's (`total` from `model_total_effects()`), so adjustment removes only target difficulty. `rank_models()` takes `results`. Kendall's tau 0.23 rather than 0.21 with own effect alone.
- Rankings compared by Kendall's tau, with a 95% CI from its Fisher z-transformation (Fieller, Hartley and Pearson 1957, added to the bibliography), in place of the Spearman correlation: tau has a direct reading as the share of pairs of models ordered the same way minus the share reversed. `summarise_ranks()` returns `kendall` and `kendall_ci`; `spearman` kept for the slides. Methods paragraph added and the Results sentence reports tau. The supplement's ranking sentence now says the adjusted rank includes the structure effect.
- Model points are colour only, filled circles with a white edge as in Fig 4, in `plot_models()` and `plot_model_ranks()`. `scale_structure_shape()` removed.

## Unreleased: sensitivity refits under the final model

`R/sensitivity/check-covariates.R`, `output/sensitivity/`, `output/diagnostics/`

- Full `run-refits.R` batch rerun after the fixed structure effect and the rename: both primaries, error families, covariates in the target week, anomalies, low count, and every covariate row including the new `structure-random`. Text unchanged; the structure ratios by specification are in the PR.
- Dropped the `horizon-sz` row (unpenalised sum-to-zero deviations from the shared horizon curve) and its cache. Each model's level is then an unpenalised term that can absorb any effect constant within the model, so the four structure main-effect columns carry no information beyond it (checked as rank on a subsample fit) and the pooled structure effect is set by the penalty on the model-by-outcome term, not the data: ratios 0.57 to 1.76 with intervals two to four times as wide. The separate-curve row still tests the horizon term, and identifies structure. `check-horizon-spec` keeps its `sz` arms: it is a reduced model without structure.
- `supplement/_sensitivity.qmd`: the `structure-random` row is now in the label map, so it appears in `tbl-supp-covariate-effects`. The largest-shift and lowest-correlation figures in the sentence on reversing a covariate choice now use only the rows that reverse one covariate choice (`is_reversal`), as the horizon row already did; the random-effect row changes the structure term itself. Sentence wording unchanged.
- Prose that described the row, edited at Kath's request: `_methods.qmd` line 147 (one alternative horizon term), `supplement/_sensitivity.qmd` line 148 (only the earlier term refitted), the unpenalised row of the choices table (removed), the two lines reporting its ratios (replaced by one sentence on why it was not used) and the `tbl-supp-covariate-effects` caption note.

## Unreleased: `Method` renamed to `Structure`

`R/process-data.R`, `R/analysis-model.R`, `R/utils-effects.R`, `R/analysis-descriptive.R`, `R/analysis-supplement.R`, `R/plot-model-results.R`, `R/sensitivity/`, `report/quarto/_results.qmd`, `report/quarto/supplement/`, `slides/lab-meeting.qmd`, `R/README.md`, `CLAUDE.md`

- The model-structure column, formula terms and labels now say `Structure`, as the manuscript does: `Structure * Epi_target`, `wis ~ Structure`, `s(Structure, Epi_target, bs = "re")` in the `structure-random` row, and `group_var` values `"Structure"`, `"Structure_by_target"` and `"Structure by outcome"`.
- Functions: `structure_target_cells()`, `structure_target_effects()`, `structure_pooled_effects()`, `structure_unadjusted_effects()` and the `_re` versions; `results$structure_by_target`, `print_table_structure_target()`, `plot_structure_target()`; `plot_config$structure_levels` and `$structure_colours`.
- Names only, no change to any estimate. Stored outputs and the sensitivity caches carry the old labels and formula text, so the primary and sensitivity fits are rerun with the new names.
- Left as they were: the inline code in `supplement/_model.qmd` line 26, and the local names `n_by_method` and `p_by_method` in `_results.qmd`, because both sit inside prose lines. Chunk labels such as `tbl-supp-method-target-raw` are unchanged, as prose cites them.

## Unreleased: model structure as a fixed effect

`R/analysis-model.R`, `R/utils-effects.R`, `R/sensitivity/check-covariates.R`, `report/references.bib`

- The joint model fits structure as `Method * Epi_target`, fixed effects, in place of `s(Method, Epi_target, bs = "re") + Epi_target`. The five structures were defined before models were allocated to them, so partial pooling towards a common distribution is not the design; and with five levels the between-structure variance was poorly identified and estimated at or near zero, so intervals conditional on it were too narrow.
- Sum-to-zero contrasts, set in `fit_wis()` (`bam()` reads them from `options()`): each structure is a contrast to the unweighted average of the five, and the outcome coefficient is the overall difference between deaths and cases. The pooled effect of a structure is the equal average of its two outcome effects. Intervals come from `vcov()`.
- `method_target_cells()`, `method_target_effects()` and `method_pooled_effects()` rewritten for fixed coefficients, built from the design matrix so they do not depend on the coding. Output shape unchanged (`group_var` "Method" and "Method_by_target"), so plots and tables read the same columns. The random-effect versions stay as `method_target_cells_re()` and `method_pooled_effects_re()` for the sensitivity row.
- The unadjusted Deaths-vs-Cases contrast in `model_wis()` is built from the design matrix too, as `Epi_targetDeaths` no longer exists under sum-to-zero coding. The unadjusted structure effect is now the univariate fixed effect `wis ~ Method`, sum-to-zero coded and read by `method_unadjusted_effects()`, so the unadjusted and adjusted columns of the structure table share one reference (the unweighted average of the five structures) and neither is partially pooled. Its intervals treat forecasts as independent, as before. The other univariate terms (location, variant phase, model) stay random effects.
- `check-covariates.R`: new row `structure-random` (the previous primary); `no-outcome-interaction` is now a fixed `Method + Epi_target`. Not refitted; the sensitivity fits wait for the text pass.
- Six references added for the Methods justification: Gelman & Hill 2006 (print date in the DOI record; the title page says 2007), Gelman, Hill & Yajima 2012, Gelman 2006, Veroniki et al. 2016, Oberpriller et al. 2022, McNeish & Stapleton 2016.
- Primary log and natural fits refitted as `spec_label = "primary"`. Against the forecast-week fit, on the log scale: semi-mechanistic 1.24 (1.08-1.42), the only structure whose interval excludes 1 (was 1.05, 0.97-1.14); the other four 0.89-1.03, all spanning 1, with wider intervals (agent-based 0.89, 0.71-1.11). On the natural scale semi-mechanistic is 1.36 (1.15-1.61). Individual model effects correlate 0.96 with the forecast-week fit; the rank correlation between unadjusted and adjusted is 0.30. The unadjusted structure ratios keep their values (log scale 0.74 to 1.22) but their intervals narrow, as forecasts are treated as independent (judgement 0.74, 0.71-0.78; was 0.61-0.90 as a random effect). Text unchanged; sentences the results contradict are listed in the PR.

## Unreleased: forecast week in the model

`R/analysis-model.R`

- The joint model adjusts for forecast week: `s(ForecastWeek, Epi_target, bs = "re")`, one effect per week and outcome, shared across countries (208 effects). Producers chose when to forecast and structures forecast at different times (DAG, #231; covariate balance, #230); this closes the path through the forecast date that adjusting for country, horizon and outcome leaves open.
- A random effect rather than a smooth over time: weeks are treated as unrelated, so there is no basis size to choose. Separate by outcome because leftover weekly variation in cases and deaths barely correlates. Variant phase stays.
- `model_data()` adds `ForecastWeek` (factor of the forecast date). The weekly effects are saved as `results$forecast_week` and kept out of `results$effects`.

## Unreleased: forecast date in the DAG

`R/dag-check.R`, `report/quarto/_methods.qmd`

- The DAG adds forecast date: producer -> forecast date -> epidemic dynamics. Participation over time differed by structure (covariate balance table, #230), so this path is open, and adjusting for the forecast unit no longer d-separates target characteristics from structure.
- Target characteristics are relabelled from "Adjusted for precision" to "Adjusted as proxy": proxies for target difficulty on the timing path, reducing bias as well as improving precision. Caption and script comments updated.
- Basis for adjusting for forecast week directly. No refit.

## Unreleased: covariate balance by model structure; saved variance components

`report/quarto/supplement/_covariates.qmd`, `R/analysis-model.R`, `report/quarto/_methods.qmd`, `report/quarto/_results.qmd`

- New supplement table `tbl-supp-covariate-balance`: incidence, growth and variant phase of the forecasts each model structure made, in the model's covariate week, from the fitted data. Incidence and growth are also shown centred within country, to separate when a structure forecast from where.
- Checks the DAG's assumption that target characteristics are independent of structure given the forecast unit, which decides whether they are precision covariates or proxies for target difficulty. No refit.
- Methods says covariates were compared by structure; Results reports the variant phase imbalance with inline values (`results-covariate-balance` chunk, which stops the render if within-country incidence and growth stop being similar across the three largest structures).
- `model_wis()` saves variance components in `results$checks$vcomp` (`variance_components()`): `gam.vcomp()` standard deviations, the within-outcome variance of each term's contribution, and the Tweedie variance on the log scale, for a latent-scale intraclass correlation table without refitting. Saved outputs gain it at the next refit.

## Unreleased: incidence per 100,000

`R/analysis-model.R`, `R/sensitivity/check-low-count.R`, `report/quarto/_methods.qmd`, `report/quarto/_results.qmd`, `report/quarto/supplement/_sensitivity.qmd`

- The incidence covariate is now incidence per 100,000 population, log(x + 1), the same units and transform as the scores. It was the raw weekly count, so its level mixed epidemic intensity with country size. Scaled in `model_data()`; `process_data()` still returns counts, which the descriptive figures convert themselves.
- Growth stays on counts: population cancels in the ratio, apart from the +1 offset.
- `model_data()` keeps the raw count as `Count`; the low-count sensitivity filter and its Supplement share now use it.
- Primary log fit refitted as `spec_label = "incidence-per-100k"`. Sensitivity caches are keyed on formula and n, both unchanged, so they must be cleared before rerunning `run-refits.R`.

## Unreleased: one order for model structures

`R/process-data.R`, `R/plot-model-results.R`, `R/analysis-descriptive.R`, `R/sensitivity/check-covariate-date.R`, `report/quarto/supplement/`

- Every table and figure in the manuscript and supplement lists model structures as statistical, semi-mechanistic, mechanistic, agent-based, judgement. `structure_levels` in `R/process-data.R` sets the order; previously it varied between data order, alphabetical order and two hard-coded orders.
- No estimates change and nothing was refitted. The covariate timing figure was redrawn from saved fits. Category colours in the supplement's classification figure moved with the order.

## Unreleased: individual models by structure, before and after adjustment

`R/plot-model-results.R`, `report/quarto/_results.qmd`

- New main-text figure `fig-model-structure`, before the model variation figure, in three panels: LWIS of all forecasts by model structure, then each model's performance ratio unadjusted and adjusted. Box height shows the number of forecasts or models. `model_total_effects()` and `plot_model_structure()` build it from the saved results; no refit.
- The adjusted ratio adds the effect of the model's structure to the model's own effect. The model variation figure shows the model's own effect alone; ranking on the combined effect would change the rank correlation from 0.42 to 0.41.
- Results text describes the spread of models within each structure, and how the selection of targets widened it before adjustment. The render stops if the statements about deaths-only models, or about structures having models both better and worse than average, no longer hold.

## Unreleased: render workflow

`.github/workflows/render-report.yaml`

- TinyTeX install now passes `GH_TOKEN`, so the release lookup no longer fails with a 403 when the runner's anonymous GitHub API limit is used up.
- The site and supplement PDF now also render on pull requests to `main`, without publishing. Concurrency is per branch, so a pull request cannot cancel a deploy.
- Updated the `checkout`, `upload-pages-artifact` and `deploy-pages` actions.

## Unreleased: Figure 3 caption

`report/quarto/_results.qmd`

- Figure 3 caption: the plotted range is the central 98% of each covariate's values across forecasts, not of observed values, which read as observed scores.

## Unreleased: tidy attic

`attic/`, `.gitignore`, `CLAUDE.md`

- Removed six attic files whose current versions live in eval-by-design `sources/`: `model-building.qmd`, `ranking-literature-scoping.qmd`, `ranking-literature.bib`, `workflows_10 Simple rules for forecast evaluation.md` (identical there), and `evaluation-design-sketch.qmd`, `workflows_evaluation-vignette-plan.md` (newer there).
- Untracked the rendered `attic/regime-standardised-scores.html` and its `_files/` libraries; rendered attic output is now ignored.
- Dropped the stale CLAUDE.md task about the deleted `supplementary-descriptive` branch.

## Unreleased: combined manuscript and supplement render

`submission/pdf/manuscript-full.pdf`, `submission/pdf/manuscript-full.docx`

- Manuscript and supplement rendered together as one PDF and one Word document, from `main` at 9361a0f. Word converted from the HTML render, since the supplement's kableExtra tables stop a direct docx render.

## Unreleased: co-author review edits (#218)

`report/quarto/_background.qmd`, `report/quarto/_methods.qmd`, `report/quarto/_results.qmd`

- Background: the evidence that target difficulty varies now comes before the paragraph on few teams and case mix, which opens "Comparing between model structures is further complicated…". Hub comparisons described as pairwise on shared targets, a form of matching; indirect standardisation analogy and its citation dropped.
- Methods: forecast target defined (country, outcome, forecast week, horizon); evaluation data stated as the data the Hub specified; "differ" to "differed".
- Results: deaths "performed better than case forecasts (lower LWIS…)" in place of "scored lower".

## Unreleased: model-by-outcome term (#218)

`R/analysis-model.R`, `R/utils-effects.R`, `R/sensitivity/check-covariates.R`, `report/quarto/supplement/_sensitivity.qmd`

- Primary model gains `s(Model, Epi_target, bs = "re")`, so each model's own difference between cases and deaths is no longer credited to its structure's cell of `s(Method, Epi_target)`. Models are nested within structure-by-outcome cells, as forecasts are clustered within models.
- Individual model effects (Figure 4, rank comparison, horizon-1 effects) now add each model's outcome cells, averaged over the outcomes it forecast, to its horizon deviation, as one linear contrast.
- New covariate sensitivity `no-model-outcome` refits without the term (the previous primary).
- Primary and all sensitivity fits rerun. Pooled structure ratios now 0.98 to 1.04 (were 0.93 to 1.12), every per-outcome cell spans 1, rank correlation 0.42 (was 0.39); on the natural scale the semi-mechanistic interval now spans 1.
- Abstract, Methods (random-effect set, model-by-outcome term, sensitivity list), Results (Table 2 caption, per-outcome sentence, Figure 4 caption, natural-scale sentence), Discussion and Supplement (model, estimates, sensitivity) updated to match.
- Methods notation: random-effect set labelled Structure, Model, Variant phase, Country to match the text; index functions $o(i)$, $k(i)$, $j_g(i)$ defined before the linear predictor. Per-outcome structure sentence in Results computed inline.

## Unreleased: Discussion revised; Becker 2026 and Hernán & Robins cited

`report/quarto/_discussion.qmd`, `report/quarto/_background.qmd`, `report/quarto/_methods.qmd`, `report/references.bib`

- Discussion: closing paragraphs reordered (model development, then Hub design, then conclusion) and repetition cut. New points: covariates known at the forecast date can set expectations of accuracy; rankings moved after adjustment, challenging leaderboards; most variation among models lay between individual models, with structure a coarse label; inverse probability weighting named for selection. Conclusion rewritten to sum up the finding, the observational framing and its implication.
- Becker et al. (2026) added to the bibliography and cited in Background on ensemble performance.
- Hernán & Robins (2020) cited in Background and Methods (causal diagram) rather than first in the conclusion.

## Unreleased: log link and propriety (#171)

`report/quarto/_methods.qmd`, `report/quarto/_background.qmd`, `report/references.bib`

- Methods state that the log link models the expected LWIS rather than transforming individual scores, so propriety is kept.
- Gneiting & Raftery (2007) added to the bibliography and cited for proper scoring (Background, Methods).

## Unreleased: horizon wording (#180)

`R/plot-model-flow.R`, `output/flowchart.png`, `R/sensitivity/check-horizon-spec.qmd`

- Flowchart step relabelled "Horizons up to 4 weeks" (was "Provided 1:4 week predictions", which read as if all four horizons were required). Counts unchanged.
- Horizon-spec notebook calls the by-model term the earlier primary specification, not the current one.

## Unreleased: trend-spec notebook dropped from the site

`_quarto.yml`

- `R/sensitivity/check-trend-spec.qmd` no longer renders with the site or appears in the navbar. Built for the target-date model, it stops on its check that step 0 matches the primary formula, which failed the Pages build. The Supplement's covariate timing section covers the same comparison on the current specification.

## Unreleased: Table 1 by outcome; participation map to Supplement

`report/quarto/_results.qmd`, `report/quarto/supplement/_data.qmd`, `report/quarto/supplement/_sensitivity.qmd`, `R/analysis-supplement.R`, `report/quarto/_discussion.qmd`

- Table 1 is now the Supplement's participation table (`print_table1()`): models per outcome and in total, and median participation, by model structure. Headers read "All models" and "Model structure".
- The country-by-week participation map moved from the main text to the Supplement (`fig-supp-participation`).
- The Supplement's natural-scale section now reports structure effects on that scale (`tbl-supp-natural-scale`, as Table 2), replacing the participation table.
- Figure 3 (incidence and growth smooths) is greyscale; the facets already separate outcomes. Agent-based (`#41ab5d`) and mechanistic (`#41b6c4`) structure colours darkened so they show in every structure-coloured plot.
- Results: dropped the unadjusted-ratio sentence and the Delta phase clause; Table 1 and Figure 2 captions reworded; Figure 4 caption no longer defines LWIS.
- Discussion condensed: repeated points cut.
- Retitled "Accounting for selection effects when learning from multi-model forecast evaluation" (manuscript, supplement, site).
- Fixed a nested comment in the Discussion notes that leaked "-->" into the rendered text, and a "≥" that dropped from the PDF font.

## Unreleased: DAG neutral fills swapped

`R/dag-check.R`

- Observed nodes are now off-white and latent nodes white (still dashed), in the figure and its key.

## Unreleased: Supplement slimmed

`report/quarto/supplement/_data.qmd`, `_model.qmd`, `_estimates.qmd`, `_sensitivity.qmd`

- Prose cut by about 18% (3,300 to 2,700 words) by removing repetition of the main-text Methods and Discussion and within the Supplement: the selection and confounding argument in Covariate selection now keeps only what the main text does not say (adjustment list, single or multi-country, the submission assumption, effect modification); the Gamma versus Tweedie and exact-zero explanation is given once, under Model fitting; duplicated pointers and figure-restating sentences removed.
- Estimates no longer says the main text reports structure effects by outcome (it reports the pooled effect only).
- Growth window and Covariate timing sections written, with numbers computed inline from the observed data and the saved target-week fit. Covariate timing now reports agreement for continuous growth (the earlier notes described the categorical trend).

## Unreleased: manuscript revised for the author's voice

`report/quarto/_abstract.qmd`, `_background.qmd`, `_methods.qmd`, `_results.qmd`, `_discussion.qmd`, `supplement/_data.qmd`, `CLAUDE.md`, `submission/voice-profile.md`

- Voice profile built from the author's PhD commentary and Sherratt et al. 2023 (`submission/voice-profile.md`): lexicon, sentence patterns, phrase bank and a watchlist.
- Terms made consistent: "Hub" capitalised; "teams" or "modelling teams" for the people who choose targets, "models" for the units scored; "identify" or "interpret" in place of "learn".
- Discussion rewritten in that voice, adopting short phrases from the author's earlier work; long semicolon sentences split; closing line made understated.
- Abstract aligned with the revised Discussion: association rather than cause for target features, the call for designed Hubs before the observational-study conclusion. CLAUDE.md copy resynced.
- Grammar fixes: Methods confounding sentence, "Alternatively", contractions removed.

## Unreleased: Discussion restructured and references updated

`report/quarto/_discussion.qmd`, `_background.qmd`, `_methods.qmd`, `report/references.bib`

- Discussion rewritten in five parts (summary; comparison with other studies; strengths and limitations; implications and further work; conclusion) and cut; overlap with Results removed.
- Comparison section draws on recent hub evaluations: relative skill and its dependence on overlap and baseline, regression adjustment in earlier challenges, shared errors across model structures, and the choice between covariates known before the forecast date and at the target date.
- Points from GitHub issue review added: scoped opening claim, methodological diversity, adjustment inside versus after scoring, other uses of the framework, consistent use of "structure", comparison of unadjusted results with earlier studies, data revisions, and iterative development of the specification.
- Citation fixes: relative skill now cites `cramer2022` and `bosse2022` (not `bracher2021`); `carlson2018` and `holcomb2023` no longer cited for accuracy comparisons or data revisions; Background names regression-adjusted precedents (`mcgowan2019`, `johansson2019`); Methods cites `mcgowan2019` for Gamma regression of scores.
- New references: `hines2026`, `mathis2024`, `bay2026`, `gozzi2026`, `fiandrino2026`, `qin2026`, `dudley2025`, `brockhaus2023`. Supporting evidence in `submission/discussion-literature-review.md`.

## Unreleased: author edits from the Word draft applied

`report/quarto/_background.qmd`, `_methods.qmd`, `_results.qmd`, `_discussion.qmd`, `supplement/_data.qmd`, `supplement/_estimates.qmd`, `report/references.bib`, `R/plot-model-results.R`, `R/analysis-descriptive.R`

- Background, Methods and Discussion text revised as edited; Discussion cites the data-revision leakage preprint (`bracher2026leakage`).
- Results: classification paragraph moved to the opening; stratum-sparsity paragraph, crude-performance paragraph and figure (LWIS by incidence), ensemble comparison, and the structure-by-outcome paragraphs and figure removed.
- Participation tile plot (models per country and week, by structure) moved from the Supplement into Results; the adjusted incidence smooth joins the growth smooth as a two-panel figure.
- Model checks and sensitivity paragraphs shortened; sensitivity summary for covariate choices given as one bracketed range.
- Table 2 drops the Variable column; Group relabelled Model structure.
- One structure colour scale and shape set (`scale_structure()`, `scale_structure_shape()`) across the participation swimlane and both panels of the individual-model figure; month-year date labels.

## Unreleased: DAG redrawn as two processes meeting at the score

`R/dag-check.R`, `report/quarto/_methods.qmd`

- Forecasting (forecast producer, model structure, forecasting process, forecast) and the epidemic (epidemic dynamics, observation process, target data) are drawn as separate processes that meet only at forecast performance.
- Selection runs Forecast producer → Forecast unit (country, horizon, outcome) → Epidemic dynamics, closed by adjusting for the forecast unit. Submitted, Participation period and Reporting are removed.
- Target characteristics (incidence, growth, variant phase) are children of the epidemic and observation processes, and are marked as adjusted for precision: given the forecast unit they are d-separated from structure.
- Forecasting process stands for the individual-model term; Producer → Forecasting process → Forecast stays open, so there is still no valid adjustment set.
- Rounded boxes, one width, mirrored layout, roles by fill and latent nodes dashed; caption rewritten to match. Methods text and the Supplement's selection paragraph still describe the previous graph.

## Unreleased: Word render of the manuscript fixed

`report/quarto/_background.qmd`, `report/quarto/_methods.qmd`, `report/quarto/_discussion.qmd`, `report/references.bib`, `R/analysis-descriptive.R`, `.gitignore`

`quarto render index.qmd --to docx`, copied to `report/manuscript.docx` (ignored by git).

- Closed the unterminated notes comment at the end of the Discussion, which printed the notes into the manuscript.
- Added the missing `hyndman2020` and `tebaldi2007` references; fixed a broken citation bracket and two missing spaces in the Background, and a typo in Methods.
- Methods subsections moved one heading level down, under Methods.
- DAG figure given its own size, so boxes no longer overlap or clip; the linear predictor equation is set over three lines to fit the page.
- Proper nouns protected in reference titles and in "van Leeuwen".
- Structure tables report ratios to two decimal places, through `format_ratio()`.

## Unreleased: DAG redrawn to separate target choice from target difficulty

`R/dag-check.R`

- Score has two parents only: the forecast and the observed target data.
- Choice: Team → Submitted ← Chosen targets (outcome, country, horizon), Participation period. Only target identity points into Submitted. Previously "Target features", which included incidence and growth, pointed into it, implying that teams chose targets by difficulty.
- Difficulty: chosen targets and period → latent Epidemic and Reporting → observed target data. Reporting also → Forecast, for revisions to the data forecasters saw. Incidence, growth and variant phase are drawn as measured proxies of the epidemic.
- Open paths, given the adjustment set: team skill (Team → Forecast), and the participation period, which reaches the score through the epidemic (proxies only) and through reporting (not adjusted).
- Edges stop at each label's edge, computed from per-node box sizes.

## Unreleased: Covariate choices from earlier model versions refitted

`R/sensitivity/check-covariates.R`, `R/sensitivity/run-refits.R`, `report/quarto/_methods.qmd`, `report/quarto/_results.qmd`, `report/quarto/supplement/_sensitivity.qmd`, `CLAUDE.md`

The primary model is refitted on the log scale with each covariate choice that differed between model versions reversed in turn: adding single or multi-country, a categorical trend (`s(Trend, bs = "re")`) in place of growth by outcome, removing variant phase, and one effect per model structure in place of structure by outcome. Only the joint model is fitted; each fit is cached under `output/sensitivity/covariates/`. Methods names the choices and the refits; Results adds a clause; the Supplement's covariate-selection table, which mixed changes across versions that also differed in data, covariate week and family, is replaced by a table of the choices and the assumption behind each, and a table of structure ratios and individual-model correlations from the refits. Methods no longer says covariate inclusion was varied without a refit to cite.

The same refits cover the horizon term: the earlier `s(Horizon, by = Model, bs = "sz")`, which `mgcv` fits as separate thin-plate curves per model because it ignores `bs = "sz"` with `by =`, and genuine sum-to-zero deviations, `s(Model, Horizon, bs = "sz")`, in place of the penalised `fs` deviations. Individual model effects in these refits are every term involving the model, averaged over its forecast horizons (`model_specific_effects()`, identical to `model_horizon_effects()` under `fs`). The Supplement subsection is renamed Covariate and horizon choices; Methods replaces "alternative horizon specifications", which pointed at reduced-model fits from an older specification, with these two refits. Separate curves moved no structure ratio by more than 2%; individual model effects correlated at 0.99 among the 40 models forecasting all four horizons but moved for the 8 forecasting fewer, as the notebook predicts. Unpenalised deviations leave structure unidentified (every ratio 1.00, identical intervals), because each model's unpenalised level absorbs it; the Supplement reports this as a reason for penalising the deviations, and Results reports only the separate-curve refit.

## Unreleased: Pooled structure effect described as an average

`report/quarto/_methods.qmd`, `report/quarto/supplement/_model.qmd`, `report/quarto/supplement/_estimates.qmd`

- The pooled effect of each structure is now called the average of its two outcome effects, not a contrast (a contrast's weights sum to zero; these sum to one).
- Methods: dropped the repeated statement that the outcome effect is unpenalised, and moved the remaining one next to the crossing rationale. Ratios are described as exponentiated effects, not random effects, since the pooled and outcome ratios are not single random effects.

## Unreleased: Results claims and captions checked against outputs

`report/quarto/_results.qmd`

Each Results claim was checked against `output/log/results.rds`, the sensitivity outputs and the scored data. Corrections:

- Ensemble comparison now uses the targets each model forecast: 6 of 43 models beat the ensemble for cases and 5 of 39 for deaths, not 14 and 17 (the old comparison set each model's own targets against all ensemble targets).
- Delta's adjusted interval spans 1 (0.92, 0.83-1.02), so only Alpha is reported as better than average.
- Adjustment moved human judgement models furthest, then statistical models; agent-based came third.
- "Most of the difference between individual models remained unexplained" replaced by the adjusted range (0.59 to 1.61) and the 27 of 48 models whose intervals exclude 1.
- Case scores, not death scores, were U-shaped against observed incidence; death scores rose and levelled off.
- Dropped unsupported claims: Omicron BA.1 as the period of steepest change (median absolute growth was similar across phases), no rise in participation in later waves (cases rose from 20 to 25 models in early 2022), pauses at regular intervals (now 28 of 48 models paused, 81% of gaps one week), and covariate inclusion as a sensitivity analysis.
- Growth result written from the sentence plan, with quartile ratios inline and a note that intervals are too narrow given clustered residuals.
- Structure shift, pooled agent-based ratio, baseline share of statistical forecasts, semi-mechanistic disagreement and the target-versus-structure ranges are computed inline.

Captions: Table 2 now names the unadjusted model, states that the adjusted ratio averages cases and deaths, adds outcome to the adjustment set, describes the per-model horizon curve and the covariate week, and fixes a duplicated word. The structure-by-outcome figure headline no longer claims no difference (agent-based deaths 0.79, 0.65-0.95) and names colour as outcome. The incidence figure describes its two percentile bands and the omitted sparse bands. Table 1 notes the 50% ceiling for single-outcome models. The growth and model-variation figures point to Table 2 for the adjustment set.

## Unreleased: Background follows its sentence plan

`report/quarto/_background.qmd`

Sentences reordered, wording unchanged. Each `Point` comment now heads the paragraphs it covers. "There is little clear evidence..." moved after the introduction of model structure, opening the paragraph on previous evidence.

## Unreleased: Link and error family justified separately; model checks in Results (#191, #194)

`report/quarto/_methods.qmd`, `report/quarto/_results.qmd`, `report/quarto/supplement/_model.qmd`

The Supplement no longer shows the density of LWIS across all forecasts (`fig-supp-fitting-density`). That density mixes forecasts with different expected scores, so it cannot justify the error family. Methods now attributes much of the skew across forecasts to differences in expected score, modelled through the log link, and justifies the Tweedie by non-negative scores, exact zeros and a spread growing with the expected score. A new Results subsection, Model checks, reports from the quantile residuals: heavier tails than normal, dispersion varying between models and countries under one shared Tweedie dispersion, residuals clustered within target weeks and forecast origins, and more zero scores than the fit expects. Numbers are computed inline from `output/log/fit_obs.rds`, except the clustering share, written as one-third (34% and 33% in `tbl-supp-clustering`).

## Unreleased: process_data() defaults to the covariate week; issue numbers removed

`R/process-data.R`, `R/analysis-model.R`, `R/sensitivity/`, `report/quarto/`, `slides/lab-meeting.qmd`, `CLAUDE.md`

`process_data()` now defaults to `covariate_date = "forecast"` (the week ending 8 days before the forecast date), matching the model. Calls that relied on the old target-week default now pass `covariate_date = "target"`, so descriptive tables and figures are unchanged. GitHub issue and PR numbers are removed from code comments, sentence plans and `CLAUDE.md`; `NEWS.md`, `submission/` and `attic/` keep them.

## Unreleased: Case-mix DAG and text review

`R/dag-check.R`, `report/quarto/`, `report/references.bib`, `_quarto.yml`

The causal diagram is reduced to five nodes: team characteristics (unmeasured), model structure, forecasts submitted (conditioned on: joined the Hub, then chose targets), target features (adjusted for), and the score. Teams are not assumed to choose targets for their difficulty; the targets they chose differ in it, so restricting to submitted forecasts links structure to difficulty, as case mix does in hospital comparisons. Adjusting for target features closes that path; team characteristics leave no valid adjustment set, so the text reports a partial association. The figure is drawn with `ggplot2` from `dagitty` coordinates, and single or multi-country and modeller strategy are no longer nodes. Background, Methods, Discussion and the Supplement's covariate selection now use the case-mix framing and separate participation from target choice; the Discussion adds selection on expected difficulty (confounding by indication) as an alternative it cannot rule out. Methods and Results now name the model checks and the anomaly, low-count and covariate-timing sensitivity analyses. A copy-edit pass across the main text and Supplement tightens wording without changing results.

The conclusion keeps "adjust for selection"; case mix stays an analogy to hospital comparisons, not the paper's term. The Results counts of single- and multi-country models are now computed inline: a model is single-country if it forecast one country on every forecast date (GoeWroc-BaseBayes forecast Poland and Germany on different dates), and 6 multi-country models, not 2, kept the same number of countries throughout. The Supplement's population-normalisation section explains why per-100,000 scaling changes death LWIS (most country-weeks below 1 death per 100,000, where log(x + 1) is near linear) and drops the claim of near-zero impact. AIC and deviance explained are removed from the Supplement.

## Unreleased: Sensitivity code on the primary specification

`R/analysis-model.R`, `R/utils-data.R`, `R/sensitivity/`, `data/anomalies.csv`, `attic/`, `CLAUDE.md`, `R/README.md`

`model_data()` prepares the joint model's data for `model_wis()` and the sensitivity checks alike. The family checks had called `process_data()` with its default target-week covariates, so they had not refitted the primary specification. `model_wis()` gains `data_filter`, used by `check-anomalies.R` to refit without forecasts of Hub-flagged target weeks or made the week after one, the Hub's own evaluation rule (`download_anomalies()` writes the flags). `run-refits.R` runs the primary on both scales and every cited sensitivity fit as one resumable batch. `check-low-count.R` refits without forecasts whose covariate week had fewer than 10 counts, the regime holding almost all zero scores, to check that the Tweedie's misfit there does not drive the structure effects. The Gaussian family arm is dropped as misspecified, its structure-by-outcome check moves to `attic/`, and the link-function check is removed. The primary and every cited sensitivity fit are refitted on this specification; the blinded classification review (#209) left model structures unchanged, so no further refit is planned.

## Unreleased: Model checks for the primary fit (#194)

`R/analysis-model.R`, `R/sensitivity/check-autocorrelation.R`, `output/`, `report/quarto/supplement/_model.qmd`, `report/quarto/_discussion.qmd`

`model_wis()` now saves randomised quantile residuals (Dunn & Smyth 1996), the predicted probability of a zero score, the linear predictor, deviance residuals, and the keys to group forecasts by target week or origin in `fit_obs.rds`. `results$checks` becomes a list with the basis check (`k`) and pairwise concurvity (`concurvity`). `fit-summary.csv` gains `rq_skew` and `rq_kurtosis`. The residuals use `ptweedie_cp()`, the Tweedie distribution function written as a compound Poisson-gamma sum. It matches `tweedie::ptweedie()` to 1e-5, and `ptweedie()` was too slow on the natural-scale scores and failed there. The primary is refitted on both scales under `spec_label = "primary"`; estimates are unchanged.

The band at the foot of the deviance-residual plot (#194) is the 555 forecasts scoring exactly zero, 544 of which forecast an observed zero. Most are deaths in Iceland (243) and Liechtenstein (190), and 365 come from one model (USC-SIkJalpha). The Tweedie fit expects 0.4 zero scores, so they remain in the far lower tail of the quantile residuals: a local misfit, not a plotting artefact. Over all forecasts, quantile residuals have skew 0.55 and kurtosis 10.7 on the log scale (away from zero, 1.19 and 9.1). The low k-index of the incidence and growth smooths (0.86–0.87) is shown with concurvity; death incidence and death growth have pairwise concurvity of 0.76. Quantile residuals share 34% of their variance within target weeks and 33% within forecast origins (3% by chance), with a median lag-1 autocorrelation of 0.37 within series. The supplement gains a figure of quantile residuals, tables of zero scores, basis check, concurvity and residual clustering, and a figure of the mean residual per target week. `check-autocorrelation.R` is removed: residual clustering is computed in the Supplement from the saved residuals. The supplement and Discussion carry sentence plans for the text, not prose.

## Unreleased: Single or multi-country no longer adjusted for

`R/analysis-model.R`, `output/log/`, `output/natural/`, `output/diagnostics/`, `report/quarto/`, `report/quarto/supplement/_model.qmd`, `_estimates.qmd`, `_sensitivity.qmd`

The joint and univariate models drop `s(CountryTargets, bs = "re")`. The covariate is constant within each model, so the model-specific term already carries any stable difference it could capture; its adjusted ratio was 1.00 (1.00–1.00) for both levels. It is also defined from which targets each model submitted, so it reflects selection of targets rather than a fixed feature of the model. It stays as a descriptive characteristic. Refitted on both scales: on the log scale every structure ratio, the deaths-versus-cases ratio and the individual model effects are unchanged to two decimals (Spearman correlation of model effects 1.00); on the natural scale the semi-mechanistic ratio moves from 1.67 (1.15–2.44) to 1.69 (1.15–2.47) and the others by at most 0.01. Text no longer lists the covariate among adjustments.
## Unreleased: Single or multi-country no longer adjusted for

`report/quarto/_abstract.qmd`, `_methods.qmd`, `_results.qmd`, `report/quarto/supplement/_model.qmd`, `_sensitivity.qmd`, `_estimates.qmd`

Single or multi-country is defined from which targets each model submitted, so it is a consequence of selection into target, and its causal role (confounder or mediator of structure) is ambiguous. It is constant within each model, so the individual-model term already absorbs it; its adjusted ratio was 1.00 (1.00–1.00). It stays as a descriptive model characteristic. The text no longer lists it among adjusted covariates. The refit without it runs on branch `sensitivity-refits` (#205), with the cited sensitivity analyses; numbers in the text update when those outputs merge.

## Unreleased: Stop reporting the Gaussian fit and the link check

`report/quarto/_methods.qmd`, `report/quarto/_results.qmd`, `report/quarto/_discussion.qmd`, `report/quarto/supplement/_model.qmd`, `report/quarto/supplement/_sensitivity.qmd`

The Gaussian family is misspecified for a right-skewed, non-negative score with exact zeros, so its estimates are no longer reported. Removed the Gaussian structure-by-outcome table and the Results and Discussion sentences on it (the sign changes it showed came from a fit with target-week covariates and do not survive the corrected refit, where every cell shrinks to 1). The Supplement keeps one line on why the family moved from Gaussian to Gamma to Tweedie; the family table compares Gamma and Tweedie only. The link-function check is dropped from the Methods, Results and Discussion.

## Unreleased: Selection into the Hub over time (main text)

`report/quarto/_results.qmd`, `report/quarto/_discussion.qmd`, `report/quarto/supplement/_data.qmd`

New main-text figure `fig-participation-time` (Figure 2): European incidence scaled to peak, active models per week, and the weeks each model submitted, by structure. Results report the peak and final number of active models, with no rise during later waves, and that all three human judgement models stopped by September 2021, before the Omicron phases. The Discussion uses this as the example of selection: part of the judgement models' unadjusted advantage may reflect when they took part. Drafted in the supplement, then moved.

## Unreleased: Frame target choice as selection bias

`report/quarto/_abstract.qmd`, `_background.qmd`, `_methods.qmd`, `_discussion.qmd`

Target choice is named as selection bias throughout, following the structure of the selection-bias discussion in the Gaza cohort report. Background states the mechanism (each model is evaluated on its own self-selected forecasts). The Discussion limitations paragraph names collider bias from analysing only submitted forecasts, gives the direction of bias for each way forecasters might join, pause or stop, and separates residual confounding by team characteristics; the "direct effect" claim is dropped. Removed: a Summary sentence duplicating the Conclusion, and a Comparison sentence flagged in review. Methods says "eligibility criteria" so "selection" keeps one meaning.

Then, across the manuscript: title "Selection bias in multi-model forecast evaluation"; the abstract names selection in high-dimensional data and states that adjustment addressed selection only on measured target features. Background has two concerns, selection bias and selection across many features at once (sparse strata, effective sample size); the mixed evidence on model structure stays as context, and the measurement concern moves to the Discussion as missing sample characteristics. Results open with "Selection into the forecast set", now holding the sparse-strata check and a sentence plan for the planned submission model. Discussion limitations follow epidemiological order: selection, measurement, other problems set aside, generalisability; implications and conclusion name complete target sets and adjustment for selection.

## Unreleased: Corrections after the review-copy port

`report/quarto/_abstract.qmd`, `report/quarto/_results.qmd`, `report/quarto/_references.qmd`, `report/quarto/supplement/_model.qmd`, `R/dag-check.R`, `CLAUDE.md`

The abstract numbers now match the growth refit: 207,905 forecasts, structure ratios 0.93 to 1.12, Spearman 0.39. The natural-scale semi-mechanistic ratio in Results is inline from `output/natural/results.rds` (1.67, 1.15–2.44; was typed as 1.57), and the sentence no longer says every structure kept its direction, since statistical and mechanistic models fall below 1 on the natural scale. The DAG gains a direct edge from model structure to the score; without it the direct effect the model estimates was zero by construction. The model's covariates are one of the two minimal adjustment sets for that direct effect, and the Supplement says so. The Results strata name the ±5% trend rule, and the Supplement summary says growth, not trend.

## Unreleased: Manuscript renders to PDF and Word

`report/manuscript.qmd`, `R/analysis-descriptive.R`

Removes a stray backslash in the corresponding author's email that stopped the LaTeX build. `style_kable()` applies `kable_styling()` and `collapse_rows()` only for HTML and LaTeX output, so `print_table2()` and `print_table_method_target()` give a plain table in Word instead of stopping the docx render.

## Unreleased: Manuscript prose from the review copy (#188)

`report/quarto/_abstract.qmd`, `_background.qmd`, `_methods.qmd`, `_results.qmd`, `_discussion.qmd`, `report/quarto/supplement/_model.qmd`

Edits made in the review-copy Doc (24-25 Nov 2026) are carried back to the source, with inline R, cross-references and citations kept. The abstract follows Sam's order (aim, current practice, problem, high-dimensional data, model) and ends on a call for hubs designed to learn why models perform well; its numbers still predate the growth refit (source comment). The Background is restructured around three concerns: measurement, effective sample size, and selection bias. `fig-processes` moves to eval-by-design; the DAG moves from the Supplement into Methods as `fig-dag`. Methods gains Outcome and Sensitivity analysis headings and a plainer, reordered model description; the Tweedie power estimate moves to the Supplement. Results renames the target-process subsection and reports the covariate and link sensitivity. The Discussion is written in full in the scaffolded structure, moving the paragraph on human involvement to eval-by-design. Open review comments remain as source comments.

## Unreleased: Discussion restructured around this dataset; design argument moved out (#188, #174)

`report/quarto/_abstract.qmd`, `report/quarto/_background.qmd`, `report/quarto/_discussion.qmd`

Following review (#188), the argument about evaluation design moves to eval-by-design (`sources/eval-by-method-argument.qmd`), so the paper stays on analysis of the European Hub data: the Background sentence on observational methods and the approaches table (`tbl-approaches`), abstract sentences on the formality of design, and the Discussion's concluding paragraph. Sentence plans replace them. The Discussion is scaffolded in a classic structure (summary, comparison with other studies, strengths and limitations, implications, further work, conclusion), with existing paragraphs kept under each heading and review notes attached; no existing prose is cut beyond the moved text.

## Unreleased: Continuous epidemic growth by outcome replaces the categorical trend (#201)

`R/process-data.R`, `R/analysis-model.R`, `R/utils-effects.R`, `R/plot-model-results.R`, `R/dag-check.R`, `output/`, `report/quarto/`, `report/quarto/supplement/_covariates.qmd`

The primary model replaces `s(Incidence) + s(Trend, bs = "re")` with `s(Incidence, by = Epi_target) + s(Growth, by = Epi_target)`, step 4 of `check-trend-spec.qmd`. Growth is the average weekly change in log(count + 1) over the two weeks to the covariate week (the week ending 8 days before the forecast date). `process_data()` now joins `observed_covariates()`, which returns the same incidence, trend and variant phase as before (checked row for row) plus `Growth`. Growth reads two weeks where the trend read four, so fewer forecasts lack a covariate and the primary fit rises from 207,542 to 207,905 forecasts. The primary `spec_label` becomes `primary` (was `forecast-lag1`).

mgcv centres a factor-`by` smooth over both outcomes' covariate values, not within each outcome, so the `Epi_target` coefficient alone compared deaths with cases at an incidence deaths rarely reach (1.42, 0.71–2.83). The deaths-versus-cases ratio is now the coefficient plus each outcome's incidence and growth smooths averaged over its own forecasts (`outcome_average_contrast()`), and `results$smooths` holds each curve relative to its outcome's average forecast (`outcome_smooth_curves()`).

On the log scale: deviance explained 35.7% to 37.7%; structure ratios 0.96–1.07 to 0.93–1.12 (all intervals still spanning 1); deaths versus cases 0.34 to 0.29 (0.24–0.35); Omicron BA.1 1.20 to 1.15; Spearman correlation of model ranks before and after adjustment 0.38 to 0.39. Growth runs in opposite directions by outcome: at the 25th and 75th percentiles of growth, case forecasts score 1.05 and 0.90 of the cases average, death forecasts 0.94 and 1.03.

The growth window is two weeks, set per outcome by `growth_weeks` in `observed_covariates()` and `process_data()`. Three weeks had kept the four weeks the ±5% trend read, a reason that lapsed with the trend. Windows of 1 to 4 weeks were compared on observed data only, by the Spearman correlation of past growth with realised growth from the forecast week to each horizon (supplement, `fig-supp-growth-window`): four weeks, matching the longest horizon, was worst for both outcomes; one week best for cases, two for deaths; two weeks the best single window and better than three for both. Against the three-week fit, every reported effect is unchanged to two decimals and model effects correlate 0.9997; the log-scale fit is slightly worse (AIC 836 higher, deviance explained 37.9% to 37.7%) and the natural-scale fit slightly better (AIC 315 lower). The window was chosen on the score-free comparison before the refit.

A basis of k = 20 for the incidence and growth smooths left the low k-index (0.84–0.85 to 0.82–0.83) and the effects essentially unchanged, and gave wiggly incidence curves, so the primary keeps k = 10. Residuals are shared within target weeks (33% of residual variance) and forecast origins (32%). This clustering is not modelled (Discussion #200): structure intervals are conservative without it, while intervals for target-level effects (growth, incidence, variant, outcome) understate uncertainty.

Manuscript: Methods equation updated; new growth figure in Results (`fig-growth`) and incidence figure in the supplement (`fig-supp-incidence`); supplement trend figures removed; the Results sparsity strata keep the ±5% trend as the binning a stratified analysis would need; the DAG's Trend node is now Growth. Sentence plans mark the prose to rewrite in Methods, Results and the abstract. The sensitivity fits, including `check-trend-spec.qmd`, are not refitted and still use the trend specification.

## Unreleased: Score every forecast with an observed value (#187)

`R/process-score.R`, `data/scores-raw-{case,death}.csv`, `output/log/`, `output/natural/`, `output/diagnostics/`

`scoringutils::score()` drops any row with an NA in any column. Scoring joined the full observed file, including its `trend` column, so forecasts whose target week had no trend went unscored even when the week had an observed value: 283 case and 377 death forecasts, including the ensemble. These forecasts would have been dropped anyway while covariates were measured in the target week, but not now that they are measured before the forecast date. Scoring now passes only `location`, `target_end_date` and `observed`, and checks that every forecast with an observed value is scored. Scored forecasts excluding the ensemble rise from 207,713 to 208,287, of which 745 lack a covariate (was 571), leaving 207,542 in the primary fit (was 207,142). The primary is refitted on both scales under `spec_label = "forecast-lag1"`. On the log scale, structure, trend and variant-phase ratios are unchanged to two decimals, the Spearman correlation of model ranks before and after adjustment stays 0.38, and individual model effects correlate above 0.99 with the previous fit. The sensitivity fits, including the target-date fit in `output/sensitivity/covariate-date/target/`, are not refitted and still use the earlier scores.

## Unreleased: Covariates a week before the forecast date in the primary model (#187)

`R/process-data.R`, `R/analysis-model.R`, `R/utils-variants.R`, `R/sensitivity/check-covariate-date.R`, `output/`, `report/quarto/_methods.qmd`, `report/quarto/supplement/_model.qmd`, `report/quarto/supplement/_sensitivity.qmd`

The primary model now measures incidence, trend and variant phase in the week ending 8 days before the forecast date (`target_end_date - (horizon + 1)` weeks), not in the target week. The target week uses the observed outcome the forecast is scored against (the forecaster's dilemma). The week ending the day before the forecast date was at best partly reported when the forecast was made, so the model goes back one more week. `process_data()` gains `covariate_lag_weeks` (default 1, used with `covariate_date = "forecast"`); `model_wis()` now defaults to `covariate_date = "forecast"`, while `process_data()` keeps `"target"` as its default for the descriptive tables and figures. Missing weeks are not filled: 571 of 207,713 scored forecasts lack a covariate and are dropped. Variant phases now start a week earlier (week ending 27 February 2021) so the first forecasts have one; no later phase changes. The primary is refitted on both scales under `spec_label = "forecast-lag1"`. The earlier target-date fit is archived in `output/sensitivity/covariate-date/target/`, and `check-covariate-date.R` compares the two; the fits with covariates at the week ending the day before the forecast date are removed. On the log scale, structure ratios move from 0.96–1.08 to 0.96–1.06 (all intervals still spanning 1), and the Spearman correlation of model ranks before and after adjustment from 0.37 to 0.38; individual model effects correlate 0.99 between the two fits. Methods and the supplement carry sentence plans for the new text; the abstract still quotes the earlier numbers.

## Unreleased: Shared covariate, fit and table helpers (#187)

`R/utils-data.R`, `R/process-data.R`, `R/analysis-model.R`, `R/analysis-descriptive.R`

Code written for the covariate timing notebook moves into shared functions. `classify_trend()` holds the ±5% trend rule, used by `download_obs()`. `observed_covariates()` returns weekly incidence, trend, growth and variant phase per outcome and location, leaving missing weeks missing; `process_data()` does not use it yet. `fit_wis()` holds the `bam()` settings shared by `model_wis()` and the sensitivity notebooks. `format_ratio()` formats an effect as a ratio with its interval to two decimals. The notebook itself still uses its own copies; it moves to the helpers with the growth work.

## Unreleased: Covariate timing and epidemic growth notebook (#187)

`R/sensitivity/check-trend-spec.qmd`, `output/sensitivity/trend-spec/`, `_quarto.yml`

A notebook builds from the primary model to a candidate replacement in steps, each changing one thing: covariates at the forecast date; incidence by outcome; the categorical trend replaced by continuous growth (average weekly change in log incidence over the past three weeks, spanning the four weeks the trend reads); growth by outcome; and a growth-by-incidence interaction with shrinkage margins (`ti(..., bs = c("ts", "ts"))`), so the interaction can shrink to near zero. A diagnostic fit with growth from the forecast date to the target week shows how much adjusting for the outcome explains. Weeks with negative counts, which `download_obs()` sets to missing, are carried forward from the last observed week, so all 207,713 forecasts keep their covariates at both dates. Each fit's summary is cached in `output/sensitivity/trend-spec/`, keyed on formula and number of forecasts, so the page fits nothing at render once the cache exists. The page is listed under the site's Sensitivity menu. The primary model is unchanged.

## Unreleased: Horizon sensitivity page on the site

`_quarto.yml`, `report/quarto/supplement/_model.qmd`

`R/sensitivity/check-horizon-spec.qmd` is now part of the site render, under a new Sensitivity navbar menu (Horizon). It reads the cached fits in `output/sensitivity/horizon-spec/` and fits nothing at render. The supplement's model page links to it; the PDF keeps the file path.

## Unreleased — Covariates at the forecast date (sensitivity, #187)

`R/process-data.R`, `R/analysis-model.R`, `R/sensitivity/check-covariate-date.R`, `output/sensitivity/covariate-date/`

Incidence, trend and variant phase are measured in the target week, which uses the observed outcome. Conditioning the evaluation on the outcome breaks propriety (the forecaster's dilemma, Lerch et al. 2017): with a Tweedie log link, each forecast's score is weighted by a function of how hard its realised target was. `process_data()` and `model_wis()` gain `covariate_date = c("target", "forecast")`. `"forecast"` joins the same covariates at the last complete week observed when the forecast was made (`target_end_date - horizon` weeks). The default stays `"target"`, so primary outputs are unchanged. `model_wis()` now drops rows with a missing covariate explicitly, which removes none at the target date and a few at the forecast date. `R/sensitivity/check-covariate-date.R` tabulates how far the two sets of covariates agree by horizon, fits the forecast-date model on both scales into `output/sensitivity/covariate-date/`, and compares adjusted effects with the primary fit. Which version becomes primary is undecided; both are kept.

## Unreleased — Rank comparison by quartile

`R/plot-model-results.R`, `report/quarto/_results.qmd`, `_discussion.qmd`, `report/quarto/supplement/_estimates.qmd`, `report/references.bib`, `slides/lab-meeting.qmd`

The count of models moving at least ten places, an arbitrary threshold, is replaced by the share of models changing quartile of the ranking: 30 of 48 (62.5%), against 75% expected if the two rankings were unrelated. Spearman (0.37) is kept as the whole-set measure. `rank_models()` adds each model's quartile, `summarise_ranks()` drops the threshold and furthest-move fields, and `tabulate_rank_quartiles()` gives the 4x4 quartile transition table, now in the supplement (11 models moved two or more quartiles). The rank panel marks quartile boundaries. The Discussion notes that the rank comparison counts every change equally, citing Carterette (2009) for uncertainty-aware ranking distances. Kendall's tau and rank-sum or Kolmogorov–Smirnov tests were considered: tau tells the same whole-set story as Spearman, and the distribution tests have nothing to detect, since both rankings are 1 to 48.

## Unreleased — Supplement split into modular fragments

`report/supplement.qmd`, `report/supplement/`, `report/quarto/supplement/`, `R/analysis-supplement.R`, `_quarto.yml`, `.github/workflows/render-report.yaml`

The supplement is now assembled from seven fragments under `report/quarto/supplement/` (`_setup`, `_intro`, `_data`, `_covariates`, `_model`, `_estimates`, `_sensitivity`), mirroring the manuscript's include pattern.
`report/supplement.qmd` includes all seven and renders to a single PDF at `_site/report/supplement.pdf`.
Six new pages under `report/supplement/` (`index`, `data`, `covariates`, `model`, `estimates`, `sensitivity`) include the same fragments and render as separate website pages.
The navbar's Supplement item is now a dropdown linking each page plus the combined PDF.
`report/supplement/index.qmd` carries an `aliases` entry so the old `report/supplement.html` URL still resolves, landing on the overview page rather than a specific section.
`fit_stats` and `stat_of()` moved from a chunk in the supplement to `R/analysis-supplement.R`, since both are now needed in two different fragments.
The natural-scale sensitivity chunk's `scores` and `ensemble` are renamed `scores_natural` and `ensemble_natural`, so no fragment can read the wrong scale.
Captioned figure and table chunk labels are renamed from `supplement-<x>` to `fig-supp-<x>` or `tbl-supp-<x>`; captions given via `kable(caption = ...)` moved to the chunk's `tbl-cap` option.
Four previously uncaptioned floats now have a caption; the ranks table's caption, which depends on a value computed in the same chunk, is split into a data chunk and a captioned table chunk using `tbl-cap: !expr`.
In-page `#id` links that now cross pages are rewritten as format-aware pairs, linking to an in-document anchor in the PDF and to the target page on the website.
CI (`render-report.yaml`) installs TinyTeX before rendering, since the PDF build needs a LaTeX engine the runner doesn't otherwise have.
Numbering configuration (`crossref`) for the new figure and table labels is not yet added; it depends on a chapter-lettered numbering scheme being finalised separately so labels match between the web pages and the PDF.

## Unreleased — Text updated for the shared horizon curve

`report/quarto/_abstract.qmd`, `_methods.qmd`, `_results.qmd`, `_discussion.qmd`, `report/supplement.qmd`, `submission/development-since-first-submission.md`, `CLAUDE.md`

Abstract numbers follow the refit (structure ratios 0.96 to 1.08; rank Spearman 0.37, 18 of 48 models moving at least ten places). Methods describes the shared horizon curve and penalised per-model deviations, drops Model from the random-effect set, defines the model effect as the deviation averaged over a model's horizons, and corrects the inclusion criterion: forecasts more than four weeks ahead were excluded, but models were not required to forecast all four horizons (#180). The Tweedie power and supplement statistics read the `primary-fs` row. The supplement gains a section on the horizon specification and a figure of model effects at one week ahead, and no longer describes effects as sum-to-zero.

## Unreleased — Refit with the shared horizon curve

`output/log/`, `output/natural/`, `output/diagnostics/`

Both scales refitted with the `fs` horizon specification, k = 4 in both terms, under `spec_label = "primary-fs"`. Log scale: unadjusted-vs-adjusted rank Spearman 0.44 to 0.37, models moving at least ten places 23 to 18; structure ratios 0.96 to 1.08, all intervals still spanning 1. Natural scale: the semi-mechanistic ratio moves from 1.50 (0.94–2.39) to 1.57 (1.04–2.35), no longer spanning 1. The five models forecasting only horizon 1 now have estimated effects rather than zero. An intermediate k = 3 fit gave near-identical model effects (Spearman 0.997 log, 0.979 natural).

## Unreleased — Horizon as a shared curve with penalised model deviations

`R/analysis-model.R`, `R/utils-effects.R`

The joint model replaces `s(Horizon, by = Model, k = 3, bs = "sz") + s(Model, bs = "re")` with `s(Horizon, k = 4) + s(Horizon, Model, k = 4, bs = "fs")`, following `R/sensitivity/check-horizon-spec.qmd`: one horizon curve shared by all models, and each model's curve penalised towards it. Both terms use k = 4, the maximum basis for four horizons; the sensitivity check has `fs` arms with k = 3 and k = 4 in both terms (the k = 4 arm is not yet fitted). The `fs` term carries each model's level, so the model random effect is dropped. A model's adjusted effect is now its `fs` deviation averaged over the horizons it forecast (`model_horizon_effects()`); `results$model_h1` holds the same at horizon 1 for the supplement. The univariate horizon fit is the shared curve alone. Outputs are not yet refitted.

## Unreleased — Sensitivity to the model-by-horizon specification

`R/sensitivity/check-horizon-spec.R`, `R/sensitivity/check-horizon-spec.qmd`

The primary model writes the horizon term as `s(Horizon, by = Model, k = 3, bs = "sz")`, but mgcv ignores `bs = "sz"` when the factor is a `by` variable and fits ordinary thin-plate smooths, so the per-model curves were never constrained to sum to zero across models (#57 was closed by d3c3299 without taking effect). Because performance is known to degrade with horizon, the horizon terms should include a shared curve with penalised per-model deviations; specifications are judged on that, not on fit statistics. A reduced model, LWIS ~ outcome + model + horizon, is fitted under seven specifications (additive, by-model, `sz`, `sz` with the model random effect, `fs` with k = 3 and with k = 4 in both terms, and a factor random effect) to show how each behaves, comparing each model's level and horizon gradient against the by-model specification used in the primary analysis. Only `fs` meets the requirements with an ordered horizon.
Under the by-model term, the models not forecasting all four horizons (#180) have their level absorbed by the unpenalised part of their horizon curve, so the five forecasting only horizon 1 have adjusted model effects at the prior in the primary fit.

## Unreleased — Future work split: Hub extensions and evaluation-design sketch

`attic/future-work.qmd`, `attic/evaluation-design-sketch.qmd`

The causal future-work list is split in two. `attic/future-work.qmd` now lists extensions to the European Hub analysis itself, grouped as temporal consistency (forecast stability, autocorrelation), target data and revisions, sample and exposure, inference, and external validity, each with its existing branch or attic file, status and smallest next step. `attic/evaluation-design-sketch.qmd` sketches the separate methods piece proposed in #174: the ladder of evaluation designs with the estimand and assumption at each rung, the DAG-reasoning sketch (now on branch `paper/dag-reasoning`), a simulation specification, a mapping onto Spiegelhalter and Riesch's (2011) levels of uncertainty, positioning against the scoringutils missing-forecasts work, and an output plan. The general causal items from the earlier list moved to the sketch; the Hub-specific ones stay in `future-work.qmd`.

## Unreleased — Lab meeting slides trimmed

`slides/lab-meeting.qmd`

The deck is shorter: the footer, some speaker notes and several "What next?" questions are gone, and a slide now contrasts the original title with the current one. The source is one sentence per line, with nested divs fenced by longer colons.

## Unreleased — Lab meeting slides

`slides/lab-meeting.qmd`, `slides/lab-meeting.css`, `slides/img/`, `_quarto.yml`, `.gitignore`

A revealjs deck for the epiforecasts lab meeting, built with the site and linked from the navbar. It alternates theory and data across eight steps, reads every number from `output/log/results.rds`, and has Observable widgets for participation, stratification sparsity and rank changes.

## Unreleased — Rank comparison panel legible without colour

`R/plot-model-results.R`

Panel B of the rank figure (`plot_model_ranks()`) now encodes model structure by shape as well as colour, in one merged legend, keeping the project palette.

## Unreleased — Typo fixes

`report/quarto/_background.qmd`, `report/quarto/_discussion.qmd`, `report/quarto/_results.qmd`

"aking" to "akin", "Nontheless" to "Nonetheless", and "individul" to "individual" in the Table 2 caption.

Also closes an unterminated y-axis label string in `plot_error_vs_obs_hex()` (`R/analysis-descriptive.R`, from `f0996b2`), which stopped the site from rendering.

## Unreleased — Development summary since the first submission

`submission/development-since-first-submission.md`

A single internal record of how the work changed since commit `d89f813` (12 April 2025, PCOMPBIOL-D-25-00717 and the medRxiv preprint): conceptual development, implementation, and validation, in about two pages, with two appendices.

Appendix A gives the verified status of all 42 reviewer comments and journal requirements — 23 addressed, 7 partly, 5 outstanding, 5 dissolved by the rescoping rather than answered, 1 rejected with reasons, 1 to redo at resubmission. Status was checked against the manuscript and code at `1ca9f45`, not against `submission/Revision_reviews-response.md`, which stays in place as the working file but whose X marks no longer match: seven unticked rows are done, and four ticked or closed rows (#106, #108, #128, #132) have no supporting change. Comment 1.12 was added in `93145e4` and reverted in `b1aa259`, with the issue closed claiming completion.

Appendix B catalogues the 16 model specifications tried with the reason each was kept or rejected, keyed to `output/diagnostics/fit-summary.csv`, and the 22 further-work ideas considered, each with its branch, `attic/` file, or issue and the result or reason for stopping. Two carry usable negative results that live nowhere else: standardising over epidemic regime leaves the case-death ratio unchanged, and the lagged ensemble is worse at every horizon on both outcomes.

Outstanding items collected in one place for resubmission: no Author Summary; abstract at 344 words against a 300 limit; figures not exported to .tif/.eps (#135) and not written to `output/` at all (#173); `R/sensitivity/check-autocorrelation.R` non-runnable since `model-logresp.R` was deleted in `c5a7c93`; `R/README.md` and `CLAUDE.md` describing a specification and file layout that no longer exist; and the "Under development" callout still in `report/manuscript.qmd`.

## Unreleased — Abstract revision

`report/quarto/_abstract.qmd`, `CLAUDE.md`, `submission/Revision_reviews-response.md`

The abstract now carries the quantities the Results section already reports, rather than asserting the headline without them: 207,713 forecasts from 48 models; adjusted structure effects of 0.98-1.05 times the average LWIS with every interval spanning 1; and the rank instability the Discussion leans on (Spearman 0.44 before versus after adjustment, 23 of 48 models moving at least ten places). All read from `output/log/results.rds`, so they need rechecking on any refit — the abstract is included before the Results chunks run and cannot compute them inline.

Three errors fixed: `is is`, a missing `more` in the target-versus-method sentence, and a broken referent where separating the forecast- and target-generating processes was given as the cause of the comparison problem rather than the response to it. `WIS` is now `LWIS` throughout, matching Methods, and "no single type of model performed best" is stated as no structure being clearly different from the overall average, which is what the fit supports.

Reviewer comment #111 closed: the abstract names the five model structures and now also lists whether a model forecast for one or many countries among the adjusted covariates. The stale copy of the abstract in `CLAUDE.md` is resynced and marked as a copy of `report/quarto/_abstract.qmd`.

Outstanding: the abstract runs 344 words against the PLOS Computational Biology limit of 300, and `report/manuscript.qmd` still has no Author Summary section, which the original submission carried.

## Unreleased — Results figures and tables fixed

`report/quarto/_results.qmd`, `report/supplement.qmd`, `R/plot-model-results.R`, `R/analysis-descriptive.R`, `renv.lock`

Table 1 (`tbl-models`) rebuilt to match its own caption: adds a `Participation (%)` row (median, IQR of the percentage of available targets each model submitted for) and an `All included` total column via `gtsummary::add_overall()`, replacing a table that only showed model-structure counts split by which outcome(s) a model forecast. Table 2 (`tbl-structure`) caption was truncated mid-sentence in the source (cut off after "weekly incidence, trend,"); completed with the full covariate list and the dangling final clause removed.

Figure 3 (`fig-structure-effects`) is a single panel by design; two prose cross-references (`@fig-structure-effects A`, `@fig-structure-effects B`) wrongly implied a two-panel figure and are corrected to plain `@fig-structure-effects`. Separately, `plot_config` in `R/plot-model-results.R` conflated colour values and level order into one `ordered()` factor keyed by hex code, which silently sorted levels alphabetically by colour string and broke both `factor(..., levels = plot_config$method_levels)` and `scale_colour_manual(values = ...)` wherever they were used — this produced an all-`NA` y-axis in Figure 3 and an uncoloured legend in Figure 4 panel B (`plot_model_ranks()`), the second only surfacing because Figure 3's dead reference to an undefined `colour_key` had been masking the same bug there. `plot_config` is now split into `*_colours` (named vector, for `scale_*_manual`) and `*_levels` (plain ordered vector of names, for `factor(levels = )`), with both plotting functions updated to use the correct one; both figures re-rendered and verified against `output/log/results.rds`.

The country-scope sentence in "Other drivers of forecast performance" referenced `targets`/`multi_targets`, neither ever defined in `_results.qmd`; the render failed the moment it reached that inline code. Replaced with the computed values as plain text (19 single-country models, 29 multi-country, 2 of 29 keeping a consistent country count throughout), since the two numbers are used nowhere else in the document.

Figure 1 (`fig-error-vs-obs`) rebuilt again: `plot_error_vs_obs_bands()` replaces the earlier scatter-plus-trend fix with 5-25th and 25-75th percentile bands of WIS by observed incidence, coloured by horizon, no median line, so the full spread is shown rather than a single summary curve. A companion `plot_error_vs_obs_hex()` (hex-binned density of the same relationship, faceted by horizon) is added to the supplement as `supplement-error-density`, cross-referenced from the main-text caption, giving the forecast-level detail behind the bands. Both share a new `prep_error_vs_obs()` helper that bins observed incidence numerically via `findInterval()`, replacing the earlier `signif()`-and-parse approach that silently dropped rows whenever the formatted bin label didn't round-trip through `as.numeric()`. A `ggridges` density-by-horizon alternative was drafted and rendered for comparison (`output/scratch-review/fig1-ridges.png`) but not wired in: it cannot carry the incidence axis, so it answers a different question than the figure needs to.

`report/supplement.qmd`'s setup chunk never sourced `R/analysis-supplement.R`, so `table_confint()`/`table_metadata()` were undefined the moment the supplement's own metadata table chunk ran; added the missing `source()`.

The `gtsummary::tbl_summary()` call added for Table 1 above was never captured in `renv.lock`, so every CI render since has failed at `tbl-models` with no package called 'gtsummary'. Added `gtsummary` and its 12 transitive dependencies (`gt`, `cards`, `cardx`, `hexbin`, and others) via a scoped `renv::record()` rather than a full `renv::snapshot()`, which would also pull in the `brms`/`rstan` toolchain used only by `R/sensitivity/model-building.qmd` and add an unrelated, heavy compile step to CI.

## Unreleased — Background and Discussion revision

`report/quarto/_background.qmd`, `report/quarto/_discussion.qmd`, `report/quarto/_methods.qmd`

Background: the aims sentence at the end of the opening paragraph is cut, so aims are stated once, in the final paragraph. The selective-participation passage now announces its two problems before listing them. The claim that "most variation" is associated with the target is replaced by the contrast the results support, matching the Discussion. The truncated final sentence is completed as designing and analysing comparative evaluations. The sentence introducing the approaches table no longer restates the caption's ordering, and the regression paragraph now identifies itself as the table's final row rather than an alternative to the table. `Covid-19` standardised to `COVID-19` throughout, including in `_methods.qmd`.

Prose only, no refit. Three claims corrected against what the analysis supports: the penalisation sentence is now indicative, since every categorical covariate is already a penalised random effect (`bs = "re"`, `R/analysis-model.R`); the "driven more by the target" claim is stated as the contrast the results carry, rather than as a variance share the analysis never computes; and `@scarpino2019` is cited as bounded predictability rather than inherent unpredictability.

Summary paragraph cut from five sentences to four, dropping the repeated "none distinguishable from the overall average". The ranking-instability sentence now says the instability did not relate to model structure, so the inference that follows it holds. Paragraph on target difficulty gains a closing sentence on the room left for methods to improve. A generalisability limitation is added (single pathogen, project, and pair of outcomes, over two years in Europe), and the conclusion ends on matching design formality to the question, as in the abstract. Remaining edits are wording and two grammar fixes (`limit`/`limits`, `specifing`).

## Unreleased — Regime standardisation sketch

`attic/regime-standardised-scores.qmd`

Exploratory note, held outside the manuscript. Treats the case-versus-death score comparison as a crude rate comparison and applies direct standardisation over epidemic regime, defined as the weekly log change in observed incidence. Includes a g-computation version using a target-only GAMM, so incidence level, country, and variant are held fixed while growth moves. Sourced from `attic/inc-gr-tensor.R`, which fits the same target-only specification.

Standardising over phase leaves the case-death ratio unchanged, so phase is ruled out as an explanation. Level cannot be standardised across outcomes, because a rate per 100,000 does not mean the same thing for cases and deaths, and level is where the difficulty gradient sits. A rate-by-count decomposition within deaths separates observation noise from epidemic severity, and shows that `process-score.R` applies its `log(x + 1)` offset after normalising to per 100,000 — so at death rates below one per 100,000 the log transform is close to the identity, and death scores are closer to an absolute error measure than case scores are.

## Unreleased — Results TODOs cleared

`R/analysis-descriptive.R`, `R/plot-model-results.R`, `R/plot-model-flow.R`, `report/quarto/_results.qmd`, `report/quarto/_discussion.qmd`, `report/supplement.qmd`

The ten inline TODOs in the Results section are resolved. No refit: all estimates still come from `output/log/results.rds`.

Table 1 (`print_table1()`) drops the geographic-scope rows and the single-country column, and gains a combined Models (%) column across both outcomes and a median participation column, as a percentage of the 26,624 available forecast targets.

`plot_models()` no longer shows model structure or geographic scope, both of which its estimates already adjust for. Models are labelled by their crude rank before adjustment and coloured by the same, so panel A of the model-variation figure shows how far adjustment scrambles the crude order. It takes the `ranks` object rather than `scores`, so `plot_model_variation()` no longer needs the score data. Panel B keeps structure colour and now carries its own key.

"Adjusted performance ratio" replaces the generic axis label wherever a panel shows adjusted estimates alone; the pooled structure panel keeps the old label because it overlays unadjusted estimates.

`plot_error_vs_obs()` converts observed incidence to per 100,000 population before plotting. Weighted interval scores were already computed on population-normalised forecasts (`R/process-score.R`), so the figure had been mixing units. `Incidence` in `process_data()` is unchanged, since it feeds the covariates the saved fit used.

Results gains: coverage of the target matrix in the participation paragraph; a crude comparison against the Hub ensemble, with the reason it is excluded from the fit; median LWIS by forecast horizon, reported descriptively because horizon enters the fit as a per-model smooth; the number of models and forecasts behind the widest case-death structure contrast; and adjusted ratios for single- and multi-country models.

The Spearman correlation is kept for the rank comparison: both columns rank the same models, so the rank changes sum to zero and a paired location test has nothing to detect. The sentence now also gives the largest single move.

Discussion links the limitations paragraph back to the sparse-stratum argument in Results, and says what penalised terms do about it.

`create_model_flow()` writes `output/model-flow-counts.csv` alongside the flowchart, and the Supplement reads the submitted and included model counts from it.


## Unreleased — Results figures reworked; discussion and supplement pass

`R/plot-model-results.R`, `report/quarto/_results.qmd`, `report/quarto/_discussion.qmd`, `report/quarto/_references.qmd`, `report/supplement.qmd`

Main text figures reduced from four to three, and reorganised around the two claims they support.

`plot_structure_effects()` combines the pooled structure effects and the structure-by-outcome effects into one figure, sharing an ordering of structures, replacing separate figures that carried the same axis and units.
Table 3 moves to the Supplement, since the figure carries the same estimates.

`plot_model_variation()` combines the per-model effects with the rank comparison: panel A gives adjusted effects ordered by effect, panel B plots unadjusted against adjusted rank against a diagonal marking no change.
The rank comparison was a slope chart in the Supplement, unreadable at 48 models, and is now the clearest statement of the paper's methodological claim.
The Supplement keeps a table of the ten models that move furthest.

`plot_effects()` coloured by `group_var` with the guide suppressed, so a single-variable call rendered every point in Set1 red; it now takes a fixed grey unless several variables are shown.
`plot_models()` orders models by adjusted effect and no longer clips its third legend.
`plot_error_vs_obs()` no longer overrides the document theme.

Discussion reordered so that limitations follow the interpretation rather than interrupting it.

Supplement: an orientation paragraph, corrected heading levels, captions for six figures that had none, and clearer names for the two fitting sections.
The Supporting Information list named five figures and one table that no longer exist in that form, and is now a single S1 Text entry.

## Unreleased — Reduce the Background table to one axis; state the study aim in Methods

`report/quarto/_background.qmd`, `report/quarto/_methods.qmd`, `report/quarto/_discussion.qmd`, `report/references.bib`

The Background table mixed three axes: the stage of the workflow, whether a tool controlled the forecast-generating or the target-generating process, and degree of formality.
Eight of its nine rows acted on the target-generating side, which the table did not show.

It is now restricted to that one axis, with six rows running from no control at all through to full adjustment: unadjusted comparison, inclusion criteria, matching, stratification, indirect standardisation, regression adjustment.
The "In observational research" column is dropped, since the row labels are the epidemiological names and the prose says where they come from.
468 words to 241.

The rows removed are prerequisites rather than alternatives: measurement of the exposure and the scale of the outcome are design choices described in Methods, and quantitative bias analysis is covered in the Discussion.
`@hernan2020` and `@vanderweele2017` appeared only in the removed quantitative bias analysis row, and move to the Discussion sentence on minimal sufficient adjustment sets and E-values.

Methods now opens with a Study aim subsection giving the estimand: the exposure is model structure, forecasters chose their own targets so a crude comparison of scores is confounded, adjustment is what makes the comparison possible across all targets at once, and the estimand is a direct rather than a total effect because modeller strategy is unmeasured.
The Background aims paragraph shrinks to the approach, the demonstration and the finding.
This closes reviewer comments 1.7 and 1.16 (#105, #114).

Adds `greenland2016` for sparse-data bias.

## Unreleased — Cut the manuscript prose by around a quarter (#100)

`report/quarto/_abstract.qmd`, `_background.qmd`, `_methods.qmd`, `_results.qmd`, `_discussion.qmd`, `report/supplement.qmd`

Rewrote the prose across all five sections, keeping every claim, number, citation and inline computation.
Prose word counts: background 1126 to 631, results 1527 to 1064, discussion 1676 to 1256, methods 1426 to 1054, abstract 316 to 254, 29% overall.

Cuts fall on sentences the tables and figures already carry, restatements of the preceding sentence, and signposting.
The bold pseudo-headers in Methods and Results become real headers, which also serves reviewer comment 1.1 asking for subheadings to guide readers.
The aliasing argument for fitting no structure main effect moves from Methods to the Supplement, which now states the effective degrees of freedom and the centring result in full.

Also corrects the Results sensitivity paragraph, which still said a Gaussian family preserved the direction of every structure-by-outcome contrast.

## Unreleased — Refit on the response without the constant

`output/log/`, `output/natural/`, `output/diagnostics/`

Both scales refitted under `spec_label = "primary-interaction"` after the 1e-7 constant was dropped.

The Tweedie power parameter falls from 1.99, the upper limit `mgcv` permits, to 1.93, so the fitted family is no longer pinned at the boundary.
Estimates are otherwise stable.
Structure-by-outcome ratios move by at most 0.01: agent-based 1.10 on cases and 0.87 on deaths, judgement 0.96 and 0.99, and the pooled per-structure estimates span 0.98 to 1.05.
Covariate effects are unchanged in direction and size: stable trends most predictable, increasing trends least, Alpha and Delta phases better and Omicron BA.1 worst, deaths scoring lower than cases.

The agent-based estimate for death forecasts now sits with its upper bound at the grand mean, which the Results text notes.

Re-running the family comparison against the offset-free response corrects two claims made in earlier entries.
All four families now converge on the log scale, including the Gamma, so non-convergence is no longer the reason for preferring the Tweedie; the reason is that a Tweedie admits the exact zeros while a Gamma requires displacing them by a constant.
The structure-by-outcome contrasts are also less stable across families than previously stated: the case-versus-death contrast keeps its sign under a Gaussian family for judgement, mechanistic and statistical models, but vanishes for agent-based models and reverses for semi-mechanistic ones.
Methods, Results, Discussion and the Supplement now say so.

## Unreleased — Compare model rankings before and after adjustment (#168)

`R/plot-model-results.R`, `report/supplement.qmd`

Ranks each individual model twice: by its partial effect from a univariate model containing only model identity, and by its partial effect from the fully adjusted model.
The first ranks models by observed performance, which mixes the method used with the difficulty of the targets each model chose to forecast; the second ranks them with the target covariates held fixed.

`rank_models()`, `summarise_ranks()` and `plot_model_ranks()` compute the two rankings, the Spearman correlation between them, and a paired rank plot.
Reported as a supplementary figure with the summary statistics inline, so they track the fit.

## Unreleased — Rebuild the Background study-design table from epidemiological principles

`report/quarto/_background.qmd`, `report/quarto/_discussion.qmd`, `report/references.bib`

The Background table listed four study designs for handling forecast target difficulty (restriction, stratification, transformation, matching), but never said it was drawing on observational epidemiology, and used several of the borrowed terms loosely.
Rebuilt it as a single table of study design elements, with columns for the epidemiological counterpart, its forecast-evaluation form, the threat it addresses, and its limitation.
The label `tbl-approaches` is unchanged.

Rows follow the sequence of a study rather than a single formality ranking: what enters the sample, how exposure and outcome are measured, how units are compared, how the estimate is computed, and what remains.
An informal-to-formal ordering does not hold across all nine rows, because complete ascertainment and exposure classification are prerequisites to the comparison rather than weaker forms of it.
The formality argument now applies only to the elements governing how units are compared — matching, stratification, standardisation, regression adjustment — which is where the Discussion's argument actually sits.

The design-versus-analysis division and the membership of each group are standard, and are now cited [@mcnamee2005; @kahlert2017] rather than asserted.
Ranking the analysis-phase methods by increasing assumptions is our framing, not a received ordering, and the prose says so.
Kahlert et al. also name propensity score methods.
Rather than add a tenth row, these are noted in the Discussion as an option not pursued: weighting each forecast by the probability that its model submitted for that target would address differential participation directly, but requires the determinants of participation to be measured.

The table is restricted to tools available retrospectively, to an evaluator working with forecasts already submitted.
The protocol-level option — requiring every model to forecast every target, which would remove differential participation by design — moves into the prose, because it is available to hub organisers rather than to anyone evaluating afterwards.
The prose also states that in this field the design-versus-analysis distinction largely collapses, since even restriction and matching are applied retrospectively here.

Added an unadjusted comparison row at the head of the comparison block, so the sequence runs from no control at all through to full adjustment.
It carries no threat addressed; its limitation is that it conflates the method used with the difficulty of the targets each model chose to forecast, which is the comparison the rest of the table exists to improve on.

Two row labels changed in `report/quarto/_background.qmd`.
"Classification of exposure" became "Measurement of exposure", and "Classification of outcome" became "Scale of outcome".
The second row covers per-100,000 normalisation and the log transform, which rescale the outcome rather than categorise it, so "classification" described the wrong operation.

Corrections to the epidemiological terms.
Baseline-relative skill was called an active-comparator design; it is indirect standardisation, the same construction as a standardised mortality ratio, which also explains why the choice of baseline determines the result [@stapper].
"Transformation" welded two operations together: per-100,000 normalisation and the log transform are now one row on the shared principle that both express the outcome so it does not depend on a nuisance quantity, rates rather than counts and ratios rather than differences.
That row states plainly that this removes the dependence by redefining what is measured, not by adjusting for it.

Three strategies added that the old table omitted: complete ascertainment at the protocol stage, classification of the exposure blind to the outcome, and quantitative bias analysis.
The first two address selection and information bias, which the old table did not cover at all despite the Background naming both as problems.
The table now ends with the approach used here and with what a fully formal analysis would add, matching the informal-to-formal argument the Discussion makes.

New bibliography entries `vanderweele2017` (E-value) and `hernan2020` (causal inference) for the bias-analysis row.
Added `bosse2023` to the outcome-measure row, the substantive reference for the log transform and already cited for it in the Methods, and `cramer2022` to the stratification row.
## Unreleased — Drop the 1e-7 constant added to every score (#166 review)

`R/process-data.R`, `R/sensitivity/check-family.R`, `report/quarto/_methods.qmd`, `report/supplement.qmd`

`process-data.R` added 1e-7 to every score so that the 553 forecasts (0.27%) scoring exactly zero were representable on a log link.
The constant was needed for a Gamma family, which has no support at zero.
The primary model now uses a Tweedie family with power parameter between 1 and 2, which has a genuine point mass at zero, so the constant is no longer required and the exact zeros are retained.

The constant parked those forecasts at log(1e-7) = -16.1, around 11 log-units below the next smallest score, which is a statement about an arbitrary constant rather than about the forecasts.

`check-family.R` still fits the comparison arms with the constant added, because Gamma cannot be fitted without it, and the four arms in the supplementary family-comparison table are therefore fitted to a common response vector.
The `offset` flag in that script now records whether an arm adds the constant, the reverse of its earlier meaning; a `tweedie-offset` arm replaces `tweedie-nooffset` and gives the comparison against the primary specification.

All model outputs were refitted on the new response.
## Unreleased — Model structure crossed with epidemiological outcome (#158); DAG update (#162)

`R/analysis-model.R`, `R/utils-effects.R`, `R/plot-model-results.R`, `R/analysis-descriptive.R`, `R/dag-check.R`, `report/quarto/_methods.qmd`, `report/quarto/_results.qmd`, `report/supplement.qmd`

The model assumed each structure predicted cases and deaths equally well.
Replaced `s(Method, bs = "re")` with `s(Method, Epi_target, bs = "re")`, so a structure may predict one outcome relatively better than the other.

There is deliberately no separate structure main effect alongside it.
mgcv's `bs = "re"` interaction is an unconstrained zero-mean prior over all cells, so its average across outcomes is exactly what a main effect represents; with both penalised, the split between them follows the relative variance estimates rather than the data.
Fitted together, mgcv gave the main effect 0.001 effective degrees of freedom against 4.9 for the crossed term, and dropping it changed AIC, deviance explained and residuals by nothing on either scale.
The pooled per-structure effect is instead recovered as a contrast averaging a structure's two cells, which accounts for the covariance between them.

This materially improves what can be reported.
The old main effect was shrunk flat to 1.000 (0.994-1.007) for every structure; the pooled contrast gives real estimates with honest intervals, from 0.977 (0.878-1.088) for judgement models to 1.046 (0.946-1.155) for semi-mechanistic.
Adding the crossed term improves AIC by 93 on the log scale and by 16,724 on the natural scale, where it also reduces residual skew from 4.60 to 4.38.

Human judgement models perform relatively better on cases than deaths (0.96 against 0.99), the same direction as Bosse et al. (2022).
The widest separation is among agent-based models (cases 1.09, deaths 0.88), from only three models, and every interval spans the grand mean.
The direction of these contrasts is stable across error families but the magnitude is not: under a Gaussian family the judgement separation is larger and the agent-based separation vanishes.
Recorded as a supplementary sensitivity; including or excluding the Hub baseline makes no material difference.

New `R/utils-effects.R` replaces `gammit::extract_ranef()`, which cannot handle a factor-by-factor random effect.
It reads only the last variable name of an interaction and looks up that factor's levels, so it collects 5 labels for a 10-coefficient term and fails, taking down extraction for every term in the fit.
The replacement rebuilds each smooth's design matrix from the formula mgcv stores on the smooth object, mapping labels to coefficients exactly without assuming an ordering.
Validated against gammit on a no-interaction fit: identical on every column to the last decimal.

Brought the central interpretive point out through the text, in the abstract, results, methods and discussion.
Structural differences pointed in opposite directions for cases and deaths, so any term averaging over outcomes recovers close to zero: cell effects of ±0.04-0.12 average to ±0.001-0.045.
This explains both why a shared structure effect was always flat, in every specification tried, and why the crossed term carries signal.
In the discussion it is offered as a mechanism for null findings in earlier structure comparisons: a pooled null is consistent with either an absence of differences or with differences that offset across targets, and the two cannot be separated without letting the effect vary by target.
The text is explicit that this demonstrates the mechanism rather than establishing any particular contrast, since no per-outcome interval excludes the grand mean.
Confirmed the signal was not previously absorbed by `s(Model)`: individual-model effects are essentially unchanged by adding the interaction (correlation 0.995, largest change 0.049), and a per-model effect is constant across outcomes so cannot represent a within-model case/death difference for the 34 of 48 models forecasting both.

Documented why the epidemiological target stays a fixed effect.
The same aliasing applies as for the structure main effect, but only one of the two terms is penalised, so the unpenalised fixed effect takes the component common to all structures and the crossed term keeps only departures from it.
In the fitted model the crossed effects average to zero within each target to ~1e-13, so the whole deaths-versus-cases difference sits in the fixed coefficient (-1.03) and none leaks into the structure estimates (largest cell 0.12).
This is emergent rather than imposed: the smooth retains all ten coefficients, so no centring constraint was applied.

Discussion: corrected the claim that adjusted estimates "were no different from the overall average", which described a term since shown to be shrunk to nothing; they are imprecise rather than identical to the mean.
Added a paragraph identifying the structure-by-outcome interaction as the one specification choice that materially changed the results, against a model-based approach that is otherwise highly flexible and whose substantive conclusion proved robust to covariate selection, link function and error family.
Added a main-text pointer to the Gaussian sensitivity, with the detail kept in the supplement.

DAG (#162): the epidemiological outcome is added as a confounder rather than merely a covariate, since forecasters chose which outcomes to submit for and that choice is associated with structure.
Querying the updated diagram returns our exact covariate set as a minimal sufficient adjustment set for the direct effect, and returns no valid set for the total effect, because latent modeller strategy cannot be blocked.
This formally supports reporting a partial, direct association rather than a total effect.
The crossed term is effect modification, which a causal diagram does not encode, so it does not alter the adjustment set.

## Unreleased — Correct the documented manuscript render command

`CLAUDE.md`, `README.qmd`, `README.md`

`CLAUDE.md` and `README` both documented `quarto::quarto_render("report/manuscript.qmd")` as the way to render the manuscript alone.
That command has never worked.
`report/manuscript.qmd` includes its sections with project-root-relative paths (`/report/quarto/_abstract.qmd`), and rendering a single file directly makes Quarto treat that file's own directory as the root, so the path resolves to `report/report/quarto/_abstract.qmd` and the include fails.

The correct target is `quarto render index.qmd`, which renders the manuscript alone with `index.qmd` (at the repo root) as the top-level document.
`quarto render` still builds the full two-page site.
No source file changes: switching the includes to paths relative to `manuscript.qmd` does not help, because Quarto resolves relative includes against the top-level document rather than the file containing the directive, which then breaks the site build.

Also corrected stale paths in the same docs: `report/quarto/supplement/_supplement.qmd` no longer exists (the supplement is `report/supplement.qmd`, self-contained), and `manuscript.qmd` no longer includes the supplement.
## Unreleased — Model WIS with a Tweedie family (#159)

`R/analysis-model.R`, `R/sensitivity/check-family.R`, `report/quarto/_methods.qmd`, `report/quarto/_results.qmd`, `report/supplement.qmd`

The primary model used `gaussian(link = "log")`, which left deviance residuals with skew 5.8 and kurtosis 77.
Modelling `log(WIS)` directly would fix the residuals but loses propriety of the score, so the fix had to come from the error family instead.

Compared Gaussian, Gamma and Tweedie families on the joint specification, holding formula and data fixed.
Both scales now use `tw(link = "log")`, replacing `gaussian(log)` on the log scale and `Gamma(log)` on the natural scale.

On the log scale this is a large improvement: residual skew falls from 5.84 to 0.58, kurtosis from 77.5 to 9.2, and deviance explained rises from 0.286 to 0.380.
Gamma fits the same data almost identically (skew 0.52, deviance explained 0.378) but does not converge on either scale, which is the reason for preferring Tweedie.
The Tweedie power parameter is estimated at 1.99, the upper limit `mgcv` permits, so the fitted family is a Gamma in all but numerical behaviour.

This also resolves the natural-scale non-convergence recorded in the previous entry: that was a Gamma problem, not a scale problem.
On the natural scale the change fixes convergence but not the fit — residual skew is unchanged at 4.59, because natural-scale WIS is skewed beyond what any Tweedie can absorb.
Nothing in the rendered manuscript or supplement reads `output/natural/`, so this affects no reported result.

Several adjusted estimates moved materially under the new family, most notably the deaths-versus-cases contrast (ratio 0.17 to 0.38).
All substantive conclusions hold: no model structure differs from the grand mean, stable trends remain the most predictable, increasing trends the least, and Omicron BA.1 the hardest variant phase.
Delta's interval now excludes 1, where previously it did not.

Investigated whether the `1e-7` constant that `process-data.R` adds to every score was driving the skew, since 553 forecasts (0.27%) score exactly zero and the constant parks them 11 log-units below the next smallest value.
It was not: refitting with the constant removed and the exact zeros retained changes residual skew by 0.01.
`process-data.R` is therefore unchanged, and the result is recorded in the supplement as a negative finding.

Fixed `archive_diagnostics()`, which reassigned its accumulator and so returned the whole `fit-summary.csv` rather than the row just written.
Fixed a non-standard-evaluation trap: `tw()` deparses its `link` argument, so passing a variable sent the literal string `"family_link"`.

## Unreleased — Include the Hub baseline model; archive fit diagnostics per specification

`R/analysis-model.R`, `R/plot-model-flow.R`, `R/sensitivity/check-autocorrelation.R`, `R/sensitivity/check-link-robustness.R`, `report/quarto/_abstract.qmd`, `report/quarto/_methods.qmd`, `report/quarto/_results.qmd`, `report/quarto/_discussion.qmd`, `report/supplement.qmd`, `CLAUDE.md`

`EuroCOVIDhub-baseline` is now included in the analysis; only `EuroCOVIDhub-ensemble` remains excluded.
The two had been dropped together by a single `grepl("EuroCOVIDhub-")` filter, but they are not equivalent: the ensemble is a function of the contributed forecasts and would double-count them, whereas the baseline is an independently specified statistical model and belongs in the sample on the same terms as any other participant.
Narrowed the filter at every remaining site, and relabelled the flow-diagram exclusion step from "Not created by Hub" to "Not the Hub ensemble".

The sample grows from 47 to 48 models across 38 teams, with the statistical structure group going from 12 to 13 models.
Because the baseline submitted for every country in almost every week, the statistical group's share of forecasts rises to roughly 40%, so the previous claim that mechanistic, semi-mechanistic and statistical models each contributed about a third no longer holds and has been replaced.
Model counts, rater-disagreement counts, and per-structure forecast shares in the results text are now computed inline from the data rather than hardcoded, so they track future changes to the sample.
Added a sentence to the Discussion noting that the baseline anchors the statistical group towards the performance achievable without epidemiological structure.

`model_wis()` gains a `spec_label` argument. When supplied it writes an archived copy of the `appraise()` panel plus a row of fit statistics (family, link, formula, n, AIC, deviance explained, deviance-residual skew and kurtosis) to `output/diagnostics/`, upserted on (`spec_label`, `scale`).
The supplement still reads the stable `output/<scale>/plots/check_joint.png` path.
This exists so the model specifications planned next — a skew-tolerant error family, and a method-by-target interaction — can be compared against this fit rather than silently overwriting it.

Corrected `CLAUDE.md`, which pointed at `report/quarto/supplement/_supplement.qmd` and described root render wrappers that do not exist; the supplement is at `report/supplement.qmd` and `_quarto.yml` renders it directly.

Note: `R/sensitivity/check-autocorrelation.R` sources `R/sensitivity/model-logresp.R`, deleted in the change below, so it does not currently run. Its filter was narrowed for consistency but the script needs rebasing onto another residual source before it is usable again.

## Unreleased — Reorganise supplement; drop double-log and log-response sensitivity arms

`report/quarto/supplement/_supplement.qmd`, `R/analysis-model.R`, `R/sensitivity/model-logresp.R`, `R/plot-model-flow.R`, `CLAUDE.md`

Presentation and repository cleanup; the primary model and its conclusions are unchanged.

Reorganised the supplement so each alternative model specification is reported in a consistent, comparable structure (covariate selection, fitting, diagnostics).
Dropped the double-log-transformed fit and its supplementary section: an additional log transform on the outcome (LWIS) violates propriety of the score, so it is no longer presented.
Removed the log-response reparameterisation arm — deleted `R/sensitivity/model-logresp.R` and its generated artifacts under `output/log-resp/` — as it is no longer referenced by the rendered manuscript.

`analysis-model.R` now stores the fitted `data` in `results`, so the supplement can plot the outcome (LWIS) distribution directly from the saved fit.
Corrected the flowchart export path in `plot-model-flow.R` to `output/flowchart.png`, the location the supplement reads via `include_graphics()`.
Moved stale planning docs and notebooks into `attic/`, removed `report/notebook.qmd`, and updated `CLAUDE.md` Project Structure to match the current tree.

## Unreleased — Fix population normalisation in scoring and regenerate scores

`R/process-score.R`, `data/scores-raw-case.csv`, `data/scores-raw-death.csv`

Fixed a column-name bug in `process-score.R`: the per-100k normalisation referenced a `pop` column, but `populations.csv` supplies `population` (renamed by `download_pop()`), so the script errored and had not run since the normalisation was added (commit `aca4fa7`, April 2026).
As a result the committed `scores-raw-*.csv` were stale — last generated December 2025, before normalisation — holding WIS computed on raw counts rather than incidence per 100,000.
Every downstream consumer (`process-data.R` reads these CSVs directly; then the GAMM in `analysis-model.R`, descriptive tables, and all manuscript figures) had therefore been fitting on un-normalised scores, which carry the population-size signal the normalisation exists to remove.
Renamed `population` to `pop` on read and regenerated both score files; they now hold per-100k-normalised WIS matching the current code.
Verified the manual log path (`log(pmax(prediction, 0) + 1)`) is numerically identical to the native `scoringutils::transform_forecasts(log_shift, offset = 1)` on these data (no negative predictions, so the `pmax` clamp never fires).

## Unreleased — Publish manuscript to GitHub Pages

`.github/workflows/render-report.yaml`

Reworked the render workflow to publish the rendered HTML manuscript to a GitHub Pages site instead of opening a no-op pull request.
Previously the workflow rendered `report/manuscript.qmd` (which is `format: html`) but tried to commit `report/manuscript.pdf` — a file that is never produced — and had no Pages deploy step.
The render now uses the Quarto CLI (via `quarto-dev/quarto-actions/setup`) rather than `quarto::render()` (the R `quarto` package is not in `renv.lock`), assembles a `_site/` with `index.html`, and deploys via `actions/upload-pages-artifact` + `actions/deploy-pages`.

Split the output into a two-page Quarto website (`_quarto.yml` at the repo root): the manuscript is the landing page (`index.qmd`) and the supplement is a separate page (`supplement.qmd`) reached via a navbar, replacing the single long page that inlined the supplement.
Both are thin wrappers that `{{< include >}}` the existing `report/` content (`report/manuscript.qmd` and the self-contained `report/quarto/supplement/_supplement.qmd`).
The project sits at the repo root so `here()` continues to anchor there; the workflow now runs `quarto render` for the whole project and uploads the generated `_site/`.

*Requires one-time manual setup:* GitHub → Settings → Pages → Source = "GitHub Actions".

## Unreleased — Joint-target refactor (PR #153)

The analysis previously fit two separate models, one for cases and one for deaths.
This refactor replaces them with a single joint model carrying the epidemiological target as a fixed effect, and then works through the consequences: how effects are reported, what diagnostics back them up, and how the manuscript is assembled.

**The substantive conclusion is unchanged.**
No structural approach — mechanistic or statistical, single-country or multi-country — systematically outperformed the others once predictive difficulty was adjusted for.
Every scale, link, and response variation tested below preserves that result.

### 1. One joint model instead of two stratified fits

`R/analysis-model.R`

*Why:* separate `bam()` fits for cases and deaths gave no direct deaths-vs-cases contrast, forced a facet through every downstream plot and table, and estimated each covariate effect twice on half the data.

| Change | Detail |
|---|---|
| Joint fit | `epi_target` is now a fixed parametric factor in one model over the full dataset, giving a direct Deaths-vs-Cases contrast |
| Shared formula | `m.formula_joint` hoisted to file scope, so the sensitivity arms fit an identical specification rather than a hand-copied one |
| Missing scores | Explicit `filter(!is.na(wis))` — `bam` had been dropping 260 unscored rows silently. Primary effect estimates verified unchanged (max absolute difference 0) |
| Family and link | New `family_link` argument; the log scale fits `gaussian(link)`, the natural scale `Gamma(link)` |
| Outputs | Reorganised into scale-named subdirectories: `output/log/`, `output/log-resp/`, `output/natural/`, each holding `results.rds`, `fit_obs.rds`, and `plots/` |

Downstream extraction, plots, tables, and prose all collapse to the single fit.

### 2. Main text reports performance ratios, not log coefficients

`R/plot-model-results.R`, `R/analysis-descriptive.R`, `report/quarto/_results.qmd`, supplement

*Why:* raw log-WIS coefficients are uninterpretable to an epidemiological audience.
The multiplicative ratio — 1 = the grand-mean model, below 1 = better than average — is the natural quantity and matches the risk-ratio convention readers already hold.

- Figures 2 and 3 now plot `exp(value)` with exponentiated confidence bounds, a reference line at 1.0, and a log-scaled y-axis labelled "Performance ratio (vs average model)".
- Table 2 drops its two raw log-scale columns and shows unadjusted and adjusted ratios only.
- The raw log-scale coefficients move to a supplement table, so nothing is lost for reviewers who want them.

### 3. New diagnostics and sensitivity arms

`R/sensitivity/` (new directory)

*Why:* the primary model uses `gaussian(link = "log")` on the raw WIS.
That models the score mean multiplicatively but assumes Gaussian errors on a right-skewed scale, leaving heavily skewed residuals (skew ≈ 5.5, kurtosis ≈ 62).
The question is whether that assumption bends the conclusions.
It does not.

| Check | Script | Finding |
|---|---|---|
| Log-response arm | `model-logresp.R` | Refits the joint model on `log(WIS)` with an identity link. Residual skew improves from ≈ 5.5 to ≈ −0.8. Focal effects correlate ≈ 0.96 with the primary fit; Method and CountryTargets effects are ≈ 0 under both. Trend and Variant magnitudes attenuate on this scale — reported honestly rather than buried. |
| Temporal autocorrelation | `check-autocorrelation.R` | Serial autocorrelation is modest and short-lived: median lag-1 residual ACF ≈ 0.33, ~0 by lags 3–4 across 3,353 series. Dependence is stronger *across horizons sharing a forecast origin* (residual r ≈ 0.39–0.76). Treated as a diagnostic only — no autoregressive structure added, and standard errors are read as a lower bound. An origin-level random effect would absorb the correlation but is collinear with the within-origin trend, variant, incidence, and location terms, so the correction belongs on the standard errors, not the model structure. |
| Link robustness | `check-link-robustness.R` | The log-scale response already sits on a log scale, and the production model applies a second log link. An identity-link refit gives near-identical Method and CountryTargets effects. |
| Model building | `model-building.qmd` | Notebook documenting the specifications tried and why the production one was chosen. |

Supporting additions: `plot_fit_obs()` observed-vs-fitted helper, and `fit_obs.rds` saved per scale with a row-alignment guard.

### 4. Figure and table code rewritten

`R/analysis-descriptive.R` (~410 lines changed)

*Why:* the joint fit removed the per-target facet that most descriptive figures were built around, and Table 1 needed model-composition columns.

- Added: `table_composition()`, `plot_error_vs_obs()`, `print_table2()`.
- Removed: `plot_over_time()`, `plot_ridges()`, `data_plot()`, `trends_plot()`, `table_metadata()`.

### 5. Manuscript restructured

`report/`

*Why:* the narrative needed a single organising frame, and the citations were plain-text links rather than real references.

- **Reframed** around the distinction between the *forecast-generating process* (modeller choices) and the *target-generating process* (epidemic dynamics, surveillance, data revisions).
  We adjust for the latter to isolate the former.
  "Controlled direct effect" is replaced throughout by "adjusted partial association", which is what the model actually estimates.
  The headline result is restated as overlapping confidence intervals around the grand mean: no single structural approach dominated.
- **Retitled**, render format switched from PDF to HTML, and the prose split into per-section files under `report/quarto/` (`_abstract`, `_background`, `_methods`, `_results`, `_discussion`).
- **Real bibliography**: `report/references.bib` (30 entries) plus a PLOS Computational Biology CSL; 28 in-text citations converted to `[@key]`; the approaches table converted to a native Quarto pipe table so its citations render (and one kableExtra dependency drops out of the main text).
- **Supplement now evaluates.** It had `eval=FALSE` set globally, so every chunk displayed code and produced no output — which had been masking three latent errors in chunks that had never run. With evaluation on and those errors fixed, the supplement gains sections on model diagnostics, natural-scale results, the log-response sensitivity arm, and temporal autocorrelation.

### 6. Repository hygiene

- **Diagnostic plots are PNG, not PDF.** `appraise()` plots ~150k residuals; as vector PDF that was ~20MB per scale, which was bloating the repo. They are now written at 300dpi PNG (~0.3MB, no loss of legibility), and `/output/**/plots/*.pdf` is gitignored so the vector versions cannot come back. The PNGs stay tracked because the supplement embeds them.
- **Rendered build artefacts untracked**: `README.html`, `README_files/`, `report/manuscript.html`, `report/manuscript_files/`. `README.Rmd` became `README.qmd`.
- **New directories**: `attic/` (parked scripts kept for reference), `planning/` (design notes, including an assessment of porting the GAMM to brms/Stan — verdict: an easy formula translation but expensive to run and not warranted), and `submission/first/` (archived first submission).

### Reproducing the analysis

Unchanged in shape, but note that the model must be fit before the manuscript is rendered:

```r
source(here("R", "process-score.R"))    # score forecasts
source(here("R", "process-data.R"))     # join scores to covariates
source(here("R", "analysis-model.R"))   # fit the joint GAMM; writes output/
quarto::quarto_render("report/manuscript.qmd")
```

*Supersedes `Plan.md`, whose dated entries are folded into the sections above.*
