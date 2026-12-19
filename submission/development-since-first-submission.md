# Development since the first submission

Update for co-authors, 18 December 2026.

- We submimtted a medRxiv preprint [10.1101/2025.04.10.25325611](https://doi.org/10.1101/2025.04.10.25325611), April 2025 (commit `d89f813`), submitted to PLOS Computational Biology as PCOMPBIOL-D-25-00717.
- Current: Read online at <https://epiforecasts.io/eval-by-method/> (manuscript and supplement), or as `submission/pdf/manuscript-full.pdf`.
- Resubmission: the revision deadline passed, so we resubmit as a new submission at the editor's invitation, referring to the previous reviews (archived in `submission/first/`).
- Fuller records: `NEWS.md` (change log), GitHub issues.

## What we need from you

- By [date]: read the manuscript (site or PDF or word doc).
- Check your name, affiliation, contribution and funding statement.
- Comment on the framing and conclusion: comparing Hub models is an observational study and needs adjustment for varying difficulty across targets, to account for selection bias from forecaster participation.
- Please comment by opening a GitHub issue (ideal) or by tracked changes in the Word version (also good), or by PDF comment or email if easier.

## Current approach in brief

- Question: does model structure affect forecast performance, once we adjust for differences in the targets each model chose to forecast?
- Framing: teams choose whether, when and what to forecast, so comparing Hub models is an observational study with selection. Analysing only submitted forecasts links a model's structure to the difficulty of its targets (as case mix does in comparing hospitals).
- Data: European COVID-19 Forecast Hub, 8 March 2021 to 10 March 2023; 48 models, 32 countries, 207,905 forecasts (105,106 cases, 102,799 deaths). Hub ensemble excluded.
- Score: weighted interval score after normalising to incidence per 100,000 and log-transforming (LWIS). Natural-scale WIS in the Supplement.
- Exposure: model structure (statistical, semi-mechanistic, mechanistic, agent-based, judgement). Classified by at least two of four authors; a language model as a blinded extra rater agreed with the majority for 44 of 48 models.
- Model: one GAMM (Tweedie, log link, `mgcv`) for both outcomes.

| Term | Type | Why |
| --- | --- | --- |
| Structure by outcome | Fixed, sum-to-zero | Exposure; a structure can do better for one outcome than the other |
| Outcome (cases, deaths) | Fixed | Deaths scored lower |
| Model by outcome | Random | Models nested within structure; intervals reflect number of models, not forecasts |
| Horizon | Shared smooth + penalised per-model deviation | Uncertainty grows with horizon, at different rates by model |
| Country | Random | Persistent differences between countries |
| Forecast week by outcome | Random | Structures forecast at different times |
| Variant phase | Random | Dominant variant changes difficulty |
| Incidence per 100,000, growth | Smooth, by outcome | Epidemic level and recent growth change difficulty |

- Covariates measured in the week ending 8 days before the forecast date: what forecasters could know.
- Reported: each structure's ratio of expected LWIS against the unweighted average of the five; change in model rankings before and after adjustment (Kendall's tau).
- Sensitivity analyses: natural scale; excluding data anomalies; excluding low counts; Gamma family; covariates at the target week; each earlier covariate choice reversed; structure as a random effect; per-model horizon curves.

## Findings: medRxiv and now

| | medRxiv (April 2025) | Now |
| --- | --- | --- |
| Title | The influence of model structure and geographic specificity on predictive accuracy among European COVID-19 forecasts | Accounting for selection effects when learning from multi-model forecast evaluation |
| Main contribution | Which model structures forecast better | How to compare models when forecasters choose their own targets; structure is the worked example |
| Sample | 181,851 forecasts, 47 models | 207,905 forecasts, 48 models |
| Model structure | Little systematic difference after adjustment | Semi-mechanistic 24% worse than average, 1.24 (1.08 to 1.42); other four 0.89 to 1.03, all intervals spanning 1 |
| Effect of adjustment | Unadjusted differences shrank | Statistical 1.18 unadjusted to 1.00 adjusted; judgement 0.74 to 0.89; agent-based 0.86 to 0.89 |
| Single vs multi-country | Single-country models slightly better | Descriptive only, not adjusted for (defined by which targets a model chose) |
| Other drivers | Not emphasised | Horizon, country and forecast week associated with LWIS more than structure |
| Individual models | Large unexplained variation | Still large; rankings change after adjustment, Kendall's tau 0.23 |
| Conclusion | Encourage and document methodological diversity | Design Hubs to answer why models perform well; meanwhile analyse Hub comparisons as observational studies |

Structure ratios, adjusted (95% CI) and unadjusted:

| Structure | Unadjusted | Adjusted |
| --- | --- | --- |
| Statistical | 1.18 | 1.00 (0.87 to 1.14) |
| Semi-mechanistic | 1.22 | 1.24 (1.08 to 1.42) |
| Mechanistic | 1.09 | 1.03 (0.91 to 1.16) |
| Agent-based | 0.86 | 0.89 (0.71 to 1.11) |
| Judgement | 0.74 | 0.89 (0.72 to 1.09) |

- Unadjusted intervals omitted: they treat forecasts as independent, so are far too narrow.
- Semi-mechanistic result holds on the natural scale, 1.36 (1.15 to 1.61), and excluding anomalies or low counts or using target-week covariates (1.23 to 1.25).
- As a random effect, every structure shrinks to about 1 (semi-mechanistic 1.06, 0.97 to 1.15).
- The semi-mechanistic effect is uneven: 5 of 12 models have ratios above 1.5. Raters also disagreed most on this category.

<!-- Kath: one sentence on how to read the change in the structure result. -->

## What changed, and why

| Area | medRxiv | Now | Why |
| --- | --- | --- | --- |
| Framing | Empirical: which structures do better | Methodological: comparing self-selected forecasts as an observational study | Reviewer 1 (comments 1.9, 1.18); a null on structure was not informative without the design argument |
| Geographic specificity | Co-headline exposure, adjusted for | Descriptive only | Defined by which targets a model chose, so a result of selection; constant within model, so the model term absorbs it (adjusted ratio 1.00) |
| Number of fits | Two, stratified by outcome | One joint fit | Direct deaths-vs-cases contrast; each covariate estimated once on all data |
| Error family | Gaussian, log link | Tweedie, log link | LWIS is non-negative, has exact zeros, and its spread grows with its mean; Gaussian residuals heavily skewed (reviewer 1.14). Gamma has no support at zero |
| Zero scores | Shifted by +1e-7 | Kept as exact zeros | Tweedie supports zeros; the shift put 555 forecasts far below all others |
| Structure term | Random effect | Fixed effect, structure by outcome, sum-to-zero | Five structures were defined before classifying models, not sampled; with five levels the between-structure variance is poorly estimated (near zero), so random-effect intervals were too narrow |
| Structure by outcome | One effect per structure | One per structure and outcome; pooled as the equal average | Opposite effects on cases and deaths would average to zero |
| Individual models | Random effect per model, plus a horizon curve per model | Random effect per model and outcome, plus each model's penalised deviation from a shared horizon curve | Without it, one model's case-death difference was credited to its whole structure (#218) |
| Time and place | Country random effect plus smooth over time per country, k = 40 | Country, variant phase, and forecast week by outcome (random effects) | Reviewer 1.6: time spline absorbed signal without explaining it. Forecast week added because structures forecast at different times |
| Covariate timing | Target week (uses the observed outcome) | Week ending 8 days before forecast date | Conditioning on the observed outcome breaks propriety (forecaster's dilemma, #187); the extra week allows for reporting delay |
| Epidemic trend | Categorical (±5% rule) | Continuous growth over two weeks, smooth by outcome | Keeps information; growth acts in opposite directions for cases and deaths (#201) |
| Incidence covariate | Raw counts | Per 100,000, log(x + 1) | Raw counts mixed epidemic intensity with country size; now same units as the score |
| Horizon | Separate unpenalised curve per model (intended as sum-to-zero deviations, but `mgcv` ignores that basis with `by`) | Shared curve plus penalised per-model deviations | Earlier term did not do what was intended; models forecasting few horizons (8 of 48) now borrow from the shared curve |
| Rank comparison | Not in main text | Kendall's tau, ranks including the structure effect | Tau reads as share of model pairs ordered the same way minus share reversed; 0 means unrelated |
| Classification check | Human raters only | Plus a blinded language-model rater | Reliability check with no gold standard (reviewer 3.3) |
| Model checks | QQ plot in Supplement | Quantile residuals, basis size, concurvity, residual clustering, in Results and Supplement | Reviewer 1.14; internal review (#188) |
| Sensitivity | None | Eight refits (see above) | Show which choices matter; each earlier covariate choice reversed in turn |
| Scoring bug | Forecasts with a missing covariate dropped during scoring | Every forecast with an observed value scored | `scoringutils` drops rows with any NA, including covariates (#197) |
| Manuscript | Single document | Sections in `report/quarto/`, rendered site, Discussion restructured, DAG in Methods | Reviewer 1.1, 1.2; internal review |

## Open before resubmission

- Author Summary: none in the current manuscript; PLOS requires one (reviewer 3.1 asked to reword it).
- Abstract about 390 words; PLOS limit 300.
- Figures as .tif or .eps (#135).
- Model equation vs `mgcv` formula check (#193).
- Supplement: blinded language-model classification section is still a sentence plan.
- Citations on effective sample size moved to the follow-up paper (#154).
- Cover letter and response to reviewers, from Appendix A.

<!-- Kath: add anything else, e.g. target submission date. -->

## Appendix A: reviewer comments

Status checked against the current text, not the tracker (`submission/Revision_reviews-response.md`).

| ID | Comment | Status | Where |
| --- | --- | --- | --- |
| 1.1 | Results prose repetitive | Addressed | Prose cut; Results subheadings |
| 1.2 | Use figures, tables, subheadings | Addressed | Results and Methods subheadings |
| 1.3 | Methods should set up Results | Addressed | Study design states aim; Results follows Methods order |
| 1.4 | GAMM formula in main text | Addressed | Methods equation |
| 1.5 | Standardise terminology | Addressed | LWIS, structure, covariate used throughout |
| 1.6 | Location-by-time effect uninformative; use variant phases | Addressed | Variant phase and forecast week replace the time spline |
| 1.7 | Why smoothing splines? | Partly | Only incidence, growth and horizon are smooth; not explicitly justified |
| 1.8 | Model effects should nest within structure | Addressed | Model by outcome nested within structure by outcome (Methods) |
| 1.9 | Adjustment is needed to compare at all | Addressed | Background, Methods DAG |
| 1.10 | Sub-national targets? Population size among single-country models? | Outstanding | No sub-national targets; not stated. Population size not analysed |
| 1.11 | Why WIS over CRPS? | Addressed, brief | Methods: WIS generalises CRPS for quantile forecasts |
| 1.12 | State data are counts | Addressed, brief | Methods: incident weekly counts |
| 1.13 | Why a log link? | Addressed | Methods: models expected LWIS, keeps propriety |
| 1.14 | QQ plot dispersion off | Addressed | Tweedie family; model checks in Results |
| 1.15 | Abstract vague on structure | Addressed | Abstract names the five structures |
| 1.16 | Models are built for different purposes | Outstanding | Dropped in rewrites; could add one sentence to Background |
| 1.17 | Specificity is not number of countries | No longer applicable | Single vs multi-country is descriptive only |
| 1.18 | Matched comparison needs no adjustment | Addressed | Background: Hub pairwise comparisons as matching, limited to shared targets |
| 1.19 | Call "Other" judgement | Addressed | "Judgement" throughout |
| 1.20 | R and package versions | Addressed | Methods, inline from session |
| 1.21 | Table 1 columns | Addressed | Table rebuilt |
| 1.22 | Figure 1 could mislead | No longer applicable | Replaced by Figure 4: raw, adjusted and per-model panels together |
| 1.23 | Panel colours; drop panel C | No longer applicable | Figure replaced |
| 1.24 | Highlight ensembling | Partly | Background sentence; ensemble curves and relative WIS in Supplement |
| 1.25 | Multi-country models may be poorly calibrated per country | No longer applicable | Single vs multi-country not an exposure |
| 1.26 | Value of real-time then retrospective evaluation | Addressed | Discussion: data revisions |
| 1.27 | 4-week, WIS focus is a strength | Partly | Discussion states scope; not framed as a strength |
| 1.28 | Variant phases | Addressed | Variant phase covariate |
| 2.1 | Model in main text | Addressed | As 1.4 |
| 2.2 | How was adjustment done? | Addressed | Methods: unadjusted and adjusted models |
| 2.3 | Figure 3 poorly described | Addressed | Figure replaced, captions rewritten |
| 2.4 | Improve the model | Addressed | Respecified (see change table); sensitivity analyses |
| 2.5 | Include the ensemble | Declined, with reasons | Ensemble combines the models compared; shown in Supplement only |
| 3.1 | Reword Author Summary | Outstanding | No Author Summary yet |
| 3.2 | Who classified what | Addressed | Methods: classification procedure |
| 3.3 | Where classifiers disagreed | Addressed | Results; per-model votes and language-model rater in Supplement |
| 3.4 | Natural-scale results | Addressed | Supplement table of natural-scale structure effects |
| 3.5 | Did multi-country models fit countries jointly? | Outstanding | Not stated; metadata does not record it |
| 3.6 | What should Hub metadata improve? | Addressed | Discussion: structured metadata, updated as models change |
| Ed.1 | Editable source file | At submission | Word render exists (`submission/pdf/manuscript-full.docx`) |
| Ed.2 | Figures as .tif or .eps | Outstanding | #135 |
| Ed.3 | Figures S4, S5 | Addressed | Supplement restructured |

Outstanding: 1.10, 1.16, 3.1, 3.5, Ed.2.

## Appendix B: specifications tried and dropped

| Specification | Outcome |
| --- | --- |
| Two fits stratified by outcome | Replaced by one joint fit |
| Gaussian family | Dropped: skewed residuals, no exact zeros. No longer reported |
| Gamma family | Sensitivity analysis; needs a constant added to every score, displacing exact zeros |
| Tweedie with +1e-7 shift | Shift was not the cause of misfit; dropped |
| Log-transformed score as the response | Rejected: modelling log(score) loses propriety |
| Structure main effect only | Replaced by structure by outcome |
| Structure as a random effect | Sensitivity analysis: shrinks every structure to about 1 |
| No model-by-outcome term | Sensitivity analysis (earlier primary) |
| Single vs multi-country adjusted | Sensitivity analysis; dropped from primary |
| Categorical trend in place of growth | Sensitivity analysis |
| No variant phase | Sensitivity analysis |
| Growth windows 1 to 4 weeks | Two weeks chosen on observed data only, before refitting |
| Growth by incidence interaction | Explored; not adopted |
| k = 20 for incidence and growth | Same estimates, wigglier curves; kept k = 10 |
| Covariates at the target week | Sensitivity analysis (forecaster's dilemma) |
| Separate horizon curve per model | Sensitivity analysis |
| Unpenalised per-model horizon deviations | Dropped: leaves structure unidentified |
| Model nested in structure as a separate branch | Superseded by model-by-outcome term |
| Smooth over time per country | Replaced by forecast week and variant phase |
| Bayesian refit (brms/Stan) | Not pursued: run time, and `mgcv` terms do not map cleanly |

Further work, not in this paper:

- Design argument (how Hubs should be designed for comparison), moved to a separate paper (#174).
- Simulation study: recovering a known structure effect under uneven participation.
- Inverse probability weighting for selection into targets.
- Port to the US COVID-19 Forecast Hub (about 80 US models already classified).
- Data revisions as a target feature.
