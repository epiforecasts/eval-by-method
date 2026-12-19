# Alternative B: restructured draft

Title: Adjusting for target difficulty in forecast evaluation: model structure in European COVID-19 forecasts

<!-- Free restructure around one spine: Hub data are an observational cohort with case mix; adjust for the target before comparing methods. [companion] marks where to cite the design paper. Inline R uses objects the current text already defines. -->

## Abstract

Improving forecasting methods depends on knowing which methodological choices change predictive accuracy.
Forecast Hubs collect predictions from many modelling teams in a standardised format, setting up an observational cohort for this comparison.
However, teams choose which of many targets to forecast, and these targets differ in their intrinsic forecast difficulty.
This creates selection bias when comparing methods by their average scores across targets.
We propose a regression model that adjusts for features of the forecast and its target together, and use it to estimate the effect of five forecasting model structures.

We evaluated 48 models' forecasts of weekly COVID-19 cases and deaths from over two years across 32 European countries.
We scored against observed data with the weighted interval score of log-transformed values (LWIS).
We classified each model by structure (agent-based, mechanistic, semi-mechanistic, statistical, or human judgement), and estimated the effect of model structure in a generalised additive mixed model.
We adjusted for the epidemiological outcome, its level and recent growth, the dominant pathogen variant, the country, the forecast week and horizon, and differences between individual models.

We found performance was associated more with features of the forecast target, such as its horizon, country and forecast week, than with model structure.
Adjustment removed the disadvantage of statistical models (LWIS ratio 1.18 before adjustment, 1.00 after) and weakened the advantage of judgement and agent-based models.
After adjustment, only semi-mechanistic models were clearly different from the average of the five model structures, with poorer performance in our sample (ratio 1.24, 95% CI 1.08 to 1.42); the other four had ratios of 0.89 to 1.03, all intervals spanning 1.
Our approach could not explain substantial remaining variation between individual models.

Forecast Hubs show variation in epidemiological forecast performance, but without clearer recording of forecasting methods, current Hub data do not record sufficient data on individual forecasting methods to learn about shared methodological choices.
Unless Hubs are designed for this comparison, comparing methods across many forecast targets needs the methods used for other high-dimensional observational data, such as adjustment for selection and models for clustered data, which are not yet widely used in infectious disease forecast evaluation.
By better accounting for varying epidemiological conditions, comparative evaluation can give forecasters more accurate feedback to improve their methods.

## Background

Improving forecasting methods depends on knowing which methodological choices change predictive accuracy.
This requires forecasts from a sufficient sample of methods under varying conditions, evaluated consistently against observed data [@gneiting2007; @hyndman2020].
Recent investment in infectious disease modelling has focused on collaborative forecast Hubs, which collate real-time predictions from many modelling teams for pre-specified targets in a standardised format [@rivers2019; @reich2022].
This creates a potential source of data for comparing forecasting methods [@pollett2020; @bracher2021; @kim2026].
However, Hubs balance the interests of many stakeholders, and teams choose whether to take part and which targets to forecast, so a Hub holds a self-selected "ensemble of opportunity" [@tebaldi2007]: an observational cohort rather than a designed sample of methods.

This is challenging as epidemiological targets inherently differ in how hard they are to predict [@white2025].
Forecasts appear more accurate for stable dynamics [@bracher2022], larger populations [@lopez2024], timely and accurate surveillance [@reich2019; @holcomb2023], with leading indicators [@delvalle2018], at shorter horizons [@cramer2022; @sherratt2023], and for targets defined with virological data [@fiandrino2026].
Current evaluations typically compare models' mean or relative scores across all the targets they forecast [@cramer2022; @johnson2026].
When each team forecasts a different set of targets, summarising a score across a method reflects both its own performance and the difficulty of the targets it was used for.
This is analogous to a "case mix" problem (for example, comparing health outcomes between general or specialist hospitals, each only accepting patients of a particular severity).
In a collaborative forecast setting, a team that reviews each forecast may skip weeks with poor data, while another submits regardless.

One route is to design Hubs so that comparisons are not confounded [companion].
With data as collected, comparing methods across many self-selected targets is a high-dimensional observational inference problem.
One option is to compare only forecasts of the same target, but this loses forecasts from teams that did not forecast it.
Stratifying by target instead needs many forecasts in each stratum [@greenland2016].
Alternatively, forecast Hubs use a form of matching, comparing models pairwise on the targets they share and scaling to a common baseline model, and often evaluate only models that forecast a minimum share of targets [@cramer2022; @bosse2022; @johnson2026].
This ranks individual models, but gives one score per model.
It cannot estimate the effect of a choice shared by several models, such as model structure, with uncertainty that depends on the number of models rather than the number of forecasts, since many forecasts do not guarantee a diverse sample of methods [@heffner1996pseudoreplication].
Some evaluations have used regression to adjust comparisons of model types for location and week [@mcgowan2019; @johansson2019].
Other methods for observational data, such as adjustment for selection on measured features [@hernan2020] and models for clustered and longitudinal data [@mcnamee2005; @kahlert2017], are not widely used in forecast evaluation.

Model structure is the first choice in the forecasting process, and in multi-model Hubs often the only methodological feature that can be identified for every model.
Forecasting models range from data-driven statistical models to mechanistic models encoding explicit hypotheses about transmission, or a semi-mechanistic blend [@woolhouse2011; @dattner2018].
While combined ensembles of many models consistently perform well [@sherratt2023; @cramer2022; @reich2019accuracy; @becker2026], evidence on performance between structures is mixed.
Some evaluations found statistical approaches more accurate than mechanistic for some targets or seasons [@delvalle2018; @mcgowan2019; @johansson2019; @hines2026], and others found no meaningful difference [@viboud2018; @reich2019; @mathis2024].
Here, we apply these methods, proposing a regression model that adjusts for features of the forecast and its target together, using all available forecasts.
We use it to estimate the effect of model structure on forecasts from 48 models of weekly COVID-19 cases and deaths across 32 European countries over two years, and to show what adjustment changes.

## Methods

<!-- L3 replaced: -->
We aimed to estimate the effect of model structure on the performance of COVID-19 forecasts among European countries, accounting for the targets each team chose to forecast.

<!-- L128-L130 and L134-L139 (fixed vs random justification) move to report/quarto/supplement/_model.qmd; L132 stays. In their place: -->
We specified model structure as a fixed effect, because we defined the five structures a priori before allocating models to them, and because the variance between so few groups is poorly estimated as a random effect [@gelman2006; @oberpriller2022].
We report the random-effect version in the Supplement.

## Results

<!-- Order: 1 Selection into the forecast set; 2 Epidemic context of forecast performance (moved up, matching the title and abstract); 3 Effect of model structure; 4 Remaining between-model variation; 5 Model diagnostics and sensitivity. -->
<!-- Epidemic context opens with its current first sentence, then the two term-spread sentences moved from Remaining between-model variation (horizon varied most; individual models about as much as countries and about twice as much as structures), which give the evidence for it. -->
<!-- Remaining between-model variation: with the spread sentences gone, "Nonetheless, adjustment reduced the range..." follows its first sentence again. -->
<!-- Effect of model structure: the two sentences defining the ratio ("The adjusted ratio is...", "This multiplies...") come after the first ratio; Methods already defines it, so cut them or move them before the first number. -->
<!-- Applied to _results.qmd: sections reordered, spread sentences moved, ratio definitions cut, diagnostics sentence names the covariate choices (Kaitlyn comment 70). -->

## Discussion

Across 48 models forecasting COVID-19 in Europe, differences in performance were associated more with the forecast target than with model structure.
Teams chose which targets to forecast, so we treated their scores as observational data: we set out how the forecasting process and the target together produce each score (@fig-dag), and adjusted by regression for features of the target measured before the forecast date.
Adjustment removed the disadvantage of statistical models and weakened the advantage of judgement and agent-based models, leaving only semi-mechanistic models distinguishable from the average (`r semi_pct`% higher LWIS).
Substantial differences between individual models remained unexplained.

Past evaluations have suggested either little consistent difference between model structures [@viboud2018; @reich2019; @mathis2024; @hines2026], or an advantage for statistical models for some targets and seasons [@delvalle2018; @mcgowan2019; @johansson2019; @hines2026].
Our comparison did not show a statistical advantage, before or after adjustment, and semi-mechanistic models were worse than average with and without it.
This does not rule out an effect of model structure, as our sample held few models of each structure (three each of agent-based and judgement models) [@johansson2019].
The larger role of the target is consistent with evidence that some pathogens and seasons are harder to forecast than others [@white2025; @bay2026], and that predictability is limited around epidemic turning points [@castro2020; @scarpino2019].
Models with diverse structures share systematic errors during epidemic growth and around peaks, while the size of those errors varies between individual models [@qin2026], consistent with the large differences we found between individual models.

<!-- Rank correlations (mean score, relative skill) now stay in Results only, matching the abstract. -->
Forecast Hubs rank individual models by relative skill, comparing scores pairwise on shared targets and scaling them to a baseline model [@cramer2022; @bosse2022].
Where models do not share targets, pairwise comparison implicitly estimates how a model would have performed on targets it did not forecast, so these rankings depend on the choice of baseline [@bosse2022; @stapper].
Pairwise comparison also gives one score per model, so it cannot separate a method from the models that use it.
Estimating the effect of a choice shared by several models, such as structure, needs a model of how the forecasting process and the target each contribute to the score, with uncertainty set by the number of models in each group.
We have not seen evaluations that treat teams' choice of targets as a selection bias within this estimation.
Adjustment could also sit inside the score, through transformation [@bosse2023] or threshold weighting [@lerch2017], rather than after scoring as here.

Adjustment addresses selection only as far as the forecast week and the measured target features capture differences in difficulty.
We could not observe why teams joined, paused, or stopped.
For example, all human judgement models stopped forecasting before the Omicron variant phases (@fig-participation-time), so part of their unadjusted advantage may reflect when they took part rather than how they forecast: their ratio moved from `r ratio_pt("Unadjusted", "Judgement")` to `r ratio_pt("Adjusted", "Judgement")`, with an interval spanning 1.
If teams stopped submitting after poor performance, or paused when they expected targets to be difficult [@mcgowan2019; @gozzi2026], the remaining forecasts would overstate their structure's performance.
If teams chose targets for their expected difficulty, and this differed by model structure, difficulty would confound the effect of model structure (confounding by indication).
Unobserved team characteristics, such as capacity or experience, may also affect both the choice of model structure and performance.
The model-specific terms absorb stable differences between models, but not those correlated with structure.

Most variation lay between individual models rather than between model structures.
This may partly reflect our coarse categories, each covering a range of modelling assumptions and implementations.
Raters disagreed on the classification of most semi-mechanistic models (`r n_semi_mech_disagree` of `r n_by_method[["Semi-mechanistic"]]`), the structure that differed from average, and that difference was uneven: five of the 12 had ratios above 1.5, and the other seven ranged from `r semi_rest`.
Hub metadata was limited to a brief voluntary description of methods, and we did not track changes to each model's methods over time.
Explaining why even estimates of a single quantity differ requires close analysis of each method's assumptions, data, and implementation [@brockhaus2023].

We measured target features before the forecast date, describing the conditions a team could anticipate.
This suits assessing predictive value, and so selecting or weighting models.
Features identified only in retrospect, such as epidemic growth or a peak, describe the conditions a forecast turned out to face [@hines2026; @qin2026].
These may help explain why models vary, which can justify their use where explanation is the aim, but evaluating forecasts selected on them makes the scoring rule improper, the "forecaster's dilemma" [@lerch2017].
For example, scoring only the weeks later identified as epidemic growth would favour a model that always predicts growth, because its errors in weeks of decline would never be scored.
Real-time data were also revised retrospectively, differently between national surveillance systems, which may bias evaluation in either direction [@reich2019; @bracher2026leakage].
Future evaluations could include the size of revisions among the features of the target.
Residuals were correlated among forecasts of the same target week, which we did not model, so intervals for target-level effects understate uncertainty.
We developed the model specification over several iterations.
Simulated forecasts with a known effect of model structure, made for targets of varying difficulty and with uneven participation, could test how far any effect can be recovered by handling such issues.

With few models of each structure and little record of their methods, current Hub data are not sufficient to learn which methodological choices change predictive accuracy.
Structured metadata on methods, such as data sources or assumptions about epidemic dynamics, updated as models change, would allow future evaluations to compare choices other than model structure.
<!-- Response #133 (reviewer 3.6) promises specific metadata recommendations: structure descriptions, model updates, target-specific customisation, computational resources, hierarchy across locations. List them here or in the Supplement? -->
Recording how teams choose targets, when they join or leave, and how they revise their methods [@pollett2020] would allow better accounting for selection, for example by inverse probability weighting for each model's chance of forecasting a target [@kahlert2017].
Hubs already limit selective submission by design, for example through eligibility thresholds [@gozzi2026], or by inviting teams to submit forecasts for rounds they missed, using only data available at the time [@fiandrino2026].
Such retrospective forecasts fill gaps in the target set but are not made under real-time conditions, so recording which forecasts were retrospective would let evaluations adjust for this.
They could go further by committing each participating forecaster to predicting the full set of targets, and by encouraging methodological diversity [@dudley2025; @kim2026; @fiandrino2026], which would widen the range of model structures available to compare.
Designing Hubs so that comparisons are not confounded in the first place is the subject of [companion].

Where a Hub is not designed for comparison, comparing its models is an observational study.
We encourage similar evaluations to state the exposure and outcome explicitly, and identify the confounding factors to adjust for in their particular forecasting context.
Separating the predictability of forecast targets from the performance of individual models could inform users' expectations of accuracy, given epidemic conditions at the time of forecasting.
Forecasters could also account for varying target difficulty while testing choices in their own methods, such as key assumptions or analytical implementation [@brockhaus2023; @funk2020], data latency or temporal granularity, or whether forecast skill improves over time [@bay2026].

<!-- Dropped from the current text: rank correlations in Abstract and Discussion (kept in Results); summary restated at Disc L78-L83; leaderboard claim (Disc L28). Restored: Hub design, simulation, high-dimensional, stakeholders, revisions, covariate timing for model selection, iterations, implicit estimation in pairwise ranking, effective sample size, metadata examples, forecaster uses, forecaster's dilemma example. No citation keys dropped. -->
