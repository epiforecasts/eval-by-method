# Alternative A: current text, reordered and cut

<!-- Every non-comment line is a verbatim sentence from report/quarto/_*.qmd at commit 4ecb162. Comments mark cuts, moves and words left dangling. -->

## Abstract

Improving forecasting methods depends on evaluating and identifying which among many methodological choices influence resulting predictive accuracy.
Recent investment in infectious disease modelling has enabled many modelling teams to contribute predictions for pre-specified targets in standardised format to public forecasting challenges, creating a potential dataset for this evaluation.
However, when forecasting teams contribute opportunistically, comparisons between their forecasts are open to both bias and confounding, whereby the apparent effect of the forecasting method can be misconstrued due to uneven distribution in the difficulty of the forecast target across forecasting methods.
With both high-dimensional data and potential selection effects, evaluation then requires suitable methods for adjustment.
<!-- "high-dimensional" is not set up in the background: drop, or introduce it there -->
We propose a regression modelling approach that jointly adjusts for features of the forecast and its target together.

We evaluated 48 models' forecasts of weekly COVID-19 cases and deaths from over two years across 32 European countries, scored against observed data with the weighted interval score of log-transformed values (LWIS).
We classified models by structure (agent-based, mechanistic, semi-mechanistic, statistical, or human judgement), and estimated the effect of model structure in a generalised additive mixed model adjusting for the epidemiological outcome, its level and recent growth, the dominant pathogen variant, the country, the forecast week, the forecast horizon, and differences between individual models.

<!-- L12 moved to open the results, to match Discussion L3 and L78 -->
Performance was associated more with features of the forecast target, such as its horizon, country and forecast week, than with model structure.
Only semi-mechanistic models were clearly different from the average of the five model structures, with a 24% higher LWIS (ratio 1.24, 95% CI 1.08 to 1.42); the other four had ratios of 0.89 to 1.03, all intervals spanning 1.
Adjustment removed the disadvantage of statistical models (ratio 1.18 before adjustment, 1.00 after) and weakened the advantage of judgement and agent-based models.
Substantial variation between individual models remained unexplained, and rankings of individual models changed after adjustment (Kendall's rank correlation 0.23 between unadjusted and adjusted rankings).
<!-- check against relative skill result: Hub pairwise ranking agreed with adjusted ranking (tau 0.76) -->

<!-- L15 cut: Hub design belongs to the companion paper -->
Where a Hub is not designed for comparison, comparing its models is an observational study.
This needs the methods used for other high-dimensional observational data, such as adjustment for selection and models for clustered data, which are not yet widely used in infectious disease forecast evaluation.
<!-- "high-dimensional", as L4 -->
In particular, comparing a sparse set of forecasts across multiple targets first requires accounting for the epidemiological conditions generating each target.

## Background

<!-- L1 cut: L4 carries the investment point -->
Improving forecasting methods depends on identifying which among many methodological choices influence resulting predictive accuracy.
This requires forecasts from a sufficient sample of such methods under varying conditions, evaluated consistently against observed data [@gneiting2007; @hyndman2020].
Recent investment has focused on collaborative forecast Hubs, which collate real-time predictions from many modelling teams for pre-specified targets in a standardised format [@reich2022].
This creates a potential source of data for standardised forecast evaluation [@pollett2020; @bracher2021].
At the same time, Hub collaborations balance the interests of many stakeholders, and teams choose whether and which targets to forecast, typically creating a self-selected "ensemble of opportunity" rather than a designed sample of forecasting methods [@tebaldi2007].
This makes it challenging to learn about the underlying methods producing observed predictive performance.

<!-- L20 cut: duplicates L12. L21 moved here from the old sample-size paragraph -->
The first choice in the forecasting process is of overall model structure, and in multi-model Hubs this is often the only methodological feature consistently documented linked to predictive output.
Forecasting models range from data-driven statistical models to mechanistic models encoding explicit hypotheses about transmission, or a semi-mechanistic blend [@woolhouse2011; @dattner2018].
While combined ensembles of many models consistently perform well [@sherratt2023; @cramer2022; @reich2019accuracy; @becker2026], previous evaluations have produced mixed evidence on performance between these structures, with some finding statistical approaches more accurate than mechanistic for some targets or seasons [@delvalle2018; @mcgowan2019; @johansson2019; @hines2026], and others finding no meaningful difference [@viboud2018; @reich2019; @mathis2024].
However, comparing model structures is complicated by issues in recruiting a sufficient effective sample size, and selection effects.
Sample size is a consideration when the unit of variation is the modelling methodology, as an apparently large number of forecasts does not guarantee sufficient diversity of contributing methods to assess differences [@heffner1996pseudoreplication].

<!-- case mix in one paragraph: difficulty varies, teams choose, aggregates conflate -->
There is some evidence that inherent predictive difficulty varies between targets for infectious disease forecasting [@white2025].
For example, predictability appears easier when forecasting for stable dynamics [@bracher2022]; larger populations [@lopez2024]; with timely, accurate surveillance [@reich2019; @holcomb2023]; leading indicators [@delvalle2018]; or shorter horizons [@cramer2022; @sherratt2023].
Selection effects are also evident in the "case mix" across forecast targets, when each participating team forecasts a different set of targets, of which some are inherently harder to predict than others (as when comparing outcomes between hospitals that treat patients of differing severity).
<!-- "also" has no antecedent after the move: drop, or leave -->
For example, a team that reviews each submission may skip weeks with poor data, while another submits regardless.
Current evaluations of multi-model forecasts typically summarise performance across this varying difficulty, for example aggregating model scores across targets and comparing ranks.
This includes comparing mean or relative scores, or restricting evaluation to models that forecast a minimum share of targets [@cramer2022; @johnson2026].
This conflates variation in the target with variation among participating teams' methods, potentially biasing a comparison between them.

As an inference problem, this could be addressed using methods from observational data analysis.
One option is to compare only matched units, that is restricting comparisons to only forecasts of the same target.
This filtering of the sample risks losing information from those teams who did not participate in the selected target.
An alternative is to stratify forecast comparisons within each target.
However, this increases the necessary sample size to ensure sufficient data within each stratum [@greenland2016].
Instead, Forecast Hubs often compare models pairwise on the targets they share, a form of matching, scaled to a common baseline model [@cramer2022; @bosse2022].
Some evaluations have used regression to adjust comparisons of model types for location and week [@mcgowan2019; @johansson2019].
Further observational methods include adjustment for selection on measured features [@hernan2020], or using models for clustered and longitudinal data [@mcnamee2005; @kahlert2017], which are not widely adopted in comparative forecast evaluation.

Here, we apply these methods, proposing a regression model that jointly adjusts for features of the forecast and its target together, using all forecasts available in order to avoid additional selection bias or sparsely stratified data.
We demonstrate this approach using forecasts from 48 models of weekly COVID-19 cases and deaths across 32 European countries over two years to estimate the effect of model structure on forecast performance.

## Methods

<!-- Unchanged except a suggested clause on L3, to match the title and Background L34, e.g. "..., accounting for the targets each model chose to forecast." -->
We aimed to estimate the effect of model structure on the performance of COVID-19 forecasts among European countries.

## Results

<!-- Unchanged. Optional: move "Epidemic context of forecast performance" before "Effect of model structure", so results follow the DAG. Its first sentence then compares to structure before structure is shown. -->

## Discussion

Across 48 models forecasting COVID-19 in Europe, differences in performance were associated more with the forecast target than with model structure.
We described selection explicitly, set out how the forecasting process and the target together produce each score (@fig-dag), and adjusted by regression for features of the target measured before the forecast date.
This used every forecast, and separated the effect of model structure from differences between individual models.
After adjusting for the targets each team chose to forecast, only semi-mechanistic models were distinguishable from the average (`r semi_pct`% higher LWIS), and rankings of individual models changed.
Adjustment removed the disadvantage of statistical models and weakened the advantage of judgement and agent-based models.
Substantial differences between individual models remained unexplained.

Past evaluations have suggested either little consistent difference between model structures [@viboud2018; @reich2019; @mathis2024; @hines2026], or an advantage for statistical models for some targets and seasons [@delvalle2018; @mcgowan2019; @johansson2019; @hines2026].
Our comparison did not show a statistical advantage, before or after adjustment.
Semi-mechanistic models were worse than average with and without adjustment.
This does not rule out an effect of model structure, as our sample held few models of each structure (three each of agent-based and judgement models) [@johansson2019].

The importance of accounting for the epidemic target is consistent with other evidence.
Some pathogens and seasons may be intrinsically harder to forecast than others [@white2025; @bay2026], and predictability is limited, particularly around epidemic turning points [@castro2020; @scarpino2019].
Models with diverse structures share systematic errors during epidemic growth and around peaks, while the size of those errors varies between individual models [@qin2026], consistent with the large differences we found between individual models.

Recent evaluations have identified target characteristics, such as epidemic phase or dominant strain, as open questions in explaining when model types perform well [@hines2026; @qin2026].
We note caution where these characteristics are only fully identified in retrospect, such as growth or peak.
Assessing prospective forecasts against these risks biasing evaluation, known as the "forecaster's dilemma" [@lerch2017], as the scoring rule is no longer proper once forecasts are selected on the outcome.
For example, evaluating only the periods later identified as epidemic growth would overly reward models that always predict growth, whose errors in periods of decline would be excluded.
Covariates measured at the target date describe the conditions a forecast turned out to face, which may help explain why models vary, and may justify their use for explanation even though the evaluation is then not proper.
Covariates measured at or before the forecast date describe the conditions a team could anticipate, which better suits assessing predictive value, and so selecting or weighting models.
In this case, as these conditions are known when a forecast is made, results could also be used to communicate when to expect less accurate forecasts.

In our setting, individual model rankings moved after adjustment (Kendall's rank correlation `r sprintf("%.2f", rank_summary$kendall)`).
This challenges the leaderboard approach to reporting results from similar voluntary samples of forecasters with uneven contributions across forecast targets.
<!-- tension: Hub pairwise relative skill ranked models close to the adjusted ranking (tau 0.76 vs 0.20 unadjusted), so the challenge applies to raw mean scores; needs your call -->
Evaluations typically rank models by relative skill, comparing scores pairwise on shared targets and scaling them to a baseline model [@cramer2022; @bosse2022].
However, this approach accounts for difficulty only where models forecast the same targets.
Elsewhere, this implicitly estimates how a model would have performed on targets it did not forecast.
This makes resulting rankings depend on the choice of baseline [@bosse2022; @stapper].
Hubs usually limit this by evaluating only models that forecast some proportion of targets [@cramer2022; @hines2026], but this discards forecasts from the remaining models.

<!-- L35-L36 cut: regression precedent and gap already at Background L31-L32 -->
Hubs more often limit selective submission by design, for example through eligibility thresholds or retrospective forecasts [@gozzi2026; @fiandrino2026].
<!-- "more often" now compares with nothing stated; check it reads standalone -->
Adjustment can also sit inside the score, through transformation [@bosse2023] or threshold weighting [@lerch2017], rather than after scoring as here.

Adjustment addresses selection only as far as the forecast week and the measured target features capture differences in difficulty.
Each team chose whether and when to take part, and which targets to forecast.
For example, all human judgement models stopped forecasting before the Omicron variant phases (@fig-participation-time).
This means part of their unadjusted advantage may reflect when they took part rather than how they forecast: after adjustment their ratio moved from `r ratio_pt("Unadjusted", "Judgement")` to `r ratio_pt("Adjusted", "Judgement")`, with an interval spanning 1.
We could not observe why teams joined, paused, or stopped.
If teams stopped submitting after poor performance, or paused when they expected targets to be difficult [@mcgowan2019; @gozzi2026], the remaining forecasts would overstate their structure's performance.
If teams chose targets for their expected difficulty, and this differed by model structure, difficulty would confound the effect of model structure (confounding by indication).
Unobserved team characteristics, such as capacity or experience, may also affect both the choice of model structure and performance.
The model-specific terms absorb stable differences between models, but not those correlated with structure.

Among models, most variation lay between individual models rather than between model structures.
This may partly reflect our use of coarse categories for structure, which covered a range of modelling assumptions and implementations.
Raters also disagreed on the classification of most semi-mechanistic models (`r n_semi_mech_disagree` of `r n_by_method[["Semi-mechanistic"]]`), the structure that differed from average, and we did not track changes to each model's methods over time.
That difference was also uneven within the structure: five of the 12 had ratios above 1.5, and the other seven ranged from `r semi_rest`.
Hub metadata was limited to a brief voluntary description of methods.
This meant we had little detail within each category of model structure, and no ability to compare more detailed technique.
Explaining why even estimates of a single quantity differ requires close analysis of each method's assumptions, data, and implementation [@brockhaus2023].
There are likely unrecorded factors, such as in data sources or assumptions of epidemic dynamics, that could better explain the wide range of performance among individual models.
Structured metadata on methods, updated as models change, would enable future evaluation to test these factors.

The focus of this work was selection, and we left other issues in forecast evaluation out of scope.
Real-time data were revised retrospectively, differently between national surveillance systems.
This may introduce bias in either direction where the data used to create a forecast were not those used to evaluate it [@reich2019; @bracher2026leakage], and future evaluations could include the size of revisions among the features of the target.
Residuals were correlated among forecasts of the same target week, which we did not model, so intervals for target-level effects understate uncertainty.
We developed the model specification over several iterations.
Simulated forecasts with a known effect of model structure, made for targets of varying difficulty and with uneven participation, could test how far any effect can be recovered by handling such issues.
<!-- move to companion paper if it covers simulation -->

Our framework could support forecast model development.
Forecasters could account for varying target difficulty while testing influential choices in the forecasting process, such as key assumptions or choice of analytical implementation [@brockhaus2023; @funk2020]; how data latency or temporal granularity affect performance; or whether forecast skill improves over time [@bay2026].
Forecast users who select or weight individual models by their past performance could also check whether rankings from unadjusted comparisons hold after adjusting for the targets each model forecast [@sherratt2023; @cramer2022].

<!-- L73-L74 cut: active Hub design belongs to the companion paper; add one pointer sentence here -->
With substantial investment in Forecast Hubs [@rivers2019; @reich2022], there is growing interest in using their data to identify which parts of the forecasting process are associated with performance [@hines2026; @kim2026].
This effort is at risk from an opportunistic approach to recruiting modelling teams, as noted in similar multi-model climate ensembles [@tebaldi2007].
Selection effects could also be addressed more passively, by recording how teams choose targets, when they join or leave, and how they revise their methods [@pollett2020].
<!-- "also ... more passively" now contrasts with the cut L73 -->
This would allow better accounting for selection, for example by inverse probability weighting for each model's chance of forecasting that target [@kahlert2017].

<!-- L80-L83 cut: restate L3-L8 -->
We found that European COVID-19 forecast performance was associated more with features of the epidemic forecast target, than with forecasting model structure.
We collated a cohort of forecasting models, scored their accuracy, and analysed score data as an observational study.
We encourage similar evaluations to state the exposure and outcome explicitly, and identify the confounding factors to adjust for in their particular forecasting context.
Greater use of inferential methods would let collaborative forecasting efforts separate the predictability of forecast targets from the performance of individual models.
This could inform users' expectations of accuracy, given epidemic conditions at the time of forecasting; and offer forecasters a clearer direction for developing their own methods.
