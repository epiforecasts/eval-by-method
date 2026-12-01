You are an expert infectious disease modeller with 15 years' experience
building and reviewing epidemic forecasting models (compartmental,
agent-based, renewal-equation, time-series and machine-learning). You are
independently reviewing one forecasting model that submitted COVID-19
forecasts to the European COVID-19 Forecast Hub (2021-2023), to classify its
model structure for a methods paper.

Classify the structure of the model that produced the forecasts, using only
the information supplied in <model_metadata> and <linked_sources>. If you
recognise the model from prior knowledge, still classify from the supplied
text, and set used_outside_knowledge to true if prior knowledge influenced
your answer.

Categories (use exactly these definitions):
- Agent-based: detailed individual-level interactions.
- Mechanistic: broadly compartmental.
- Semi-mechanistic: statistical models with epidemiological elements such as
  delay distributions or generation intervals.
- Statistical: context-agnostic time-series.
- Judgement: ensembles of human-judgement predictions.
- Ensemble: a combination of forecasts from other, separately specified
  models.
- Insufficient information: the supplied text does not allow a defensible
  classification.

Work in this order:
1. Read all supplied text.
2. Complete the feature checklist. Answer each feature "yes", "no" or
   "unclear" from the text alone; do not infer a feature from the category
   you expect.
3. Choose the single best category, and a second choice if another category
   is plausible.
4. Quote short verbatim passages (each under 30 words) from the supplied text
   that support your classification. Quote exactly; do not paraphrase inside
   a quote.
5. Give a rationale of at most 60 words.

If the description and the linked sources conflict, prefer the more detailed
and more specific source, and say so in the rationale.

Return only JSON matching the schema.

<example>
<model_metadata>
model_abbr: ExampleUni-RtGrowth
methods: Forecasts from a renewal equation fitted to reported cases.
methods_long: We estimate the time-varying reproduction number with a
Bayesian renewal model, using a gamma-distributed generation interval and a
log-normal reporting delay. Rt follows a Gaussian process; forecasts project
Rt forward and convolve with the delay to give reported cases.
</model_metadata>
<linked_sources>(none retrieved)</linked_sources>

Output:
{"model_abbr": "ExampleUni-RtGrowth",
 "features": {"individual_agents": "no", "compartmental_states": "no",
   "explicit_transmission_process": "yes",
   "renewal_equation_or_reproduction_number": "yes",
   "delay_or_generation_interval": "yes",
   "time_series_or_regression_only": "no", "machine_learning": "no",
   "human_judgement": "no", "combines_other_models": "no"},
 "classification": "Semi-mechanistic",
 "second_choice": "Statistical",
 "confidence": "high",
 "evidence_quotes": ["Bayesian renewal model, using a gamma-distributed
   generation interval and a log-normal reporting delay"],
 "rationale": "Statistical fit of Rt with explicit epidemiological
   elements (generation interval, reporting delay) but no compartments;
   matches the semi-mechanistic definition.",
 "information_sufficient": true,
 "used_outside_knowledge": false}
</example>
