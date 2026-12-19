# Exploratory: why do structures differ, and what did adjustment change?
# Descriptive only; reads the fitted data from the main checkout's results.rds.
suppressMessages({library(dplyr); library(tidyr); library(ggplot2); library(here)})
res_path <- Sys.getenv("RESULTS", here("output", "log", "results.rds"))
out <- Sys.getenv("OUT", tempdir())
d <- readRDS(res_path)$data
lv <- c("Statistical", "Semi-mechanistic", "Mechanistic", "Agent-based", "Judgement")
d <- d |> mutate(Structure = factor(as.character(Structure), lv),
                 target = paste(Epi_target, Location, forecast_date, Horizon))

# 1. Indirect standardisation (SMR-style) --------------------------------
# expected = mean LWIS of all models on the same target (outcome, country,
# forecast date, horizon). unadjusted ratio = case-mix ratio x skill ratio
d <- d |> group_by(target) |>
  mutate(expected = mean(wis), n_models = n_distinct(Model)) |> ungroup()
grand <- mean(d$wis)
std <- d |> group_by(Structure) |>
  summarise(n = n(), observed = mean(wis), expected = mean(expected),
            solo_targets = mean(n_models == 1)) |>
  mutate(crude_ratio = observed / grand,
         casemix_ratio = expected / grand,
         skill_ratio = observed / expected)
cat("\n## 1. Crude ratio = case-mix (target difficulty) x skill on same targets\n")
print(std |> mutate(across(where(is.double), \(x) round(x, 2))))

# same, by outcome
cat("\n## 1b. Skill ratio (observed/expected) by outcome\n")
print(d |> group_by(Structure, Epi_target) |>
  summarise(skill = round(mean(wis) / mean(expected), 2), .groups = "drop") |>
  pivot_wider(names_from = Epi_target, values_from = skill))

# 2. Target overlap -------------------------------------------------------
# share of row structure's forecasts whose target was also forecast by column
tg <- d |> distinct(Structure, target)
ov <- expand_grid(a = lv, b = lv) |>
  rowwise() |>
  mutate(share = mean(tg$target[tg$Structure == a] %in%
                        tg$target[tg$Structure == b])) |> ungroup()
cat("\n## 2. Share of row structure's targets also forecast by column structure\n")
print(ov |> mutate(share = round(share, 2)) |>
  pivot_wider(names_from = b, values_from = share))
p_ov <- ggplot(ov, aes(factor(b, lv), factor(a, rev(lv)), fill = share)) +
  geom_tile(colour = "white") + geom_text(aes(label = round(share, 2))) +
  scale_fill_viridis_c(limits = c(0, 1)) +
  labs(x = "Also forecast by", y = "Targets of", fill = "Share") +
  theme_minimal() + theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave(file.path(out, "overlap.png"), p_ov, width = 6, height = 4.5)

# 3. WIS components, bias, coverage --------------------------------------
cat("\n## 3. WIS components (mean LWIS) and calibration, by structure x outcome\n")
comp <- d |> group_by(Structure, Epi_target) |>
  summarise(wis = mean(wis), dispersion = mean(dispersion),
            over = mean(overprediction), under = mean(underprediction),
            bias = mean(bias), cov50 = mean(interval_coverage_50),
            cov90 = mean(interval_coverage_90), .groups = "drop")
print(comp |> mutate(across(where(is.double), \(x) round(x, 3))), n = 20)
p_comp <- comp |>
  pivot_longer(c(dispersion, over, under), names_to = "component") |>
  ggplot(aes(Structure, value, fill = component)) + geom_col() +
  facet_wrap(~Epi_target) + scale_fill_viridis_d() +
  labs(y = "Mean LWIS", x = NULL) + theme_minimal() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave(file.path(out, "components.png"), p_comp, width = 7, height = 4)

# 4. Is semi-mechanistic driven by a few models? -------------------------
cat("\n## 4. Per-model skill ratio (observed/expected on same targets)\n")
pm <- d |> group_by(Structure, Model) |>
  summarise(n = n(), skill = mean(wis) / mean(expected),
            dispersion = mean(dispersion), under = mean(underprediction),
            over = mean(overprediction), cov90 = mean(interval_coverage_90),
            .groups = "drop") |> arrange(Structure, desc(skill))
print(pm |> filter(Structure == "Semi-mechanistic") |>
  mutate(across(where(is.double), \(x) round(x, 2))))
cat("\nMedian per-model skill ratio by structure\n")
print(pm |> group_by(Structure) |>
  summarise(models = n(), median = round(median(skill), 2),
            q25 = round(quantile(skill, .25), 2),
            q75 = round(quantile(skill, .75), 2)))

# 5. Where semi-mechanistic loses: horizon and trend ---------------------
cat("\n## 5. Skill ratio by horizon and by trend at forecast time\n")
print(d |> group_by(Structure, Horizon) |>
  summarise(s = round(mean(wis) / mean(expected), 2), .groups = "drop") |>
  pivot_wider(names_from = Horizon, values_from = s, names_prefix = "h"))
print(d |> filter(!is.na(Trend)) |> group_by(Structure, Trend) |>
  summarise(s = round(mean(wis) / mean(expected), 2), .groups = "drop") |>
  pivot_wider(names_from = Trend, values_from = s))

# 6. Progression: crude -> case-mix -> O/E -> relative WIS -> adjusted --------
# every column relative to the unweighted geometric mean of the five
# structures, the GAMM's sum-to-zero reference
res <- readRDS(res_path)
rel_gm <- function(x) x / exp(mean(log(x)))
raw <- c(Cases = "case", Deaths = "death") |>
  purrr::map(\(x) readr::read_csv(here("data", paste0("scores-raw-", x, ".csv")),
                                  show_col_types = FALSE)) |>
  purrr::list_rbind(names_to = "epi_target") |>
  filter(scale == "log", !is.na(wis),
         model %in% c(levels(droplevels(d$Model)), "EuroCOVIDhub-baseline")) |>
  select(epi_target, location, target_end_date, horizon, model, wis)
rw <- scoringutils:::new_scores(data.table::as.data.table(raw), metrics = "wis") |>
  scoringutils::get_pairwise_comparisons(baseline = "EuroCOVIDhub-baseline") |>
  as_tibble() |> distinct(Model = model, rel_wis = wis_scaled_relative_skill)
rw_s <- d |> distinct(Model = as.character(Model), Structure) |>
  inner_join(rw, by = "Model") |>
  group_by(Structure) |> summarise(rel_wis = exp(mean(log(rel_wis))))
gamm <- res$effects |> filter(group_var == "Structure") |>
  select(Structure = group, model, value) |>
  tidyr::pivot_wider(names_from = model, values_from = value) |>
  mutate(Structure = factor(Structure, lv))
prog <- std |> select(Structure, observed, expected) |>
  left_join(rw_s, by = "Structure") |> left_join(gamm, by = "Structure") |>
  transmute(Structure,
            crude = rel_gm(observed), gamm_unadjusted = exp(Unadjusted),
            casemix = rel_gm(expected), o_e = crude / casemix,
            rel_wis = rel_gm(rel_wis), gamm_adjusted = exp(Adjusted))
cat("\n## 6. Progression (ratio to unweighted average of five structures)\n")
print(prog |> mutate(across(where(is.double), \(x) round(x, 2))))
saveRDS(list(std = std, prog = prog, rw = rw), file.path(out, "progression.rds"))

# 7. Target difficulty ---------------------------------------------------
tgt <- d |> distinct(target, Epi_target, Location, forecast_date, Horizon,
                     Incidence, Growth, Trend, VariantPhase, expected, n_models)
tgt <- tgt |> group_by(Epi_target) |>
  mutate(difficulty = expected / mean(expected),   # 1 = average for outcome
         inc_q = ntile(Incidence, 5)) |> ungroup()
cat("\n## 7a. Mean LWIS of an average target, by outcome\n")
print(tgt |> group_by(Epi_target) |> summarise(targets = n(),
  mean = mean(expected), median = median(expected)))
cat("\n## 7b. Relative difficulty (1 = outcome average) by feature\n")
feat <- function(v) tgt |> group_by(Epi_target, level = as.character(.data[[v]])) |>
  summarise(d = round(mean(difficulty), 2), .groups = "drop") |>
  tidyr::pivot_wider(names_from = Epi_target, values_from = d) |>
  mutate(feature = v, .before = 1)
print(bind_rows(feat("Horizon"), feat("Trend"), feat("VariantPhase"),
                feat("inc_q")), n = 40)
cat("\nCountry: spread of relative difficulty\n")
print(tgt |> group_by(Location) |> summarise(d = mean(difficulty), .groups = "drop") |>
  summarise(min = min(d), q25 = quantile(d, .25), median = median(d),
            q75 = quantile(d, .75), max = max(d)) |> round(2))
cat("\nForecast week: spread of relative difficulty\n")
print(tgt |> group_by(forecast_date) |> summarise(d = mean(difficulty)) |>
  summarise(min = min(d), q25 = quantile(d, .25), median = median(d),
            q75 = quantile(d, .75), max = max(d)) |> round(2))
cat("\n## 7c. Judgement and agent-based: where their targets sit\n")
for (s in c("Judgement", "Agent-based")) {
  sub <- d |> filter(Structure == s)
  cat(s, ": weeks", format(min(sub$forecast_date)), "to",
      format(max(sub$forecast_date)), "; countries",
      paste(sort(unique(as.character(sub$Location))), collapse = " "),
      if (n_distinct(sub$Location) > 5) "" else "", "\n")
  print(sub |> left_join(select(tgt, target, difficulty), by = "target") |>
    group_by(Epi_target) |> summarise(mean_difficulty = round(mean(difficulty), 2),
      pct_h1_2 = round(mean(Horizon <= 2), 2)))
}
p_diff <- d |> left_join(select(tgt, target, difficulty), by = "target") |>
  ggplot(aes(Structure, difficulty)) + geom_boxplot(outlier.alpha = 0.1) +
  geom_hline(yintercept = 1, linetype = 2) + scale_y_log10() +
  facet_wrap(~Epi_target) + labs(x = NULL, y = "Target difficulty (1 = outcome average)") +
  theme_minimal() + theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave(file.path(out, "difficulty.png"), p_diff, width = 7, height = 4)
