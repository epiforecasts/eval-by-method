# Sensitivity (exploratory): primary specification plus a team random
# intercept, team = model-name prefix. Run from the main checkout so here()
# and the fitted data are the current primary's.
source(here::here("R", "analysis-model.R"))
out <- Sys.getenv("OUT")
res <- readRDS(here("output", "log", "results.rds"))
d <- res$data |>
  mutate(Structure = droplevels(Structure),
         Team = factor(sub("-.*", "", as.character(Model))))
f_team <- update(res$formula, . ~ . + s(Team, bs = "re"))
print(f_team)
t0 <- Sys.time()
fit <- fit_wis(f_team, d)
print(Sys.time() - t0)
saveRDS(list(
  formula = f_team, n = nrow(d),
  pooled = structure_pooled_effects(fit),
  by_target = structure_target_effects(fit),
  vcomp = gratia::variance_comp(fit),
  primary_pooled = res$effects |> filter(group_var == "Structure"),
  primary_by_target = res$structure_by_target
), file.path(out, "team-re.rds"))
cat("done\n")
