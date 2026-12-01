# Define DAG: model structure -> score
#
# Case mix. Each team chose whether and when to join the Hub and, within it,
# which targets to forecast (countries, outcomes, horizons). Targets were not
# chosen for their difficulty, but they differ in it. Analysing only submitted
# forecasts conditions on submission, a collider between the team and the
# target, so it links a team's model structure to the difficulty of its targets:
#
#   Model structure <- Team -> [Forecasts submitted] <- Target features -> Score
#
# Adjusting for target features (outcome, country, horizon, variant phase,
# incidence and growth) closes this path, as case-mix adjustment does when
# comparing hospitals that each treat their own catchment.
#
# Team -> Score stays open: unmeasured team characteristics (skill, capacity)
# affect both structure and performance. The individual-model term absorbs
# stable differences between models, but not those correlated with structure,
# so no set of measured covariates identifies the effect of structure, and
# adjustmentSets() returns none. We report a partial, direct association.
#
# Not drawn, assumed absent: submission depending on recent performance or on
# expected difficulty (which would make selection act like confounding by
# indication), and forecasts withdrawn when they looked off.
#
# The structure-by-outcome interaction is effect modification. A DAG encodes
# conditional independence, not effect modification, so it does not appear here.
library(dagitty)
library(ggplot2)
library(dplyr)

dag <- dagitty('
dag {
"Team characteristics" [latent,pos="0,1"]
"Model structure" [exposure,pos="1,0"]
"Forecasts submitted" [adjusted,pos="1,2"]
"Target features" [adjusted,pos="2.6,2"]
Score [outcome,pos="2.6,0"]
"Team characteristics" -> "Model structure"
"Team characteristics" -> "Forecasts submitted"
"Team characteristics" -> Score
"Model structure" -> Score
"Target features" -> "Forecasts submitted"
"Target features" -> Score
}
')

# adjustmentSets(dag) is empty: Team -> Score cannot be blocked.

dag_roles <- c(
  "Model structure" = "Exposure or outcome",
  "Score" = "Exposure or outcome",
  "Target features" = "Adjusted for",
  "Forecasts submitted" = "Conditioned on (sample)",
  "Team characteristics" = "Unmeasured"
)
dag_labels <- c(
  "Model structure" = "Model structure",
  "Score" = "Score (LWIS)",
  "Target features" = "Target features",
  "Forecasts submitted" = "Forecasts submitted\n(joined Hub, chose targets)",
  "Team characteristics" = "Team characteristics"
)

coords <- coordinates(dag)
dag_nodes <- tibble(
  name = names(coords$x),
  x = coords$x,
  y = -coords$y,
  role = factor(dag_roles[name], levels = unique(dag_roles)),
  label = dag_labels[name]
)
# Shorten each edge so the arrowhead stops short of the label
dag_edges <- as_tibble(edges(dag)[, c("v", "w")]) |>
  left_join(select(dag_nodes, v = name, x, y), by = "v") |>
  left_join(select(dag_nodes, w = name, xend = x, yend = y), by = "w") |>
  mutate(
    dx = xend - x, dy = yend - y, len = sqrt(dx^2 + dy^2),
    pad = if_else(abs(dy) > abs(dx), 0.28, 0.45),
    pad_end = if_else(w == "Forecasts submitted" & abs(dx) > abs(dy), 0.65, pad),
    x = x + dx / len * pad, y = y + dy / len * pad,
    xend = xend - dx / len * pad_end, yend = yend - dy / len * pad_end
  )

p <- ggplot() +
  geom_segment(
    data = dag_edges,
    aes(x = x, y = y, xend = xend, yend = yend),
    arrow = arrow(length = unit(2.5, "mm"), type = "closed"),
    colour = "grey30"
  ) +
  geom_label(
    data = dag_nodes,
    aes(x = x, y = y, label = label, fill = role),
    size = 3.5, label.padding = unit(2.5, "mm"), lineheight = 0.9,
    key_glyph = draw_key_rect
  ) +
  scale_fill_manual(
    values = c(
      "Exposure or outcome" = "#f4c7d0",
      "Adjusted for" = "#c6dbef",
      "Conditioned on (sample)" = "#fde9a9",
      "Unmeasured" = "grey92"
    ),
    name = NULL
  ) +
  coord_cartesian(xlim = c(-0.5, 3.1), ylim = c(-2.4, 0.3)) +
  theme_void() +
  theme(legend.position = "bottom")
