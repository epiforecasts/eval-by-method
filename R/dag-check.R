# Define DAG: model structure -> forecast performance
#
# Unit: one submitted forecast. Two processes, neither causing the other, meet
# at the score (LWIS), which is a function of the forecast and the target data:
#
# - Forecasting: Participant -> Model structure -> Forecast, and
#   Participant -> Forecasting process -> Forecast.
# - Epidemic and observation: Epidemic dynamics -> Observation process ->
#   Target data.
#
# Selection: each participant chose their forecast targets (country, horizon,
# outcome, forecast week), and each target has its own epidemic. Participation
# over time differed by structure (Supplement, covariate balance). So Model
# structure <- Participant -> Forecast target -> Epidemic dynamics -> ...
# -> performance links structure to how hard its targets were. Adjusting for
# the forecast target closes this path. The model adjusts for each part of the
# target additively (country, horizon, outcome, forecast week by outcome), not
# for their combinations.
#
# Proxies: observed epidemic conditions (incidence, growth, variant phase) are read
# from the observation process in the week ending eight days before the forecast
# date. They measure the epidemic dynamics of each target, so they act as
# proxies for target difficulty, which may reduce bias left by the additive
# adjustment for the target as well as narrow uncertainty.
#
# Forecasting process: what an individual model does beyond its structure. The
# individual-model term pools these differences and assumes they are unrelated
# to structure. A participant's capacity or experience may affect both, so
# Model structure <- Participant -> Forecasting process -> Forecast stays
# open, and adjustmentSets() returns none.
#
# Participant: an individual or team (`Team` in the data). The model has a random
# effect for participant, but the participant stays latent and unadjusted here.
# Structure is constant for almost every participant, so there is next to no
# contrast of structures within a participant from which to adjust for it (a
# positivity problem). The random effect models the clustering of a
# participant's models, and assumes that participant effects are unrelated to
# structure, as the individual-model term does.
#
# Not drawn, assumed absent:
# - Epidemic dynamics -> Forecast target: targets were not chosen for their
#   incidence, growth or variant, or for recent performance.
# - Forecast target -> Forecast (horizon widens the forecast) and
#   Forecast target -> Observed epidemic conditions (outcome picks the series,
#   country the population):
#   both closed by adjusting for the forecast target.
#
# The structure-by-outcome interaction is effect modification. A DAG encodes
# conditional independence, not effect modification, so it does not appear here.
library(dagitty)
library(ggplot2)
library(ggforce)
library(dplyr)

# Positions: forecasting on the top row, epidemic and observation on the
# bottom row; the latent forecasting process above and the observed epidemic
# conditions below mirror each other.
# dagitty's y axis points down.
dag <- dagitty('
dag {
"Participant" [latent,pos="0,0"]
"Model structure" [exposure,pos="2.8,0"]
Forecast [pos="5.6,0"]
"Forecast performance" [outcome,pos="8.4,0"]
"Forecasting process" [latent,pos="4.2,-1.25"]
"Forecast target" [adjusted,pos="0,2"]
"Epidemic dynamics" [latent,pos="2.8,2"]
"Observation process" [latent,pos="5.6,2"]
"Target data" [pos="8.4,2"]
"Observed epidemic conditions" [adjusted,pos="4.2,3.25"]
"Participant" -> "Model structure"
"Participant" -> "Forecasting process"
"Participant" -> "Forecast target"
"Model structure" -> Forecast
"Forecasting process" -> Forecast
Forecast -> "Forecast performance"
"Forecast target" -> "Epidemic dynamics"
"Epidemic dynamics" -> "Observation process"
"Epidemic dynamics" -> "Observed epidemic conditions"
"Observation process" -> "Observed epidemic conditions"
"Observation process" -> "Target data"
"Target data" -> "Forecast performance"
}
')

# adjustmentSets(dag) is empty: Participant -> Forecasting process cannot be
# blocked. Given the forecast target, observed epidemic conditions are d-separated from
# structure: dseparated(dag, "Observed epidemic conditions", "Model structure",
# "Forecast target") is TRUE.

dag_roles <- c(
  "Model structure" = "Exposure",
  "Forecast performance" = "Outcome",
  "Forecast target" = "Adjusted for confounding",
  "Observed epidemic conditions" = "Adjusted as proxy",
  "Forecast" = "Observed",
  "Target data" = "Observed",
  "Participant" = "Latent",
  "Forecasting process" = "Latent",
  "Epidemic dynamics" = "Latent",
  "Observation process" = "Latent"
)
role_levels <- c("Exposure", "Outcome", "Adjusted for confounding",
                 "Adjusted as proxy", "Observed", "Latent")
dag_labels <- c(
  "Model structure" = "Model structure",
  "Forecast performance" = "Forecast performance\n(LWIS)",
  "Forecast target" = "Forecast target\n(country, horizon,\noutcome, forecast week)",
  "Observed epidemic conditions" = "Observed epidemic\nconditions (incidence,\ngrowth, variant phase)",
  "Forecast" = "Forecast",
  "Target data" = "Target data",
  "Participant" = "Participant",
  "Forecasting process" = "Forecasting process",
  "Epidemic dynamics" = "Epidemic dynamics",
  "Observation process" = "Observation process"
)

# Box half-width and half-height from the label, in data units (coord_fixed,
# so one unit is the same length on both axes). All boxes share one width, and
# boxes in a row share a height.
char_w <- 0.078
line_h <- 0.19
dag_nodes <- tibble(
  name = names(coordinates(dag)$x),
  x = coordinates(dag)$x,
  y = -coordinates(dag)$y,
  role = factor(dag_roles[name], levels = role_levels),
  label = dag_labels[name]
) |>
  mutate(
    lines = strsplit(label, "\n"),
    n_char = vapply(lines, \(l) max(nchar(l)), numeric(1)),
    n_line = lengths(lines),
    hw = max(n_char) * char_w / 2 + 0.2
  ) |>
  group_by(y) |>
  mutate(hh = max(n_line) * line_h / 2 + 0.16) |>
  ungroup() |>
  select(-lines)

# Corners of each box, for rounded rectangles drawn with geom_shape()
dag_boxes <- dag_nodes |>
  rowwise() |>
  reframe(
    name, role,
    bx = x + c(-hw, hw, hw, -hw),
    by = y + c(-hh, -hh, hh, hh)
  )

# Distance from a box centre to its edge along direction (ux, uy)
edge_dist <- function(ux, uy, hw, hh) {
  pmin(hw / pmax(abs(ux), 1e-9), hh / pmax(abs(uy), 1e-9))
}
gap <- 0.05
dag_edges <- as_tibble(edges(dag)[, c("v", "w")]) |>
  left_join(select(dag_nodes, v = name, x, y, hw_v = hw, hh_v = hh), by = "v") |>
  left_join(select(dag_nodes, w = name, xend = x, yend = y, hw_w = hw, hh_w = hh),
            by = "w") |>
  mutate(
    dx = xend - x, dy = yend - y, len = sqrt(dx^2 + dy^2),
    ux = dx / len, uy = dy / len,
    pad = edge_dist(ux, uy, hw_v, hh_v) + gap,
    pad_end = edge_dist(ux, uy, hw_w, hh_w) + gap,
    x = x + ux * pad, y = y + uy * pad,
    xend = xend - ux * pad_end, yend = yend - uy * pad_end
  )

role_fill <- c(
  "Exposure" = "#9fd5bd",
  "Outcome" = "#cdbbe6",
  "Adjusted for confounding" = "#f7c99e",
  "Adjusted as proxy" = "#a9cbea",
  "Observed" = "grey96",
  "Latent" = "white"
)
role_line <- c(
  "Exposure" = "solid", "Outcome" = "solid",
  "Adjusted for confounding" = "solid", "Adjusted as proxy" = "solid",
  "Observed" = "solid", "Latent" = "22"
)

p <- ggplot() +
  geom_segment(
    data = dag_edges,
    aes(x = x, y = y, xend = xend, yend = yend),
    arrow = arrow(length = unit(2.2, "mm"), type = "closed"),
    colour = "grey35", linewidth = 0.45
  ) +
  geom_shape(
    data = dag_boxes,
    aes(x = bx, y = by, group = name, fill = role, linetype = role),
    radius = unit(2, "mm"), colour = "grey30", linewidth = 0.4
  ) +
  geom_text(
    data = dag_nodes,
    aes(x = x, y = y, label = label),
    size = 3.3, lineheight = 0.9, colour = "grey10"
  ) +
  scale_fill_manual(values = role_fill, name = NULL, drop = FALSE) +
  scale_linetype_manual(values = role_line, name = NULL, drop = FALSE) +
  guides(fill = guide_legend(nrow = 1), linetype = guide_legend(nrow = 1)) +
  coord_fixed(clip = "off") +
  theme_void() +
  theme(
    legend.position = "bottom",
    legend.text = element_text(size = 9),
    legend.key.size = unit(4, "mm"),
    plot.margin = margin(4, 4, 4, 4)
  )
