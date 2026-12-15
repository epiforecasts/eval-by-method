# Define DAG: model structure -> forecast performance
#
# Unit: one submitted forecast. Two processes, neither causing the other, meet
# at the score (LWIS), which is a function of the forecast and the target data:
#
# - Forecasting: Forecast producer -> Model structure -> Forecast, and
#   Forecast producer -> Forecasting process -> Forecast.
# - Epidemic and observation: Epidemic dynamics -> Observation process ->
#   Target data.
#
# Selection: each producer chose its forecast units (country, horizon,
# outcome), and each unit has its own epidemic. So Model structure <- Forecast
# producer -> Forecast unit -> Epidemic dynamics -> ... -> performance links
# structure to how hard its targets were. Adjusting for the forecast unit
# closes this path.
#
# Timing: each producer also chose when to forecast, and participation over
# time differed by structure (Supplement, covariate balance). So Model
# structure <- Forecast producer -> Forecast date -> Epidemic dynamics -> ...
# -> performance links structure to the epidemic conditions it forecast in.
# Forecast date is not adjusted for directly.
#
# Proxies: target characteristics (incidence, growth, variant phase) are read
# from the observation process in the week ending eight days before the forecast
# date. They measure the epidemic dynamics on the timing path, so adjusting for
# them closes it in part: they act as proxies for target difficulty, reducing
# bias as well as narrowing uncertainty.
#
# Forecasting process: what an individual model does beyond its structure. The
# individual-model term pools these differences and assumes they are unrelated
# to structure. A producer's skill and capacity affect both, so
# Model structure <- Forecast producer -> Forecasting process -> Forecast stays
# open, and adjustmentSets() returns none.
#
# Not drawn, assumed absent:
# - Epidemic dynamics -> Forecast unit: units were not chosen for their
#   incidence, growth or variant, or for recent performance.
# - Forecast unit -> Forecast (horizon widens the forecast) and Forecast unit ->
#   Target characteristics (outcome picks the series, country the population):
#   both closed by adjusting for the forecast unit.
#
# The structure-by-outcome interaction is effect modification. A DAG encodes
# conditional independence, not effect modification, so it does not appear here.
library(dagitty)
library(ggplot2)
library(ggforce)
library(dplyr)

# Positions: forecasting on the top row, epidemic and observation on the
# bottom row; the latent forecasting process above and the measured target
# characteristics below mirror each other; forecast date sits between the rows.
# dagitty's y axis points down.
dag <- dagitty('
dag {
"Forecast producer" [latent,pos="0,0"]
"Model structure" [exposure,pos="2.8,0"]
Forecast [pos="5.6,0"]
"Forecast performance" [outcome,pos="8.4,0"]
"Forecasting process" [latent,pos="4.2,-1.25"]
"Forecast date" [pos="1.4,1"]
"Forecast unit" [adjusted,pos="0,2"]
"Epidemic dynamics" [latent,pos="2.8,2"]
"Observation process" [latent,pos="5.6,2"]
"Target data" [pos="8.4,2"]
"Target characteristics" [adjusted,pos="4.2,3.25"]
"Forecast producer" -> "Model structure"
"Forecast producer" -> "Forecasting process"
"Forecast producer" -> "Forecast unit"
"Forecast producer" -> "Forecast date"
"Forecast date" -> "Epidemic dynamics"
"Model structure" -> Forecast
"Forecasting process" -> Forecast
Forecast -> "Forecast performance"
"Forecast unit" -> "Epidemic dynamics"
"Epidemic dynamics" -> "Observation process"
"Epidemic dynamics" -> "Target characteristics"
"Observation process" -> "Target characteristics"
"Observation process" -> "Target data"
"Target data" -> "Forecast performance"
}
')

# adjustmentSets(dag) is empty: Producer -> Forecasting process cannot be
# blocked. Given the forecast unit, target characteristics are not d-separated
# from structure, because of the timing path: dseparated(dag, "Target
# characteristics", "Model structure", "Forecast unit") is FALSE, and TRUE
# once "Forecast date" is added to the conditioning set.

dag_roles <- c(
  "Model structure" = "Exposure",
  "Forecast performance" = "Outcome",
  "Forecast unit" = "Adjusted for confounding",
  "Target characteristics" = "Adjusted as proxy",
  "Forecast date" = "Observed",
  "Forecast" = "Observed",
  "Target data" = "Observed",
  "Forecast producer" = "Latent",
  "Forecasting process" = "Latent",
  "Epidemic dynamics" = "Latent",
  "Observation process" = "Latent"
)
role_levels <- c("Exposure", "Outcome", "Adjusted for confounding",
                 "Adjusted as proxy", "Observed", "Latent")
dag_labels <- c(
  "Model structure" = "Model structure",
  "Forecast performance" = "Forecast performance\n(LWIS)",
  "Forecast unit" = "Forecast unit\n(country, horizon,\noutcome)",
  "Forecast date" = "Forecast date",
  "Target characteristics" = "Target characteristics\n(incidence, growth,\nvariant phase)",
  "Forecast" = "Forecast",
  "Target data" = "Target data",
  "Forecast producer" = "Forecast producer",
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
