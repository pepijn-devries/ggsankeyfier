library(ggplot2)
library(ggsankeyfier)
library(dplyr)
library(tibble)

flows <- tribble(
  ~source, ~middle, ~target, ~weight, ~flow_colour,
  "A",     "D",     "G",      4,       "blue",
  "A",     "E",     "H",      3,       "blue",
  "B",     "E",     "I",      2,       "orange",
  "B",     "F",     "I",      4,       "orange",
  "C",     "F",     "H",      3,       "green"
)

sankey_data <- pivot_stages_longer(
  data = flows,
  stages_from = c("source", "middle", "target"),
  values_from = "weight",
  additional_aes_from = "flow_colour"
) |>
  arrange(flow_colour, node)

pos <- position_sankey(
  width = 0.10,
  v_space = "auto",
  order = "as_is"
)
pos2 <- position_sankey(
  width = 0.15,
  v_space = "auto",
  order = "as_is"
)

logo_plot <- ggplot(
  sankey_data,
  aes(
    x = stage,
    y = weight,
    group = node,
    connector = connector,
    edge_id = edge_id
  )
) +

  # Flow ribbons
  geom_sankeyedge(
    aes(fill = flow_colour),
    position = pos2,
    ncp = 80,
    slope = 0.5
  ) +

  # Nodes
  geom_sankeynode(
    position = pos,
    fill = "#26364ADD",
    colour = NA
  ) +

  scale_fill_manual(
    values = c(
      blue   = "#2878C7",
      orange = "#F28E2B",
      green  = "#15966F"
    )
  ) +

  theme_void() +

  theme(
    legend.position = "none",
    plot.background = element_rect(
      fill = "transparent",
      colour = NA
    ),
    panel.background = element_rect(
      fill = "transparent",
      colour = NA
    ),
    plot.margin = margin(15, 15, 15, 15)
  )
logo_plot
ggsave("../logo/logo.svg")
