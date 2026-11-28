# Package index

## Data Preparation & Example Datasets

Functions for preparing data and example data

- [`ecosystem_services`](https://pepijn-devries.github.io/ggsankeyfier/reference/ecosystem_services.md)
  [`ecosystem_services_pivot1`](https://pepijn-devries.github.io/ggsankeyfier/reference/ecosystem_services.md)
  [`ecosystem_services_pivot2`](https://pepijn-devries.github.io/ggsankeyfier/reference/ecosystem_services.md)
  : Data on risks to supply ecosystem services
- [`pivot_stages_longer()`](https://pepijn-devries.github.io/ggsankeyfier/reference/pivot_stages_longer.md)
  : Pivot wide data to long for plotting as Sankey

## Core Plot Layers (Geoms & Positioning)

Core geometry and positioning functions for ggplots

- [`GeomSankeysegment`](https://pepijn-devries.github.io/ggsankeyfier/reference/geom_sankeyedge.md)
  [`geom_sankeysegment()`](https://pepijn-devries.github.io/ggsankeyfier/reference/geom_sankeyedge.md)
  [`GeomSankeyedge`](https://pepijn-devries.github.io/ggsankeyfier/reference/geom_sankeyedge.md)
  [`geom_sankeyedge()`](https://pepijn-devries.github.io/ggsankeyfier/reference/geom_sankeyedge.md)
  : Sankey edges (flows)
- [`GeomSankeynode`](https://pepijn-devries.github.io/ggsankeyfier/reference/geom_sankeynode.md)
  [`geom_sankeynode()`](https://pepijn-devries.github.io/ggsankeyfier/reference/geom_sankeynode.md)
  : Bars representing nodes in a Sankey diagram
- [`PositionSankey`](https://pepijn-devries.github.io/ggsankeyfier/reference/position_sankey.md)
  [`position_sankey()`](https://pepijn-devries.github.io/ggsankeyfier/reference/position_sankey.md)
  : Position nodes and edges in a Sankey diagram

## Scales & Keys

Functions for creating custom scales and keys

- [`draw_key_sankeyedge()`](https://pepijn-devries.github.io/ggsankeyfier/reference/draw_key.md)
  [`draw_key_sankeynode()`](https://pepijn-devries.github.io/ggsankeyfier/reference/draw_key.md)
  : Key glyphs for legends
- [`scale_waist_continuous()`](https://pepijn-devries.github.io/ggsankeyfier/reference/scale_waist.md)
  [`scale_waist_datetime()`](https://pepijn-devries.github.io/ggsankeyfier/reference/scale_waist.md)
  [`scale_waist_binned()`](https://pepijn-devries.github.io/ggsankeyfier/reference/scale_waist.md)
  [`scale_waist_discrete()`](https://pepijn-devries.github.io/ggsankeyfier/reference/scale_waist.md)
  [`scale_waist_manual()`](https://pepijn-devries.github.io/ggsankeyfier/reference/scale_waist.md)
  [`scale_waist_identity()`](https://pepijn-devries.github.io/ggsankeyfier/reference/scale_waist.md)
  : Sankey edge waist line scales

## Stats & Extension Internals

Functions and internals for handling plot stats

- [`StatSankeyedge`](https://pepijn-devries.github.io/ggsankeyfier/reference/stat_sankey.md)
  [`stat_sankeyedge()`](https://pepijn-devries.github.io/ggsankeyfier/reference/stat_sankey.md)
  [`StatSankeynode`](https://pepijn-devries.github.io/ggsankeyfier/reference/stat_sankey.md)
  [`stat_sankeynode()`](https://pepijn-devries.github.io/ggsankeyfier/reference/stat_sankey.md)
  : Sankey stats
