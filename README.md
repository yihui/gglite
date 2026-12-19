# gglite

<!-- badges: start -->

[![R-CMD-check](https://github.com/yihui/gglite/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/yihui/gglite/actions/workflows/R-CMD-check.yaml)
[![gglite on
r-universe](https://yihui.r-universe.dev/badges/gglite)](https://yihui.r-universe.dev/gglite)
[![Build
site](https://github.com/yihui/gglite/actions/workflows/litedown-site.yml/badge.svg)](https://github.com/yihui/gglite/actions/workflows/litedown-site.yml)

<!-- badges: end -->

**gglite** is a lightweight R interface to the [AntV
G2](https://g2.antv.antgroup.com/) JavaScript visualization library. It brings a
[Grammar of Graphics](https://link.springer.com/book/9780387245447)-style API,
inspired by **ggplot2**, to interactive browser-based charts, with only one
required R package dependency.

## Install

Install the latest development version from r-universe:

``` r
install.packages('gglite', repos = 'https://yihui.r-universe.dev')
```

## Quick start

A scatterplot of penguin bill length vs depth, colored by species and faceted by
island:

``` r
library(gglite)

g2(penguins, bill_len ~ bill_dep, color = ~ species) |>
  facet_rect(~ island)
```

## What you can build

**gglite** includes 35+ mark types, from points, lines, and bars to heatmaps,
Sankey diagrams, and treemaps. Customize scales, coordinate systems, themes,
transforms, facets, and animations; add axes, legends, titles, labels, and
tooltips. Built-in interactions include highlighting, selection, brushing, and
filtering.

Charts render in R Markdown, [**litedown**](https://github.com/yihui/litedown),
Quarto, Jupyter with the R kernel, and Shiny, or as standalone HTML for a
browser preview.

Explore examples and documentation on the [package
site](https://pkg.yihui.org/gglite/), or try **gglite** in the [webR
playground](https://pkg.yihui.org/gglite/playground/) without installing it.

## Related work

Other R packages also provide interfaces to AntV's visualization libraries:

- [**g2r**](https://github.com/devOpifex/g2r), by (the always amazing) John
  Coene, wraps G2 with its own grammar-of-graphics API (`g2()`, `asp()`,
  `fig_*()`, and `gauge_*()`).
- [**rg2**](https://github.com/glfeng318/rg2) is another direct G2 binding,
  using a more spec-oriented API such as `encode()` and `g2_point()`.
- [**g2plot**](https://github.com/GOUYONGCHAO/g2plot) wraps AntV G2Plot, a
  higher-level chart library built on G2, and exposes chart-type-oriented
  functions.
- [**golly**](https://github.com/nteetor/golly) is an earlier, explicitly
  work-in-progress R toolset for the G2 visualization grammar.

**gglite** differs in providing a ggplot2-style API with formulas, while keeping
its required R-package dependencies minimal.
