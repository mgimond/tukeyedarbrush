
<!-- README.md is generated from README.Rmd. Please edit that file -->

# tukeyedarbrush

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/mgimond/tukeyedarbrush/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/mgimond/tukeyedarbrush/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

`tukeyedarbrush` provides interactive Shiny brushing tools built on top
of [`tukeyedar`](https://github.com/mgimond/tukeyedar) for exploratory
data analysis.

## Installation

You can install the development version of `tukeyedarbrush` from GitHub
with:

``` r
# install.packages("remotes")
remotes::install_github("mgimond/tukeyedarbrush")
```

## Available Functions

Each function in `tukeyedarbrush` launches an interactive Shiny app with
linked brushing, real-time parameter controls, and a **Done** button
that closes the app and invisibly returns the selected observations as a
`data.frame`.

| Function | `tukeyedar` Counterpart | Description | Quick Example |
|:---|:---|:---|:---|
| `eda_qq_dens_brush()` and `eda_qq_hist_brush()` | `eda_qq()` | Empirical Q–Q plot linked to a density or histogram view for comparing two distributions. | `eda_qq_dens_brush(x, y)` |
| `eda_qq_box_brush()` | `eda_qq()` | Empirical Q–Q (or Tukey M–D) plot bidirectionally linked to stacked, jittered grouped boxplots for both batches, with power transformation (`p`) and grouping controls. | `eda_qq_box_brush(df, mpg, trans)` |
| `eda_sym_brush()` | `eda_sym()` | Symmetry Q–Q plot linked to a toggleable histogram or kernel density plot with power transformation (`p`). | `eda_sym_brush(x)` |
| `eda_rfs_brush()` | `eda_rfs()` | Three-way linked Residual–Fit Spread brushing for univariate grouped data or bivariate `lm` / `eda_lm` models. | `eda_rfs_brush(mtcars, mpg, cyl)` |
| `eda_lm_brush()` | `eda_lm()` | 2×2 linked brushing across scatter/polynomial fit, R–D, R–F, and variability decomposition plots. | `eda_lm_brush(mtcars, hp, mpg)` |
| `eda_lm_box_brush()` | `eda_lm()` | Three-way linked brushing across a scatter/polynomial fit plot and stacked, jittered grouped boxplots for `x` and `y`, with an optional subset regression fit. | `eda_lm_box_brush(df, hp, mpg)` |

## Examples

The following example compares the heights of **Bass 2** and **Tenor 1**
singers from `lattice::singer`:

``` r
library(tukeyedar)
library(tukeyedarbrush)

singer <- lattice::singer
bass2  <- subset(singer, voice.part == "Bass 2", select = height, drop = TRUE)
tenor1 <- subset(singer, voice.part == "Tenor 1", select = height, drop = TRUE)

eda_qq_dens_brush(bass2, tenor1, xlab = "Bass 2", ylab = "Tenor 1")
```

![](man/figures/qq_dens_brush_example.png) This next example explores
the regression model diagnostics while interactively linking points
across plots.

``` r
sel <- eda_lm_brush(mtcars, hp, mpg)
```

![](man/figures/qq_lm_brush_example.png) This next example generates a
regression model subset for the observations selected in the boxplots.

``` r
df <- mtcars
df$cyl_f  <- factor(df$cyl)
df$gear_f <- factor(df$gear)
eda_lm_box_brush(df, hp, mpg)
```

![](man/figures/eda_lm_box_brush.png)
