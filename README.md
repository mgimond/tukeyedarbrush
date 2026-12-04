
<!-- README.md is generated from README.Rmd. Please edit that file -->

# tukeyedarbrush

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

## Features

### `eda_qq_dens_brush()`

Launches an interactive Shiny application featuring side-by-side linked
brushing between an empirical Q-Q plot and overlapping kernel density
distributions \[1\]:

- **Data preparation via `tukeyedar::eda_qq(..., plot = FALSE)`:**
  Handles missing value removal, power transformations (`p`), axis
  formula evaluations (`fx`, `fy`), and quantile interpolation across
  unequal batch sizes \[1\].
- **Linked Brushing:** Drag a rectangular selection box on the Q-Q plot
  (left) to highlight selected quantile pairs in orange and dynamically
  shade the corresponding quantile slices under the kernel density
  curves (right) \[1, 2\].
- **Tied Quantiles:** When brushed points share identical values
  (zero-width range), vertical indicator lines are drawn on the density
  curves instead of shaded sub-polygons \[1, 2\].

## Example

The example below compares the heights of **Bass 2** and **Tenor 1**
singers from `lattice::singer` \[1, 3\]:

``` r
library(tukeyedar)
library(tukeyedarbrush)
library(shiny)

singer <- lattice::singer
bass2  <- subset(singer, voice.part == "Bass 2", select = height, drop = TRUE)
tenor1 <- subset(singer, voice.part == "Tenor 1", select = height, drop = TRUE)

eda_qq_dens_brush(bass2, tenor1, xlab = "Bass 2", ylab = "Tenor 1")
```

<!-- Optional: Save your screenshot into man/figures/ and uncomment the line below -->

<!-- ![](man/figures/qq_dens_brush_example.png) -->
