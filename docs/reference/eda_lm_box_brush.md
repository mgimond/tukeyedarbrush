# Interactive Linked Brushing for Regression and Grouped Boxplots

`eda_lm_box_brush` launches an interactive Shiny application linking a
scatter plot with polynomial fit on the left with vertically stacked
grouped boxplots (for `x` and `y`) on the right. Brushing observations
in any of the three panels highlights the exact matching observations
across all three plots and recomputes the regression line for the
selected subset.

## Usage

``` r
eda_lm_box_brush(
  dat,
  x,
  y,
  grp = NULL,
  px = 1,
  py = 1,
  poly = 1,
  tukey = FALSE,
  base = exp(1),
  grey = 0.6,
  xlab = NULL,
  ylab = NULL
)
```

## Arguments

- dat:

  A `data.frame` containing `x`, `y`, and at least one factor or
  character column for the grouping pull-down menu.

- x:

  Unquoted numeric column name in `dat` assigned to the x-axis.

- y:

  Unquoted numeric column name in `dat` assigned to the y-axis.

- grp:

  Optional unquoted factor or character column name in `dat` to
  pre-select in the right-panel grouping pull-down menu. Defaults to the
  first eligible column found.

- px:

  Numeric; initial power transformation exponent for `x` (defaults to
  `1`).

- py:

  Numeric; initial power transformation exponent for `y` (defaults to
  `1`).

- poly:

  Integer; initial polynomial order from `0` to `5` (defaults to `1`).

- tukey:

  Logical; if `TRUE`, uses Tukey's power transformation instead of
  Box-Cox (defaults to `FALSE`).

- base:

  Numeric; base used with [`log()`](https://rdrr.io/r/base/Log.html)
  when `px = 0` or `py = 0` (defaults to `exp(1)`).

- grey:

  Numeric; grey level applied to plot borders and axis annotations (`0`
  to `1`, with `1` = black).

- xlab:

  Optional x-axis label. Defaults to the name of `x`.

- ylab:

  Optional y-axis label. Defaults to the name of `y`.

## Value

Launches an interactive Shiny application. When exited via the **Done**
button, invisibly returns a `data.frame` of the currently brushed
observations (`id`, `x`, `y`, `fitted`, `residuals`, `fit_centered`),
with `poly`, `px`, `py`, `tukey`, and `grp` attributes.

## See also

[`eda_lm_brush`](https://mgimond.github.io/tukeyedarbrush/reference/eda_lm_brush.md),
[`eda_qq_box_brush`](https://mgimond.github.io/tukeyedarbrush/reference/eda_qq_box_brush.md),
[`eda_lm`](https://mgimond.github.io/tukeyedar/reference/eda_lm.html)

## Examples

``` r
if (FALSE) { # \dontrun{
library(tukeyedar)
library(tukeyedarbrush)

df <- mtcars
df$cyl_f  <- factor(df$cyl)
df$gear_f <- factor(df$gear)

sel <- eda_lm_box_brush(df, hp, mpg)
sel
} # }
```
