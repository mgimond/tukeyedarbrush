# Interactive Linked Brushing for Linear & Polynomial Regression

`eda_lm_brush` launches an interactive Shiny application featuring a 2x2
grid of linked plots accompanying
[`eda_lm`](https://mgimond.github.io/tukeyedar/reference/eda_lm.html): a
scatter plot with polynomial fit, a residual-dependence plot, a
residual-fit plot, and a jittered variability decomposition plot.

## Usage

``` r
eda_lm_brush(
  dat,
  x,
  y,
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

  Data frame containing `x` and `y`.

- x:

  Unquoted column name (or numeric vector if `dat` is omitted) assigned
  to the x-axis.

- y:

  Unquoted column name (or numeric vector if `dat` is omitted) assigned
  to the y-axis.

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
with `poly`, `px`, `py`, and `tukey` attributes.

## Details

![](figures/qq_lm_brush_man.png)

## See also

[`eda_lm`](https://mgimond.github.io/tukeyedar/reference/eda_lm.html),
[`plot.eda_lm`](https://mgimond.github.io/tukeyedar/reference/plot.eda_lm.html),
[`eda_vd`](https://mgimond.github.io/tukeyedar/reference/eda_vd.html)

## Examples

``` r
if (FALSE) { # \dontrun{
library(tukeyedar)
library(tukeyedarbrush)

sel <- eda_lm_brush(mtcars, hp, mpg)
sel
} # }
```
