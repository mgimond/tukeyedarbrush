# Interactive Linked Brushing for Residual-Fit Spread (RFS) Plots

`eda_rfs_brush` launches an interactive Shiny application linking a raw
data view (jitter plot for univariate grouped data, or scatter plot with
fitted model for bivariate regressions) to side-by-side Residual-Fit
Spread quantile panels.

## Usage

``` r
eda_rfs_brush(
  dat,
  x = NULL,
  grp = NULL,
  p = 1,
  px = 1,
  py = 1,
  poly = 1,
  tukey = FALSE,
  base = exp(1),
  stat = mean,
  inner = 0.9,
  q = TRUE,
  qtype = 5,
  grey = 0.6,
  xlab = NULL,
  ylab = NULL
)
```

## Arguments

- dat:

  A univariate data frame, or a fitted model object of class `lm` or
  `eda_lm`.

- x:

  Unquoted continuous variable column (if `dat` is a data frame).

- grp:

  Unquoted categorical grouping column (if `dat` is a data frame).

- p:

  Numeric; initial power transformation exponent passed to
  [`eda_re`](https://mgimond.github.io/tukeyedar/reference/eda_re.html)
  (applies to univariate data frames only; defaults to `1`).

- px:

  Numeric; initial power transformation exponent for the predictor `x`
  (applies to bivariate models only; defaults to `1`).

- py:

  Numeric; initial power transformation exponent for the response `y`
  (applies to bivariate models only; defaults to `1`).

- poly:

  Integer; initial polynomial order from `0` to `5` (applies to
  bivariate models only). When omitted, inferred from `dat`.

- tukey:

  Logical; initial setting for Tukey power transformation vs Box-Cox
  (defaults to `FALSE`).

- base:

  Numeric; base used with [`log()`](https://rdrr.io/r/base/Log.html)
  when `p = 0`, `px = 0`, or `py = 0` (defaults to `exp(1)`).

- stat:

  Summary statistic function used to fit group locations and center
  fitted values: `mean` (default) or `median`.

- inner:

  Fraction of inner residuals highlighted when `q = TRUE` and used to
  compute the residual spread (defaults to `0.9`).

- q:

  Logical; if `TRUE`, shades the inner `inner` quantile region on both
  RFS panels (defaults to `TRUE`).

- qtype:

  Integer between 1 and 9 specifying the quantile algorithm (defaults to
  `5`).

- grey:

  Grey level applied to plot borders and axis annotations (`0` to `1`,
  with `1` = black).

- xlab:

  Optional label for the grouping/predictor axis in the raw data plot.

- ylab:

  Optional label for the response variable.

## Value

Launches an interactive Shiny application in the default web browser or
RStudio viewer pane. When exited via the **Done** button, invisibly
returns a `data.frame` of the currently brushed observations containing:

- `id`: Integer observation index.

- `raw_x` and `raw_y`: Predictor/group and response values.

- `group`: Group label (for univariate data frames).

- `fit_centered`: Fitted value minus the centering statistic.

- `residual`: Observation residual (`y - fit`).

- `f_fit` and `f_res`: Fractional f-values in each RFS panel.

If no points are brushed, a 0-row `data.frame` is returned.

## Details

For bivariate models (`lm` or `eda_lm`), enabling
`Show Inner 90% Region` (`q = TRUE`) draws a diagonal shaded ribbon
around the fitted curve on the scatter plot, bounded by the lower and
upper quantiles of the **residuals** (`inner = 0.9` by default). This
directly mirrors the horizontal residual band in the RFS panels so you
can see which observations fall inside or outside the core residual
spread.

## See also

[`eda_rfs`](https://mgimond.github.io/tukeyedar/reference/eda_rfs.html),
[`eda_lm_brush`](https://mgimond.github.io/tukeyedarbrush/reference/eda_lm_brush.md),
[`eda_qq_dens_brush`](https://mgimond.github.io/tukeyedarbrush/reference/eda_qq_dens_brush.md),
[`eda_sym_brush`](https://mgimond.github.io/tukeyedarbrush/reference/eda_sym_brush.md)

## Examples

``` r
if (FALSE) { # \dontrun{
library(tukeyedar)
library(tukeyedarbrush)
library(shiny)

# Univariate grouped example
sel1 <- eda_rfs_brush(mtcars, mpg, cyl)

# Bivariate regression example (2nd-order polynomial carries over)
M1 <- eda_lm(mtcars, hp, mpg, poly = 2)
sel2 <- eda_rfs_brush(M1)
} # }
```
