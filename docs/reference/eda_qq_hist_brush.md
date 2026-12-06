# Interactive Linked Brushing for Q-Q and Stacked Histogram Distributions

`eda_qq_hist_brush` launches an interactive Shiny application featuring
side-by-side linked brushing between an empirical Q-Q (or Tukey M-D)
plot and vertically stacked histograms.

## Usage

``` r
eda_qq_hist_brush(
  x,
  y = NULL,
  fac = NULL,
  p = 1,
  tukey = FALSE,
  md = FALSE,
  bins = 10,
  inner = 0.75,
  grey = 0.6,
  xlab = NULL,
  ylab = NULL,
  ...
)
```

## Arguments

- x:

  A numeric vector, or a data frame containing continuous and
  categorical variables.

- y:

  A numeric vector, or unquoted column name if `x` is a data frame.

- fac:

  Unquoted categorical factor column name if `x` is a data frame.

- p:

  Numeric; initial power transformation exponent passed to
  [`eda_qq`](https://mgimond.github.io/tukeyedar/reference/eda_qq.html)
  (defaults to `1`).

- tukey:

  Logical; initial setting for Tukey power transformation vs Box-Cox
  (defaults to `FALSE`).

- md:

  Logical; if `TRUE`, initializes the left panel as a Tukey
  Mean-Difference plot (defaults to `FALSE`).

- bins:

  Integer; number of histogram bins (defaults to `10`).

- inner:

  Fraction of inner data captured by the quantile shading box (defaults
  to `0.75`).

- grey:

  Grey level applied to plot borders and axis annotations (`0` to `1`,
  with `1` = black).

- xlab:

  Label for the x-variable. Defaults to the variable or factor level
  name.

- ylab:

  Label for the y-variable. Defaults to the variable or factor level
  name.

- ...:

  Additional data-processing arguments passed directly to
  [`eda_qq`](https://mgimond.github.io/tukeyedar/reference/eda_qq.html)
  (e.g., `base`, `fx`, `fy`, `q.type`, or `switch`).

## Value

Launches an interactive Shiny application in the default web browser or
RStudio viewer pane. When exited via the **Done** button, invisibly
returns a `data.frame` of the currently brushed quantile pairs with
columns:

- `id`: Integer index of the matched quantile pair.

- Two numeric columns named after the input variables (or factor
  levels), containing the quantile values under the active power
  transformation.

The returned object also includes `p` and `tukey` attributes recording
the transformation settings active at export. If no points are brushed,
a 0-row `data.frame` is returned.

## Details

The function uses `tukeyedar::eda_qq(..., plot = FALSE)` as a reactive
data-preparation engine to perform missing value removal, power
transformations (`p`), axis formula evaluations (`fx`, `fy`), and
quantile interpolation across unequal batch sizes.

**Note on Graphical Parameters:** Graphical rendering parameters of
[`eda_qq`](https://mgimond.github.io/tukeyedar/reference/eda_qq.html)
(such as `pch`, `p.col`, `qcol`, or `tails`) are ignored during the data
prep step because `plot = FALSE` disables `eda_qq`'s internal static
graphics engine.

Clicking **Done** closes the application and invisibly returns the
selected quantile pairs to the R session.

## See also

[`eda_qq`](https://mgimond.github.io/tukeyedar/reference/eda_qq.html),
[`eda_qq_dens_brush`](https://mgimond.github.io/tukeyedarbrush/reference/eda_qq_dens_brush.md)

## Examples

``` r
if (FALSE) { # \dontrun{
library(tukeyedar)
library(tukeyedarbrush)
library(shiny)

singer <- lattice::singer
bass2  <- subset(singer, voice.part == "Bass 2", select = height, drop = TRUE)
tenor1 <- subset(singer, voice.part == "Tenor 1", select = height, drop = TRUE)

eda_qq_hist_brush(bass2, tenor1, xlab = "Bass 2", ylab = "Tenor 1")

# To save selected points to data frame:
sel <- eda_qq_hist_brush(bass2, tenor1)
sel
attributes(sel)
} # }
```
