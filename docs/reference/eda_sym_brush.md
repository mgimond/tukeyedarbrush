# Interactive Linked Brushing for Symmetry Q-Q and Distribution Plots

`eda_sym_brush` launches an interactive Shiny application featuring
side-by-side linked brushing between a symmetry Q-Q plot (left) and a
distribution plot (right) that can be toggled between a kernel density
curve and a histogram.

## Usage

``` r
eda_sym_brush(
  x,
  p = 1,
  tukey = FALSE,
  base = exp(1),
  dist_type = c("histogram", "density"),
  bins = 10,
  inner = 0.75,
  grey = 0.6,
  xlab = NULL
)
```

## Arguments

- x:

  A numeric vector.

- p:

  Numeric; initial power transformation exponent passed to
  [`eda_re`](https://mgimond.github.io/tukeyedar/reference/eda_re.html)
  (defaults to `1`).

- tukey:

  Logical; initial setting for Tukey power transformation vs Box-Cox
  (defaults to `FALSE`).

- base:

  Numeric; base used with [`log()`](https://rdrr.io/r/base/Log.html)
  when `p = 0` (defaults to `exp(1)`).

- dist_type:

  Character; initial distribution plot on the right panel, either
  `"histogram"` (default) or `"density"`.

- bins:

  Integer; initial number of histogram bins when
  `dist_type = "histogram"` (defaults to `10`).

- inner:

  Fraction of inner data captured by the symmetry quantile shading box
  (defaults to `0.75`).

- grey:

  Grey level applied to plot borders and axis annotations (`0` to `1`,
  with `1` = black).

- xlab:

  Optional label for the variable in the distribution plot and app
  title. Defaults to the name of `x`.

## Value

Launches an interactive Shiny application in the default web browser or
RStudio viewer pane. When exited via the **Done** button, invisibly
returns a `data.frame` of the currently brushed symmetry pairs with
columns:

- `id`: Integer index of the matched half-pair (from median outward).

- `lower_dist`: Distance from the median to the lower-half value.

- `upper_dist`: Distance from the median to the upper-half value.

- `val_low`: Corresponding value in the lower half of the distribution.

- `val_high`: Corresponding value in the upper half of the distribution.

The returned object also includes `p` and `tukey` attributes recording
the transformation settings active at export. If no points are brushed,
a 0-row `data.frame` is returned.

## Details

Following
[`eda_sym`](https://mgimond.github.io/tukeyedar/reference/eda_sym.html),
the batch is split at its median and the sorted distances from the
median in the lower half are plotted against the sorted distances from
the median in the upper half.

**Interactive Mechanics:**

- Brushing a 2D rectangular box on the Symmetry Q-Q plot (left panel)
  highlights the selected distance pairs in orange.

- The distribution panel (right) dynamically highlights both the
  corresponding lower-half and upper-half ranges on either side of the
  median (shown as a dashed vertical line).

- Use the radio button in the sidebar to toggle between a kernel density
  plot and a histogram.

- Clicking **Done** closes the application and invisibly returns the
  brushed pairs to the R session.

## See also

[`eda_sym`](https://mgimond.github.io/tukeyedar/reference/eda_sym.html),
[`eda_qq_dens_brush`](https://mgimond.github.io/tukeyedarbrush/reference/eda_qq_dens_brush.md),
[`eda_qq_hist_brush`](https://mgimond.github.io/tukeyedarbrush/reference/eda_qq_hist_brush.md)

## Examples

``` r
if (FALSE) { # \dontrun{
library(tukeyedar)
library(tukeyedarbrush)
library(shiny)

sel <- eda_sym_brush(rnorm(500), xlab = "Tenor 1 Height")
sel
attributes(sel)
} # }
```
