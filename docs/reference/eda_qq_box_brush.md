# Interactive Linked Brushing for Q-Q and Grouped Boxplots

`eda_qq_box_brush` launches an interactive Shiny application linking an
empirical Q-Q (or Tukey M-D) plot on the left with vertically stacked
grouped boxplots and jittered observations on the right. Brushing works
in both directions: sweeping the Q-Q plot highlights matching value
ranges in both grouped boxplots, while sweeping either boxplot
highlights the corresponding quantile slice in the Q-Q plot and the
matching quantile range in the other grouped boxplot.

## Usage

``` r
eda_qq_box_brush(
  dat,
  x,
  fac,
  grp = NULL,
  p = 1,
  tukey = FALSE,
  md = FALSE,
  inner = 0.75,
  grey = 0.6,
  xlab = NULL,
  ylab = NULL,
  ...
)
```

## Arguments

- dat:

  A long-form `data.frame` containing the continuous variable, the
  two-level batch factor (`fac`), and one or more additional factor or
  character columns for the pull-down menu.

- x:

  Unquoted continuous variable column name in `dat`.

- fac:

  Unquoted two-level grouping factor column name in `dat` defining the
  two batches compared in the Q-Q plot.

- grp:

  Optional unquoted factor or character column name in `dat` to
  pre-select in the right-panel grouping pull-down menu. Defaults to the
  first eligible column found.

- p:

  Numeric; initial power transformation exponent passed to
  [`eda_qq`](https://mgimond.github.io/tukeyedar/reference/eda_qq.html)
  and
  [`eda_re`](https://mgimond.github.io/tukeyedar/reference/eda_re.html)
  (defaults to `1`).

- tukey:

  Logical; initial setting for Tukey power transformation vs Box-Cox
  (defaults to `FALSE`).

- md:

  Logical; if `TRUE`, initializes the left panel as a Tukey
  Mean-Difference plot (defaults to `FALSE`).

- inner:

  Fraction of inner data captured by the quantile shading box (defaults
  to `0.75`).

- grey:

  Grey level applied to plot borders and axis annotations (`0` to `1`,
  with `1` = black).

- xlab:

  Optional label for the x-axis batch. Defaults to the batch level name
  returned by `eda_qq`.

- ylab:

  Optional label for the y-axis batch. Defaults to the batch level name
  returned by `eda_qq`.

- ...:

  Additional data-processing arguments passed directly to
  [`eda_qq`](https://mgimond.github.io/tukeyedar/reference/eda_qq.html)
  (e.g., `base`, `q.type`, or `switch`).

## Value

Launches an interactive Shiny application. When exited via the **Done**
button, invisibly returns a `data.frame` of the currently highlighted
quantile pairs (`id` and the two batch columns), with `p`, `tukey`, and
`grp` attributes. If no points are selected, a 0-row `data.frame` is
returned.

## See also

[`eda_qq`](https://mgimond.github.io/tukeyedar/reference/eda_qq.html),
[`eda_qq_hist_brush`](https://mgimond.github.io/tukeyedarbrush/reference/eda_qq_hist_brush.md),
[`eda_qq_dens_brush`](https://mgimond.github.io/tukeyedarbrush/reference/eda_qq_dens_brush.md)

## Examples

``` r
if (FALSE) { # \dontrun{
library(tukeyedar)
library(tukeyedarbrush)

df <- subset(mtcars, am %in% c(0, 1))
df$trans <- factor(df$am, labels = c("Auto", "Manual"))
df$cyl_f <- factor(df$cyl)
df$gear_f <- factor(df$gear)

sel <- eda_qq_box_brush(df, mpg, trans)
sel
} # }
```
