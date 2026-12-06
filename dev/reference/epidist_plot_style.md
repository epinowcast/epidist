# The colour palette, colour scale and theme of the package plots

The package plots share a palette, a discrete colour scale and a theme.
They are exported so that packages extending `epidist` can draw plots in
the same style.

`epidist_palette()` gives the Okabe-Ito palette, ordered so that the
first two colours are the blue and green the vignettes use for the
primary and secondary events. It is colour blind friendly and holds
eight colours.

`scale_colour_epidist()` uses the palette when it holds enough colours
and the viridis palette otherwise. By default it covers both the
`colour` and the `fill` aesthetic, so that a variable mapped to each
gets one legend.

`theme_epidist()` is
[`ggplot2::theme_minimal()`](https://ggplot2.tidyverse.org/reference/ggtheme.html)
with the legend below the plot, no minor grid lines and bold facet
labels.

## Usage

``` r
epidist_palette()

scale_colour_epidist(..., aesthetics = c("colour", "fill"))

scale_color_epidist(..., aesthetics = c("colour", "fill"))

theme_epidist()
```

## Arguments

- ...:

  Passed to
  [`ggplot2::discrete_scale()`](https://ggplot2.tidyverse.org/reference/discrete_scale.html).

- aesthetics:

  The aesthetics the scale covers.

## Value

A character vector of colours from `epidist_palette()`, a `ggplot2`
scale from `scale_colour_epidist()` and a `ggplot2` theme from
`theme_epidist()`.

## See also

Other plot:
[`plot.epidist_delay_draws()`](https://epidist.epinowcast.org/dev/reference/plot.epidist_delay_draws.md),
[`plot_delays()`](https://epidist.epinowcast.org/dev/reference/plot_delays.md),
[`plot_delays.default()`](https://epidist.epinowcast.org/dev/reference/plot_delays.default.md),
[`plot_delays.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/plot_delays.epidist_fit.md),
[`plot_delays.epidist_linelist_data()`](https://epidist.epinowcast.org/dev/reference/plot_delays.epidist_linelist_data.md),
[`plot_delays.list()`](https://epidist.epinowcast.org/dev/reference/plot_delays.list.md),
[`plot_events()`](https://epidist.epinowcast.org/dev/reference/plot_events.md)

## Examples

``` r
epidist_palette()
#> [1] "#56B4E9" "#009E73" "#E69F00" "#CC79A7" "#0072B2" "#D55E00" "#F0E442"
#> [8] "#999999"

df <- data.frame(x = 1:3, y = 1:3, group = c("a", "b", "c"))
ggplot2::ggplot(df, ggplot2::aes(x, y, colour = group)) +
  ggplot2::geom_point() +
  scale_colour_epidist() +
  theme_epidist()
```
