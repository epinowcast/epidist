# The delay distribution family of a model's family

The summaries, plots and simulations of delay draws need the delay
distribution behind a model's family. The families `epidist` builds are
`brms` custom families named after the model and the delay distribution,
such as `latent_lognormal`, and the default method returns the delay
distribution part of that name.

## Usage

``` r
epidist_delay_family(family, ...)

# Default S3 method
epidist_delay_family(family, ...)
```

## Arguments

- family:

  A `brms` family.

- ...:

  Additional arguments passed to methods.

## Value

A list with the delay distribution `name`, such as `"lognormal"`, and
its distributional parameters `dpars`.

## Details

Packages that build their own models on `epidist` with a custom family
can add a class to that family and a method for it, so that
[`delay_summary_draws()`](https://epidist.epinowcast.org/dev/reference/delay_summary_draws.md)
and
[`add_summaries()`](https://epidist.epinowcast.org/dev/reference/add_summaries.md)
work on their fits without a `family` argument.

## See also

Other postprocess:
[`add_summaries()`](https://epidist.epinowcast.org/dev/reference/add_summaries.md),
[`as_dist_spec.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/as_dist_spec.epidist_fit.md),
[`delay_parameter_draws()`](https://epidist.epinowcast.org/dev/reference/delay_parameter_draws.md),
[`delay_summary_draws()`](https://epidist.epinowcast.org/dev/reference/delay_summary_draws.md),
[`epidist_delay_draws`](https://epidist.epinowcast.org/dev/reference/epidist_delay_draws.md),
[`epidist_draw_index()`](https://epidist.epinowcast.org/dev/reference/epidist_draw_index.md),
[`epidist_strata()`](https://epidist.epinowcast.org/dev/reference/epidist_strata.md)

## Examples

``` r
epidist_delay_family(brms::lognormal())
#> $name
#> [1] "lognormal"
#> 
#> $dpars
#> [1] "mu"    "sigma"
#> 
```
