# The delay distribution family of a model's family

The default method drops the model prefix of the custom families
`epidist` builds, so `latent_lognormal` gives `lognormal`.

## Usage

``` r
epidist_delay_family(family, ...)

# Default S3 method
epidist_delay_family(family, ...)
```

## Arguments

- family:

  A `brms` family, or anything
  [`brms::brmsfamily()`](https://paulbuerkner.com/brms/reference/brmsfamily.html)
  accepts, such as `"lognormal"`.

- ...:

  Additional arguments passed to methods.

## Value

A list with the delay distribution `name`, such as `"lognormal"`, and
its distributional parameters `dpars`.

## Details

Packages that build their own models on `epidist` can add a class to
their custom family and a method for it that returns
`list(name, dpars)`. Then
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
[`epidist_family_dist()`](https://epidist.epinowcast.org/dev/reference/epidist_family_dist.md),
[`epidist_family_dpars()`](https://epidist.epinowcast.org/dev/reference/epidist_family_dpars.md),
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
