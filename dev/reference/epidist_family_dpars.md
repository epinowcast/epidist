# The parameters of a delay family from its mean and standard deviation

Gives the `brms` distributional parameters of the delay distribution
with a given mean and standard deviation, for example to simulate from
it. The parameters are on their natural scale and not on the scale of a
link. They can be passed to the `args` function of
[`epidist_family_dist()`](https://epidist.epinowcast.org/dev/reference/epidist_family_dist.md).

## Usage

``` r
epidist_family_dpars(family, mean, sd)
```

## Arguments

- family:

  A delay family, as for
  [`epidist_family_dist()`](https://epidist.epinowcast.org/dev/reference/epidist_family_dist.md).
  One of the lognormal, gamma, Weibull and exponential families. The
  mean and standard deviation do not fix the parameters of a generalised
  gamma.

- mean, sd:

  The mean and standard deviation of the delay, each a single positive
  number. The exponential has one parameter, so `sd` is not used for it
  and can be left out.

## Value

A named list of the `brms` parameters.

## See also

Other postprocess:
[`add_summaries()`](https://epidist.epinowcast.org/dev/reference/add_summaries.md),
[`as_dist_spec.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/as_dist_spec.epidist_fit.md),
[`delay_parameter_draws()`](https://epidist.epinowcast.org/dev/reference/delay_parameter_draws.md),
[`delay_summary_draws()`](https://epidist.epinowcast.org/dev/reference/delay_summary_draws.md),
[`epidist_delay_draws`](https://epidist.epinowcast.org/dev/reference/epidist_delay_draws.md),
[`epidist_delay_family()`](https://epidist.epinowcast.org/dev/reference/epidist_delay_family.md),
[`epidist_draw_index()`](https://epidist.epinowcast.org/dev/reference/epidist_draw_index.md),
[`epidist_family_dist()`](https://epidist.epinowcast.org/dev/reference/epidist_family_dist.md),
[`epidist_strata()`](https://epidist.epinowcast.org/dev/reference/epidist_strata.md)

## Examples

``` r
dpars <- epidist_family_dpars("weibull", mean = 5, sd = 2)
dpars
#> $mu
#> [1] 5
#> 
#> $shape
#> [1] 2.695621
#> 

dist <- epidist_family_dist("weibull")
do.call(dist$r, c(list(10), dist$args(dpars)))
#>  [1] 2.691065 1.592497 2.731469 5.238323 6.771602 7.896130 4.470121 8.076366
#>  [9] 4.762943 5.054065
```
