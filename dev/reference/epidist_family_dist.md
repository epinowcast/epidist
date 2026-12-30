# The R distribution functions of a delay family

Gives the distribution, density, quantile and random generation
functions of a delay family, and maps its `brms` distributional
parameters to the arguments of those functions. `brms` gives `mu` as the
mean of the gamma, Weibull and exponential families and as the mean of
the log delay for the lognormal, so for example the gamma `mu` and
`shape` become the `shape` and `rate` of
[`stats::pgamma()`](https://rdrr.io/r/stats/GammaDist.html). The
generalised gamma family,
[`gengamma()`](https://epidist.epinowcast.org/dev/reference/gengamma.md),
uses the Stacy form of
[`flexsurv::pgengamma.orig()`](https://chjackson.github.io/flexsurv/reference/GenGamma.orig.html).

## Usage

``` r
epidist_family_dist(family)
```

## Arguments

- family:

  A model fit with
  [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md),
  a `brms` family, an `epidist` family such as
  [`gengamma()`](https://epidist.epinowcast.org/dev/reference/gengamma.md),
  or the name of one. The delay distribution is found with
  [`epidist_delay_family()`](https://epidist.epinowcast.org/dev/reference/epidist_delay_family.md).

## Value

A list with:

- `name`: the name of the delay distribution, such as `"lognormal"`.

- `dpars`: its `brms` distributional parameters, in order.

- `dist`: the `primarycensored` name of its distribution function, such
  as `"plnorm"`.

- `p`, `d`, `q` and `r`: the distribution, density, quantile and random
  generation functions.

- `args`: a function of a named list of the `brms` parameters returning
  the named list of arguments `p`, `d`, `q` and `r` take.

## Details

Packages that build their own models on `epidist` can use this to work
with the delay distribution of a fit, for example to build daily
probability mass functions with
[`primarycensored::dpcens()`](https://primarycensored.epinowcast.org/reference/dprimarycensored.html).

## See also

Other postprocess:
[`add_summaries()`](https://epidist.epinowcast.org/dev/reference/add_summaries.md),
[`as_dist_spec.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/as_dist_spec.epidist_fit.md),
[`delay_parameter_draws()`](https://epidist.epinowcast.org/dev/reference/delay_parameter_draws.md),
[`delay_summary_draws()`](https://epidist.epinowcast.org/dev/reference/delay_summary_draws.md),
[`epidist_delay_draws`](https://epidist.epinowcast.org/dev/reference/epidist_delay_draws.md),
[`epidist_delay_family()`](https://epidist.epinowcast.org/dev/reference/epidist_delay_family.md),
[`epidist_draw_index()`](https://epidist.epinowcast.org/dev/reference/epidist_draw_index.md),
[`epidist_family_dpars()`](https://epidist.epinowcast.org/dev/reference/epidist_family_dpars.md),
[`epidist_strata()`](https://epidist.epinowcast.org/dev/reference/epidist_strata.md)

## Examples

``` r
dist <- epidist_family_dist("lognormal")
args <- dist$args(list(mu = 1.5, sigma = 0.4))
do.call(dist$d, c(list(c(1, 5, 10)), args))
#> [1] 0.0008814892 0.1921435047 0.0133241215

# The gamma takes the rate as its second argument
epidist_family_dist(Gamma(link = "log"))$args(list(mu = 4, shape = 2))
#> $shape
#> [1] 2
#> 
#> $rate
#> [1] 0.5
#> 
```
