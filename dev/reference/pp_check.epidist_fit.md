# Posterior predictive checks of a fit from [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)

As
[`brms::pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html).
When the model type leaves rows out (see
[`epidist_excluded_rows()`](https://epidist.epinowcast.org/dev/reference/epidist_excluded_rows.md)),
the observations and predictions of those rows are dropped and the plot
is drawn with the `bayesplot` function for `type`, `ppc_<type>()`.
Further arguments, such as `group`, then go to that function rather than
through
[`brms::pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html).

## Usage

``` r
# S3 method for class 'epidist_fit'
pp_check(object, type = "dens_overlay", ndraws = NULL, newdata = NULL, ...)
```

## Arguments

- object:

  A fit from
  [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md).

- type:

  The type of check, a `bayesplot` `ppc_` function without its prefix,
  as in
  [`brms::pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html).
  Defaults to `"dens_overlay"`.

- ndraws:

  The number of draws to plot. If `NULL`, the default, as in
  [`brms::pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html),
  and 10 when rows are left out.

- newdata:

  Optional new data, as in
  [`brms::log_lik()`](https://mc-stan.org/rstantools/reference/log_lik.html).

- ...:

  Passed to
  [`brms::pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html),
  or to the `bayesplot` function when rows are left out.

## Value

A `ggplot` object.

## See also

Other fit:
[`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md),
[`epidist_excluded_rows()`](https://epidist.epinowcast.org/dev/reference/epidist_excluded_rows.md),
[`epidist_excluded_rows.default()`](https://epidist.epinowcast.org/dev/reference/epidist_excluded_rows.default.md),
[`epidist_fit_args()`](https://epidist.epinowcast.org/dev/reference/epidist_fit_args.md),
[`epidist_fit_args.default()`](https://epidist.epinowcast.org/dev/reference/epidist_fit_args.default.md),
[`log_lik.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/log_lik.epidist_fit.md),
[`posterior_epred.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/posterior_epred.epidist_fit.md),
[`posterior_predict.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/posterior_predict.epidist_fit.md),
[`predictive_error.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/predictive_error.epidist_fit.md),
[`update.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/update.epidist_fit.md)
