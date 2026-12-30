# Pointwise log-likelihood of a fit from [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)

Calls
[`brms::log_lik()`](https://mc-stan.org/rstantools/reference/log_lik.html)
and leaves out the rows the model type does not count as observations
(see
[`epidist_excluded_rows()`](https://epidist.epinowcast.org/dev/reference/epidist_excluded_rows.md)),
so [`loo::loo()`](https://mc-stan.org/loo/reference/loo.html) and
[`brms::loo()`](https://mc-stan.org/loo/reference/loo.html) see only the
observations.

## Usage

``` r
# S3 method for class 'epidist_fit'
log_lik(object, newdata = NULL, ...)
```

## Arguments

- object:

  A fit from
  [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md).

- newdata:

  Optional new data, as in
  [`brms::log_lik()`](https://mc-stan.org/rstantools/reference/log_lik.html).

- ...:

  Passed to
  [`brms::log_lik()`](https://mc-stan.org/rstantools/reference/log_lik.html).

## Value

As
[`brms::log_lik()`](https://mc-stan.org/rstantools/reference/log_lik.html),
without the left out rows.

## See also

Other fit:
[`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md),
[`epidist_excluded_rows()`](https://epidist.epinowcast.org/dev/reference/epidist_excluded_rows.md),
[`epidist_excluded_rows.default()`](https://epidist.epinowcast.org/dev/reference/epidist_excluded_rows.default.md),
[`epidist_fit_args()`](https://epidist.epinowcast.org/dev/reference/epidist_fit_args.md),
[`epidist_fit_args.default()`](https://epidist.epinowcast.org/dev/reference/epidist_fit_args.default.md),
[`posterior_epred.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/posterior_epred.epidist_fit.md),
[`posterior_predict.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/posterior_predict.epidist_fit.md),
[`pp_check.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/pp_check.epidist_fit.md),
[`predictive_error.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/predictive_error.epidist_fit.md),
[`update.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/update.epidist_fit.md)
