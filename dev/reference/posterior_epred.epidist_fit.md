# Expected values of a fit from [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)

Call the `brms` methods and leave out the rows the model type does not
count as observations (see
[`epidist_excluded_rows()`](https://epidist.epinowcast.org/dev/reference/epidist_excluded_rows.md)).
All rows are kept with `dpar` or `nlpar`, as a model can use those rows
to evaluate a parameter.

## Usage

``` r
# S3 method for class 'epidist_fit'
posterior_epred(object, newdata = NULL, dpar = NULL, nlpar = NULL, ...)

# S3 method for class 'epidist_fit'
fitted(object, newdata = NULL, dpar = NULL, nlpar = NULL, summary = TRUE, ...)
```

## Arguments

- object:

  A fit from
  [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md).

- newdata:

  Optional new data, as in
  [`brms::log_lik()`](https://mc-stan.org/rstantools/reference/log_lik.html).

- dpar, nlpar:

  The distributional or non-linear parameter to return in place of the
  expected values, as in
  [`brms::posterior_epred()`](https://mc-stan.org/rstantools/reference/posterior_epred.html).

- ...:

  Passed to the `brms` method.

- summary:

  Whether to summarise the draws, as in
  [`brms::fitted.brmsfit()`](https://paulbuerkner.com/brms/reference/fitted.brmsfit.html).

## Value

As
[`brms::posterior_epred()`](https://mc-stan.org/rstantools/reference/posterior_epred.html)
and
[`brms::fitted.brmsfit()`](https://paulbuerkner.com/brms/reference/fitted.brmsfit.html),
without the left out rows.

## See also

Other fit:
[`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md),
[`epidist_excluded_rows()`](https://epidist.epinowcast.org/dev/reference/epidist_excluded_rows.md),
[`epidist_excluded_rows.default()`](https://epidist.epinowcast.org/dev/reference/epidist_excluded_rows.default.md),
[`epidist_fit_args()`](https://epidist.epinowcast.org/dev/reference/epidist_fit_args.md),
[`epidist_fit_args.default()`](https://epidist.epinowcast.org/dev/reference/epidist_fit_args.default.md),
[`log_lik.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/log_lik.epidist_fit.md),
[`posterior_predict.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/posterior_predict.epidist_fit.md),
[`pp_check.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/pp_check.epidist_fit.md),
[`predictive_error.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/predictive_error.epidist_fit.md),
[`update.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/update.epidist_fit.md)
