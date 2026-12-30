# Errors of the predictions of a fit from [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)

As
[`brms::predictive_error()`](https://mc-stan.org/rstantools/reference/predictive_error.html)
and
[`brms::residuals.brmsfit()`](https://paulbuerkner.com/brms/reference/residuals.brmsfit.html).
When the model type leaves rows out (see
[`epidist_excluded_rows()`](https://epidist.epinowcast.org/dev/reference/epidist_excluded_rows.md)),
the errors are those of the rows that are kept.

## Usage

``` r
# S3 method for class 'epidist_fit'
predictive_error(object, newdata = NULL, method = "posterior_predict", ...)

# S3 method for class 'epidist_fit'
residuals(
  object,
  newdata = NULL,
  method = "posterior_predict",
  type = c("ordinary", "pearson"),
  summary = TRUE,
  robust = FALSE,
  probs = c(0.025, 0.975),
  ...
)
```

## Arguments

- object:

  A fit from
  [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md).

- newdata:

  Optional new data, as in
  [`brms::log_lik()`](https://mc-stan.org/rstantools/reference/log_lik.html).

- method:

  The method that gives the predictions, `"posterior_predict"`, the
  default, or `"posterior_epred"`.

- ...:

  Passed to the `brms` method, or to `method` when rows are left out.

- type:

  The type of residuals, `"ordinary"`, the default, or `"pearson"`,
  which divides them by the standard deviation of the predictions.

- summary:

  Whether to summarise the draws.

- robust:

  Whether to summarise with the median and the median absolute deviation
  in place of the mean and standard deviation.

- probs:

  The quantiles of the summary.

## Value

As the `brms` methods, without the left out rows.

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
[`pp_check.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/pp_check.epidist_fit.md),
[`update.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/update.epidist_fit.md)
