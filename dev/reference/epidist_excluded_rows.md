# Rows a model type leaves out of its pointwise summaries

This function is used by the `log_lik()`, `posterior_predict()`,
`posterior_epred()`,
[`fitted()`](https://rdrr.io/r/stats/fitted.values.html),
`predictive_error()`,
[`residuals()`](https://rdrr.io/r/stats/residuals.html) and `pp_check()`
methods for fits from
[`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)
to drop rows of the data that are not observations. The default method
leaves out none.

## Usage

``` r
epidist_excluded_rows(family, data, ...)
```

## Arguments

- family:

  The family of the fit, `fit$family`, which carries the class of the
  model type's family.

- data:

  The data the summary is for: the data of the fit, or the `newdata`
  given.

- ...:

  Not used by the default method.

## Value

An integer vector of rows of `data` to leave out.

## Details

A model type may add rows to the data it passes to `brms` that hold no
observations, for example rows that only let `brms` evaluate a
distributional parameter on a grid. They add nothing to the likelihood,
but `brms` returns a column for each in
[`brms::log_lik()`](https://mc-stan.org/rstantools/reference/log_lik.html)
and
[`brms::posterior_predict()`](https://mc-stan.org/rstantools/reference/posterior_predict.html),
so [`loo::loo()`](https://mc-stan.org/loo/reference/loo.html) and
[`brms::pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html)
would count them. A method returns the rows to leave out, and those
columns are dropped. The rows stay in the data `brms` uses, so the model
can still read them.

## See also

Other fit:
[`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md),
[`epidist_excluded_rows.default()`](https://epidist.epinowcast.org/dev/reference/epidist_excluded_rows.default.md),
[`epidist_fit_args()`](https://epidist.epinowcast.org/dev/reference/epidist_fit_args.md),
[`epidist_fit_args.default()`](https://epidist.epinowcast.org/dev/reference/epidist_fit_args.default.md),
[`log_lik.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/log_lik.epidist_fit.md),
[`posterior_epred.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/posterior_epred.epidist_fit.md),
[`posterior_predict.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/posterior_predict.epidist_fit.md),
[`pp_check.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/pp_check.epidist_fit.md),
[`predictive_error.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/predictive_error.epidist_fit.md),
[`update.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/update.epidist_fit.md)

## Examples

``` r
epidist_excluded_rows(brms::lognormal(), data.frame(x = 1:3))
#> integer(0)
```
