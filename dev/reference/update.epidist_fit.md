# Update a fitted `epidist` model

Calls
[`brms::update.brmsfit()`](https://paulbuerkner.com/brms/reference/update.brmsfit.html)
with what the `primarycensored` C++ header needs to compile, as
[`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)
does, so a recompiled model keeps it on both backends.

`brms` keeps the `stan_model_args` of a fit when it recompiles, but the
`rstan` backend takes the header through the `PKG_CXXFLAGS` environment
variable, which is set here while the model compiles. It adjusts the
arguments through
[`epidist_fit_args()`](https://epidist.epinowcast.org/dev/reference/epidist_fit_args.md),
as
[`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)
does, so a refit gets the same model defaults.

A `prior` replaces the priors of the fit for the same parameters. The
other priors of the fit are kept, both those the user gave and the
defaults
[`epidist_prior()`](https://epidist.epinowcast.org/dev/reference/epidist_prior.md)
added.

## Usage

``` r
# S3 method for class 'epidist_fit'
update(object, ...)
```

## Arguments

- object:

  A fitted model of class `epidist_fit`.

- ...:

  Additional arguments passed to
  [`brms::update.brmsfit()`](https://paulbuerkner.com/brms/reference/update.brmsfit.html).

## Value

A fitted model of class `epidist_fit`.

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
[`predictive_error.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/predictive_error.epidist_fit.md)
