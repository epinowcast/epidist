# Adjust the arguments a model is fitted with

This function is used within
[`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)
to adjust the arguments passed on to `fn`, such as
[`brms::brm()`](https://paulbuerkner.com/brms/reference/brm.html). The
default method returns them as they are.

## Usage

``` r
epidist_fit_args(data, args, ...)
```

## Arguments

- data:

  The transformed data, the output of
  [`epidist_transform_data_model()`](https://epidist.epinowcast.org/dev/reference/epidist_transform_data_model.md).

- args:

  A named list of the arguments given to
  [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)
  in `...`, which are passed on to `fn`.

- ...:

  Further arguments:
  [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)
  passes `family` and `formula`, the outputs of
  [`epidist_family()`](https://epidist.epinowcast.org/dev/reference/epidist_family.md)
  and
  [`epidist_formula()`](https://epidist.epinowcast.org/dev/reference/epidist_formula.md).

## Value

The named list of arguments to pass to `fn`.

## Details

A model that needs its own defaults, such as initial values, or that
cannot use an option, such as threading, can add a method. A method
should keep any argument the user gave unless the model cannot use it,
and say so when it drops one.
[`update.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/update.epidist_fit.md)
calls it too, so a refit gets the same adjustments.

## See also

Other fit:
[`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md),
[`epidist_excluded_rows()`](https://epidist.epinowcast.org/dev/reference/epidist_excluded_rows.md),
[`epidist_excluded_rows.default()`](https://epidist.epinowcast.org/dev/reference/epidist_excluded_rows.default.md),
[`epidist_fit_args.default()`](https://epidist.epinowcast.org/dev/reference/epidist_fit_args.default.md),
[`log_lik.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/log_lik.epidist_fit.md),
[`posterior_epred.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/posterior_epred.epidist_fit.md),
[`posterior_predict.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/posterior_predict.epidist_fit.md),
[`pp_check.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/pp_check.epidist_fit.md),
[`predictive_error.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/predictive_error.epidist_fit.md),
[`update.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/update.epidist_fit.md)

## Examples

``` r
data <- sierra_leone_ebola_data |>
  as_epidist_linelist_data(
    pdate_lwr = "date_of_symptom_onset",
    sdate_lwr = "date_of_sample_tested"
  ) |>
  as_epidist_aggregate_data() |>
  as_epidist_marginal_model()
#> ℹ No primary event upper bound provided, using the primary event lower bound + 1 day as the assumed upper bound.
#> ℹ No secondary event upper bound provided, using the secondary event lower bound + 1 day as the assumed upper bound.
#> ℹ No observation time column provided, using 2015-09-14 as the observation date (the maximum of the secondary event upper bound).
#> ! Setting 2394 relative observation times (`relative_obs_time`) greater than 98
#>   (2x the maximum delay) to Inf.
#> ℹ This improves model efficiency by reducing the number of unique observation
#>   times in the data.
#> ℹ The impact on model accuracy should be negligible because these relative
#>   observation times are high enough to cause very limited right truncation.
#> ℹ The original relative observation times are available in
#>   `orig_relative_obs_time`.
#> ℹ Raise `obs_time_threshold` to avoid this behaviour.
epidist_fit_args(data, list(chains = 2))
#> $chains
#> [1] 2
#> 
```
