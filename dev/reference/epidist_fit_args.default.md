# Default method for adjusting the arguments a model is fitted with

Default method for adjusting the arguments a model is fitted with

## Usage

``` r
# Default S3 method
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

`args`, unchanged.

## See also

Other fit:
[`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md),
[`epidist_excluded_rows()`](https://epidist.epinowcast.org/dev/reference/epidist_excluded_rows.md),
[`epidist_excluded_rows.default()`](https://epidist.epinowcast.org/dev/reference/epidist_excluded_rows.default.md),
[`epidist_fit_args()`](https://epidist.epinowcast.org/dev/reference/epidist_fit_args.md),
[`log_lik.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/log_lik.epidist_fit.md),
[`posterior_epred.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/posterior_epred.epidist_fit.md),
[`posterior_predict.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/posterior_predict.epidist_fit.md),
[`pp_check.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/pp_check.epidist_fit.md),
[`predictive_error.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/predictive_error.epidist_fit.md),
[`update.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/update.epidist_fit.md)
