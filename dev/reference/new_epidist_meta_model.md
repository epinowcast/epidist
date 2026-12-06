# Class constructor for `epidist_meta_model` objects

Class constructor for `epidist_meta_model` objects

## Usage

``` r
new_epidist_meta_model(data, primary = .primary_choices())
```

## Arguments

- data:

  A data.frame to convert

- primary:

  The primary event distribution of the individual level rows,
  `"uniform"` or `"expgrowth"`. Summary rows use their `growth_rate`
  metadata instead, or the `pgrowth` parameter where their
  `growth_known` slot is 0.

## Value

An object of class `epidist_meta_model`

## See also

Other meta_model:
[`as_epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/as_epidist_meta_model.md),
[`as_epidist_meta_model.NULL()`](https://epidist.epinowcast.org/dev/reference/as_epidist_meta_model.NULL.md),
[`as_epidist_meta_model.epidist_aggregate_data()`](https://epidist.epinowcast.org/dev/reference/as_epidist_meta_model.epidist_aggregate_data.md),
[`as_epidist_meta_model.epidist_estimates_data()`](https://epidist.epinowcast.org/dev/reference/as_epidist_meta_model.epidist_estimates_data.md),
[`as_epidist_meta_model.epidist_linelist_data()`](https://epidist.epinowcast.org/dev/reference/as_epidist_meta_model.epidist_linelist_data.md),
[`assert_epidist.epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/assert_epidist.epidist_meta_model.md),
[`epidist_family_model.epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/epidist_family_model.epidist_meta_model.md),
[`epidist_formula_model.epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/epidist_formula_model.epidist_meta_model.md),
[`epidist_meta_leave_one_out()`](https://epidist.epinowcast.org/dev/reference/epidist_meta_leave_one_out.md),
[`epidist_model_prior.epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/epidist_model_prior.epidist_meta_model.md),
[`epidist_newdata.epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/epidist_newdata.epidist_meta_model.md),
[`epidist_transform_data_model.epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/epidist_transform_data_model.epidist_meta_model.md),
[`is_epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/is_epidist_meta_model.md)
