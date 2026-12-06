# Check if data has the `epidist_meta_model` class

Check if data has the `epidist_meta_model` class

## Usage

``` r
is_epidist_meta_model(data)
```

## Arguments

- data:

  A `data.frame` to check.

## Value

A logical, `TRUE` if `data` inherits from `epidist_meta_model` and
`FALSE` otherwise.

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
[`new_epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/new_epidist_meta_model.md)

## Examples

``` r
is_epidist_meta_model(data.frame())
#> [1] FALSE
is_epidist_meta_model(new_epidist_meta_model(data.frame()))
#> [1] TRUE
```
