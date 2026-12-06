# Transform data for an epidist model

This function is used within
[`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)
to transform data before passing to `brms`. It dispatches to
[`epidist_transform_data_model()`](https://epidist.epinowcast.org/dev/reference/epidist_transform_data_model.md),
which is the generic a custom model implements. This wrapper is
internal; extensions should write a method for
[`epidist_transform_data_model()`](https://epidist.epinowcast.org/dev/reference/epidist_transform_data_model.md)
instead.

## Usage

``` r
epidist_transform_data(data, family, formula, ...)
```

## Arguments

- data:

  An object with class corresponding to an implemented model.

- family:

  A description of the response distribution and link function to be
  used in the model created using
  [`epidist_family()`](https://epidist.epinowcast.org/dev/reference/epidist_family.md).

- formula:

  A formula object created using
  [`epidist_formula()`](https://epidist.epinowcast.org/dev/reference/epidist_formula.md).

- ...:

  Additional arguments passed to `fn` method.

## Value

The data transformed ready for fitting.

## See also

Other transform_data:
[`epidist_transform_data_model()`](https://epidist.epinowcast.org/dev/reference/epidist_transform_data_model.md),
[`epidist_transform_data_model.default()`](https://epidist.epinowcast.org/dev/reference/epidist_transform_data_model.default.md)
