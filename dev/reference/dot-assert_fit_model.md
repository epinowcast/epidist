# Stop for a fit of a model a function does not know

Stop for a fit of a model a function does not know

## Usage

``` r
.assert_fit_model(x, models, message, hint)
```

## Arguments

- x:

  A model fit with
  [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md).

- models:

  The names of the models the function knows, such as `"naive"`.

- message, hint:

  The error, which can use `{model}` for the class of the model of the
  fit.

## Value

`NULL`, invisibly. A fit that does not store the class of its model
passes.
