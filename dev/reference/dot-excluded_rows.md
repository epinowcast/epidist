# The rows of a fit's data, or of `newdata`, its model type leaves out

The rows of a fit's data, or of `newdata`, its model type leaves out

## Usage

``` r
.excluded_rows(object, newdata = NULL)
```

## Arguments

- object:

  A fit from
  [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md).

- newdata:

  The `newdata` given, or `NULL` for the fit's data.

## Value

An integer vector of rows to leave out.
