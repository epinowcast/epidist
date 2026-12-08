# The data an `update()` dispatches `epidist_fit_args()` on

`brms` keeps the data of a fit as a plain data frame, so it takes the
class of the model the fit was made with.

## Usage

``` r
.update_data(object, newdata = NULL)
```

## Arguments

- object:

  A fitted model of class `epidist_fit`.

- newdata:

  The `newdata` given to
  [`update()`](https://rdrr.io/r/stats/update.html), or `NULL`.

## Value

`newdata`, or the data of `object`, with the model's class.
