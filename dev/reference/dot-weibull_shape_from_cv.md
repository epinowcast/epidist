# The Weibull shape with a given coefficient of variation

The coefficient of variation falls as the shape rises, so the shape is
the only root of the difference of its log from `log(cv)`. The search is
on the log of the shape and widens until it holds the root.

## Usage

``` r
.weibull_shape_from_cv(cv)
```

## Arguments

- cv:

  The coefficient of variation, a positive number.

## Value

The Weibull shape.
