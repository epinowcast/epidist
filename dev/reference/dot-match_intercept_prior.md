# Match intercept priors to the way the formula writes the intercept

`brms` has no parameter of class `Intercept` for a formula with
`center = FALSE`. Its intercept is the coefficient named `Intercept`,
which has a flat prior by default. This moves the intercept priors of
`epidist` to that coefficient, unless it already has one.

## Usage

``` r
.match_intercept_prior(prior, default)
```

## Arguments

- prior:

  A `brmsprior` object, or `NULL`.

- default:

  The default prior distributions from
  [`brms::default_prior()`](https://paulbuerkner.com/brms/reference/default_prior.html).

## Value

`prior`, with the class and coefficient of its intercept priors as they
are in `default`.
