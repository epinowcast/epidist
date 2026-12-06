# Update a fitted `epidist` model

Calls
[`brms::update.brmsfit()`](https://paulbuerkner.com/brms/reference/update.brmsfit.html)
with what the `primarycensored` C++ header needs to compile, as
[`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)
does, so a recompiled model keeps it on both backends.

`brms` keeps the `stan_model_args` of a fit when it recompiles, but the
`rstan` backend takes the header through the `PKG_CXXFLAGS` environment
variable, which is set here while the model compiles.

## Usage

``` r
# S3 method for class 'epidist_fit'
update(object, ...)
```

## Arguments

- object:

  A fitted model of class `epidist_fit`.

- ...:

  Additional arguments passed to
  [`brms::update.brmsfit()`](https://paulbuerkner.com/brms/reference/update.brmsfit.html).

## Value

A fitted model of class `epidist_fit`.

## See also

Other fit:
[`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)
