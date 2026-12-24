# The priors an `update()` with a new `prior` refits with

`brms` only keeps the priors of a fit that it records as the user's,
which leaves out the defaults of the model and family. Its own defaults
are left out here, as it sets them again for the refit.

## Usage

``` r
.update_prior(old_prior, prior)
```

## Arguments

- old_prior:

  The `brmsprior` object of the fit.

- prior:

  One or more prior distributions in the class `brmsprior` containing
  the new specifications. Can include manually specified priors using
  the syntax `parameter ~ distribution`.

## Value

A `brmsprior` object, with the attributes of `old_prior`.
