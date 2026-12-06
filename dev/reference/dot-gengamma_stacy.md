# Convert the generalised gamma from the Prentice to the Stacy form

`primarycensored` and
[`flexsurv::dgengamma.orig()`](https://chjackson.github.io/flexsurv/reference/GenGamma.orig.html)
use the Stacy (1962) form with `shape`, `scale` and `k`. It has no
counterpart for `Q` of zero or below, which is why
[`gengamma()`](https://epidist.epinowcast.org/dev/reference/gengamma.md)
keeps `Q` positive.

## Usage

``` r
.gengamma_stacy(mu, sigma, Q)
```

## Arguments

- mu, sigma, Q:

  Parameters of
  [`flexsurv::dgengamma()`](https://chjackson.github.io/flexsurv/reference/GenGamma.html).

## Value

A named list of `shape`, `scale` and `k`.
