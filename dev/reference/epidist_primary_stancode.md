# Stan arguments of a primary event distribution

Returns the Stan code `epidist` passes to the `primarycensored` Stan
functions for a primary event distribution: its id, then its parameters.

## Usage

``` r
epidist_primary_stancode(primary, index = NULL, empty = "primary_params")
```

## Arguments

- primary:

  The primary event distribution, one of `"uniform"` or `"expgrowth"`.

- index:

  The Stan index of each parameter, such as `"i"` to give `pgrowth[i]`,
  or `NULL`, the default, for none. Ignored when the distribution has no
  parameters, as for `"uniform"`.

- empty:

  The Stan expression to pass when the distribution takes no parameters.

## Value

A string of Stan code.

## See also

Other primary:
[`epidist_primary()`](https://epidist.epinowcast.org/dev/reference/epidist_primary.md)

## Examples

``` r
epidist_primary_stancode("uniform")
#> [1] "1, primary_params"
epidist_primary_stancode("expgrowth", index = "i")
#> [1] "2, {pgrowth[i]}"
```
