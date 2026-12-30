# Convert a family to a `brms` family

Gives a family as the `brmsfamily` object
[`epidist_family()`](https://epidist.epinowcast.org/dev/reference/epidist_family.md)
starts from, without the distributional parameters and Stan
parameterisation that
[`epidist_family()`](https://epidist.epinowcast.org/dev/reference/epidist_family.md)
adds. Packages that build their own models on `epidist` can use it to
attach further elements to a family, which a name or a function cannot
hold.

## Usage

``` r
epidist_brmsfamily(family)
```

## Arguments

- family:

  A family function, such as
  [`brms::lognormal()`](https://paulbuerkner.com/brms/reference/brmsfamily.html),
  a `brms` or `stats` family, or the name of a `brms` or `epidist`
  family, such as `"gengamma"`.

## Value

A `brmsfamily` object, with the link of `family` where it has one. A
`brmsfamily` is returned unchanged.

## See also

Other family:
[`epidist_family()`](https://epidist.epinowcast.org/dev/reference/epidist_family.md),
[`epidist_family_model()`](https://epidist.epinowcast.org/dev/reference/epidist_family_model.md),
[`epidist_family_model.default()`](https://epidist.epinowcast.org/dev/reference/epidist_family_model.default.md),
[`epidist_family_param()`](https://epidist.epinowcast.org/dev/reference/epidist_family_param.md),
[`epidist_family_param.default()`](https://epidist.epinowcast.org/dev/reference/epidist_family_param.default.md),
[`epidist_family_param.gengamma()`](https://epidist.epinowcast.org/dev/reference/epidist_family_param.gengamma.md),
[`gengamma()`](https://epidist.epinowcast.org/dev/reference/gengamma.md)

## Examples

``` r
epidist_brmsfamily("lognormal")
#> 
#> Family: lognormal 
#> Link function: identity 
#> 
epidist_brmsfamily(Gamma(link = "log"))
#> 
#> Family: gamma 
#> Link function: log 
#> 
```
