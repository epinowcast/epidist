# Prior distributions for an estimated growth rate

Prior distributions for an estimated growth rate

## Usage

``` r
.growth_prior(formula)
```

## Arguments

- formula:

  A `brmsformula` object whose `family$dpars` say whether the model
  estimates `pgrowth`.

## Value

A `brmsprior` object, or `NULL` where the model has no `pgrowth`
parameter.
