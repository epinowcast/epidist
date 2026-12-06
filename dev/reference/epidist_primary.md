# Describe a primary event distribution

Returns what `epidist` uses to model a primary event distribution, as
set by the `primary` argument of the model constructors such as
[`as_epidist_marginal_model()`](https://epidist.epinowcast.org/dev/reference/as_epidist_marginal_model.md).
Packages that build their own models on `epidist` can use this to
support the same primary event distributions without coding them again.

## Usage

``` r
epidist_primary(primary)
```

## Arguments

- primary:

  The primary event distribution, one of `"uniform"` or `"expgrowth"`.

## Value

A named list with elements:

- `id`: the `primarycensored` id of the distribution in Stan.

- `dpars`: the distributional parameters it adds to a family, such as
  `"pgrowth"`.

- `links` and `bounds`: the link and bounds of each of `dpars`.

- `ddist` and `rdist`: the R density and sampler, for
  [`primarycensored::dpcens()`](https://primarycensored.epinowcast.org/reference/dprimarycensored.html)
  and
  [`primarycensored::rpcens()`](https://primarycensored.epinowcast.org/reference/rprimarycensored.html).

- `args`: the arguments of `ddist` and `rdist` that `dpars` supply.

## See also

Other primary:
[`epidist_primary_stancode()`](https://epidist.epinowcast.org/dev/reference/epidist_primary_stancode.md)

## Examples

``` r
epidist_primary("expgrowth")
#> $id
#> [1] 2
#> 
#> $dpars
#> [1] "pgrowth"
#> 
#> $links
#> [1] "identity"
#> 
#> $bounds
#> $bounds[[1]]
#> $bounds[[1]]$lb
#> [1] NA
#> 
#> $bounds[[1]]$ub
#> [1] NA
#> 
#> 
#> 
#> $ddist
#> function (x, min = 0, max = 1, r, log = FALSE) 
#> {
#>     if (abs(r) < 1e-10) {
#>         result <- rep(1/(max - min), length(x))
#>     }
#>     else {
#>         result <- r * exp(r * x)/(exp(r * max) - exp(r * min))
#>     }
#>     result[x < min | x > max] <- 0
#>     if (log) {
#>         return(log(result))
#>     }
#>     else {
#>         return(result)
#>     }
#> }
#> <bytecode: 0x59cf9b8d1a58>
#> <environment: namespace:primarycensored>
#> attr(,"name")
#> [1] "dexpgrowth"
#> 
#> $rdist
#> function (n, min = 0, max = 1, r) 
#> {
#>     u <- runif(n)
#>     if (abs(r) < 1e-10) {
#>         samples <- min + u * (max - min)
#>     }
#>     else {
#>         samples <- log(u * exp(r * max) + (1 - u) * exp(r * min))/r
#>     }
#>     return(samples)
#> }
#> <bytecode: 0x59cf9b8d8ef0>
#> <environment: namespace:primarycensored>
#> 
#> $args
#> [1] "r"
#> 
```
