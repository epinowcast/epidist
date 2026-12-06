# Class constructor for `epidist_estimates_data` objects

Class constructor for `epidist_estimates_data` objects

## Usage

``` r
new_epidist_estimates_data(data)
```

## Arguments

- data:

  A data.frame to convert

## Value

An object of class `epidist_estimates_data`

## See also

Other estimates_data:
[`as_epidist_estimates_data()`](https://epidist.epinowcast.org/dev/reference/as_epidist_estimates_data.md),
[`as_epidist_estimates_data.data.frame()`](https://epidist.epinowcast.org/dev/reference/as_epidist_estimates_data.data.frame.md),
[`as_epidist_estimates_data.epidist_estimates_data()`](https://epidist.epinowcast.org/dev/reference/as_epidist_estimates_data.epidist_estimates_data.md),
[`as_epidist_estimates_data.epidist_multivariate()`](https://epidist.epinowcast.org/dev/reference/as_epidist_estimates_data.epidist_multivariate.md),
[`as_epidist_estimates_data.list()`](https://epidist.epinowcast.org/dev/reference/as_epidist_estimates_data.list.md),
[`assert_epidist.epidist_estimates_data()`](https://epidist.epinowcast.org/dev/reference/assert_epidist.epidist_estimates_data.md),
[`epidist_estimates_epireview()`](https://epidist.epinowcast.org/dev/reference/epidist_estimates_epireview.md),
[`epidist_estimates_parameters()`](https://epidist.epinowcast.org/dev/reference/epidist_estimates_parameters.md),
[`epidist_estimates_summaries()`](https://epidist.epinowcast.org/dev/reference/epidist_estimates_summaries.md),
[`is_epidist_estimates_data()`](https://epidist.epinowcast.org/dev/reference/is_epidist_estimates_data.md)

## Examples

``` r
df <- new_epidist_estimates_data(data.frame())
class(df)
#> [1] "epidist_estimates_data" "epidist_data"           "data.frame"            
```
