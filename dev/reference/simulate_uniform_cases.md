# Simulate cases from a uniform distribution

This function simulates cases from a uniform distribution, where the
primary event times are uniformly distributed between 0 and `t`.

## Usage

``` r
simulate_uniform_cases(sample_size = 1000, t = 60)
```

## Arguments

- sample_size:

  The number of cases to simulate.

- t:

  Upper bound of the uniform distribution to generate primary event
  times.

## Value

A `data.frame` with two columns: `case` (case number) and `ptime`
(primary event time).

## See also

Other simulate:
[`simulate_dates()`](https://epidist.epinowcast.org/dev/reference/simulate_dates.md),
[`simulate_exponential_cases()`](https://epidist.epinowcast.org/dev/reference/simulate_exponential_cases.md),
[`simulate_gillespie()`](https://epidist.epinowcast.org/dev/reference/simulate_gillespie.md),
[`simulate_secondary()`](https://epidist.epinowcast.org/dev/reference/simulate_secondary.md),
[`simulate_study()`](https://epidist.epinowcast.org/dev/reference/simulate_study.md)

## Examples

``` r
simulate_uniform_cases(sample_size = 5, t = 10)
#>   case     ptime
#> 1    1 7.7320800
#> 2    2 6.2226937
#> 3    3 9.3023574
#> 4    4 7.0318862
#> 5    5 0.9102571
```
