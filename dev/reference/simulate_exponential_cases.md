# Simulate exponential cases

This function simulates cases from an exponential distribution. The user
may specify the rate parameter `r`, the sample size, and the upper bound
of the survival time. If the rate parameter is 0, then this function
defaults to the uniform distribution.

## Usage

``` r
simulate_exponential_cases(r = 0.2, sample_size = 10000, seed = NULL, t = 30)
```

## Arguments

- r:

  The exponential growth rate parameter. Defaults to 0.2.

- sample_size:

  The number of cases to simulate. Defaults to 10000.

- seed:

  The random seed to be used in the simulation process. Defaults to
  `NULL`, which leaves the random number generator as it is.

- t:

  Upper bound of the survival time. Defaults to 30.

## Value

A `data.frame` with two columns: `case` (case number) and `ptime`
(primary event time).

## See also

Other simulate:
[`simulate_dates()`](https://epidist.epinowcast.org/dev/reference/simulate_dates.md),
[`simulate_gillespie()`](https://epidist.epinowcast.org/dev/reference/simulate_gillespie.md),
[`simulate_secondary()`](https://epidist.epinowcast.org/dev/reference/simulate_secondary.md),
[`simulate_study()`](https://epidist.epinowcast.org/dev/reference/simulate_study.md),
[`simulate_uniform_cases()`](https://epidist.epinowcast.org/dev/reference/simulate_uniform_cases.md)

## Examples

``` r
simulate_exponential_cases(r = 0.2, sample_size = 5, seed = 101)
#>   case    ptime
#> 1    1 25.07922
#> 2    2 14.62557
#> 3    3 28.29039
#> 4    4 27.91134
#> 5    5 23.10271
```
