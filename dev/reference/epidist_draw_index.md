# Chain, iteration and draw of each posterior draw

Numbers posterior draws by chain and iteration, as
[`delay_parameter_draws()`](https://epidist.epinowcast.org/dev/reference/delay_parameter_draws.md)
does, following `tidybayes`.

## Usage

``` r
epidist_draw_index(object, ndraws = NULL)
```

## Arguments

- object:

  A `brmsfit` object.

- ndraws:

  The number of draws, or `NULL`, the default, for all of them.

## Value

A `tibble` with one row per draw and columns `.chain`, `.iteration` and
`.draw`.

## Details

`brms` stores draws ordered by chain, so the chain and iteration of a
draw follow from its position. They are `NA` when `ndraws` differs from
the number of stored draws, as a subset cannot be placed this way.

## See also

Other postprocess:
[`add_summaries()`](https://epidist.epinowcast.org/dev/reference/add_summaries.md),
[`as_dist_spec.epidist_fit()`](https://epidist.epinowcast.org/dev/reference/as_dist_spec.epidist_fit.md),
[`delay_parameter_draws()`](https://epidist.epinowcast.org/dev/reference/delay_parameter_draws.md),
[`delay_summary_draws()`](https://epidist.epinowcast.org/dev/reference/delay_summary_draws.md),
[`epidist_delay_draws`](https://epidist.epinowcast.org/dev/reference/epidist_delay_draws.md),
[`epidist_delay_family()`](https://epidist.epinowcast.org/dev/reference/epidist_delay_family.md),
[`epidist_family_dist()`](https://epidist.epinowcast.org/dev/reference/epidist_family_dist.md),
[`epidist_family_dpars()`](https://epidist.epinowcast.org/dev/reference/epidist_family_dpars.md),
[`epidist_strata()`](https://epidist.epinowcast.org/dev/reference/epidist_strata.md)

## Examples

``` r
# \dontrun{
fit <- sierra_leone_ebola_data |>
  as_epidist_linelist_data(
    pdate_lwr = "date_of_symptom_onset",
    sdate_lwr = "date_of_sample_tested"
  ) |>
  as_epidist_naive_model() |>
  epidist(chains = 2, cores = 2)
#> ℹ No primary event upper bound provided, using the primary event lower bound + 1 day as the assumed upper bound.
#> ℹ No secondary event upper bound provided, using the secondary event lower bound + 1 day as the assumed upper bound.
#> ℹ No observation time column provided, using 2015-09-14 as the observation date (the maximum of the secondary event upper bound).
#> ℹ Data summarised by unique combinations of:
#> * Model variables: delay bounds, observation time, and primary censoring window
#> ! Reduced from 8358 to 45 rows.
#> ℹ This should improve model efficiency with no loss of information.
#> Error in data_response.brmsframe(bframe, data, check_response = check_response,     internal = internal): Family 'lognormal' requires response greater than 0.
epidist_draw_index(fit)
#> Error: object 'fit' not found
# }
```
