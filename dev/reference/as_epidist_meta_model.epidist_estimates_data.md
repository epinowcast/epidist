# The meta model method for `epidist_estimates_data` objects

Allows summary estimates to be passed as the first argument, so that
`as_epidist_meta_model(estimates)` and
`as_epidist_meta_model(estimates = estimates)` are equivalent.

## Usage

``` r
# S3 method for class 'epidist_estimates_data'
as_epidist_meta_model(data, estimates = NULL, ...)
```

## Arguments

- data:

  An `epidist_estimates_data` object.

- estimates:

  An `epidist_estimates_data` object of published summary estimates, or
  `NULL`.

- ...:

  Additional arguments passed to methods.

## Value

An object of class `epidist_meta_model`.

## Details

A model built from summaries alone takes no `primary` argument, because
summary rows tilt the primary event by the `growth_rate` metadata of
their study, estimating it only where that is `NA` or has a
`growth_rate_sd`. Passing one is an error.

## See also

Other meta_model:
[`as_epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/as_epidist_meta_model.md),
[`as_epidist_meta_model.NULL()`](https://epidist.epinowcast.org/dev/reference/as_epidist_meta_model.NULL.md),
[`as_epidist_meta_model.epidist_aggregate_data()`](https://epidist.epinowcast.org/dev/reference/as_epidist_meta_model.epidist_aggregate_data.md),
[`as_epidist_meta_model.epidist_linelist_data()`](https://epidist.epinowcast.org/dev/reference/as_epidist_meta_model.epidist_linelist_data.md),
[`assert_epidist.epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/assert_epidist.epidist_meta_model.md),
[`epidist_family_model.epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/epidist_family_model.epidist_meta_model.md),
[`epidist_formula_model.epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/epidist_formula_model.epidist_meta_model.md),
[`epidist_meta_leave_one_out()`](https://epidist.epinowcast.org/dev/reference/epidist_meta_leave_one_out.md),
[`epidist_model_prior.epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/epidist_model_prior.epidist_meta_model.md),
[`epidist_newdata.epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/epidist_newdata.epidist_meta_model.md),
[`epidist_transform_data_model.epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/epidist_transform_data_model.epidist_meta_model.md),
[`is_epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/is_epidist_meta_model.md),
[`new_epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/new_epidist_meta_model.md)

## Examples

``` r
estimates <- as_epidist_estimates_data(
  data.frame(
    study = c("A", "A"),
    type = c("mean", "sd"),
    value = c(7.5, 3.6),
    n = c(120, 120),
    relative_obs_time = c(20, 20),
    trunc_adjusted = c(FALSE, FALSE),
    cens_adjusted = c(0, 0)
  )
)
#> ℹ No `pwindow` column supplied, assuming a censoring window of 1 (daily
#>   reporting) for every study.
#> ℹ No `swindow` column supplied, assuming a censoring window of 1 (daily
#>   reporting) for every study.
#> ℹ No trunc_design column supplied, assuming every study that did not adjust for
#>   right truncation followed a cohort with a common observation time rather than
#>   accruing primary events up to a calendar collection stop.
#> ℹ No max_delay column supplied, using the delay beyond which 1% of the second
#>   moment of a lognormal matched to each study's summaries lies (at least 10 and
#>   at most twenty times the largest reported value, in whole secondary windows)
#>   as the grid cutoff, or five times the largest reported value where nothing
#>   can be matched. Raise it if the delay has a longer tail than that, and lower
#>   it to speed up fitting.
as_epidist_meta_model(estimates)
#> # A tibble: 1 × 22
#>   delay_lwr     n obs_type study_n trunc_adjusted trunc_design cens_adjusted
#>       <int> <dbl>    <int>   <int>          <int>        <int>         <int>
#> 1         0     1        5     120              0            0             0
#> # ℹ 15 more variables: group_start <int>, group_len <int>, chol_start <int>,
#> #   n_quad <int>, relative_obs_time <dbl>, pwindow <dbl>, swindow <dbl>,
#> #   delay_upr <dbl>, delay_min <dbl>, report_se <dbl>, quantile_p <dbl>,
#> #   growth_rate <dbl>, growth_known <int>, growth_rate_sd <dbl>, study <chr>
```
