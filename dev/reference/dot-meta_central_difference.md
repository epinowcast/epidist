# A central difference of the implied distribution function

Used where the density of the biased estimand has no closed form, which
is the primary censored delay of a study whose primary events were not
uniform within their window.

## Usage

``` r
.meta_central_difference(
  y,
  dist,
  args,
  lower = 0,
  cutoff,
  pwindow,
  swindow,
  trunc_adjusted,
  cens_adjusted,
  growth_rate,
  trunc_design = 0L,
  n_quad = .meta_n_quad()
)
```

## Arguments

- y:

  The reported quantile value.

- dist:

  A `primarycensored` distribution function name.

- args:

  A named list of distribution parameters.

- lower:

  The study's minimum delay (its left truncation point).

- cutoff:

  The grid cutoff, either the study observation time or `max_delay`.

- pwindow, swindow:

  The primary and secondary censoring window widths.

- trunc_adjusted:

  1 if the study adjusted for right truncation, 0 otherwise.

- cens_adjusted:

  The censoring adjustment code, one of 0, 1, 2, 3, or 4.

- growth_rate:

  The exponential growth rate of primary events.

- trunc_design:

  0 for a cohort design, 1 for an accrual design.

- n_quad:

  The number of quadrature intervals, an even number. Rows built by
  [`as_epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/as_epidist_meta_model.md)
  carry the number chosen for their study by
  [`.estimates_n_quad()`](https://epidist.epinowcast.org/dev/reference/dot-estimates_n_quad.md).

## Value

A density on the delay scale.
