# Drop the columns of a draws by rows matrix for left out rows

Drop the columns of a draws by rows matrix for left out rows

## Usage

``` r
.drop_excluded_cols(x, excluded)
```

## Arguments

- x:

  A matrix with a column per row of the data.

- excluded:

  Rows to leave out, from
  [`.excluded_rows()`](https://epidist.epinowcast.org/dev/reference/dot-excluded_rows.md).

## Value

`x` without those columns.
