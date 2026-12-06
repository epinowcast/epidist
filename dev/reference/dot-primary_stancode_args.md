# The primary event distribution arguments for Stan

The primary event distribution arguments for Stan

## Usage

``` r
.primary_stancode_args(spec, empty = "primary_params", index = NULL)
```

## Arguments

- spec:

  A registry entry, as returned by
  [`.primary_spec()`](https://epidist.epinowcast.org/dev/reference/dot-primary_spec.md).

- empty:

  The Stan expression to pass when the distribution takes no parameters.

- index:

  The Stan index of each parameter, such as `"i"` to give `pgrowth[i]`,
  or `NULL`, the default, for none. Ignored when the distribution has no
  parameters, as for `"uniform"`.

## Value

The distribution id and its parameters, as Stan code.
