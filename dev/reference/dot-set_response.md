# Set the response of a model formula

Only the left-hand side changes. The right-hand side is kept as the user
wrote it, with the options given to
[`brms::bf()`](https://paulbuerkner.com/brms/reference/brmsformula.html),
such as `center`.

## Usage

``` r
.set_response(formula, response)
```

## Arguments

- formula:

  A `brmsformula` object, or a plain formula.

- response:

  An unevaluated expression for the response, with any additional
  response information, such as `quote(delay | weights(n))`.

## Value

`formula` with its response set to `response`.
