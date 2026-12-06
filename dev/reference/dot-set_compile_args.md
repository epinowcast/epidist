# Set up compiling a model with the `primarycensored` C++ header

Sets the environment variables
[`primarycensored::pcd_stan_compile_args()`](https://primarycensored.epinowcast.org/reference/pcd_stan_compile_args.html)
gives for `backend`. Capture them first with
[`.capture_compile_env()`](https://epidist.epinowcast.org/dev/reference/dot-capture_compile_env.md)
and restore them after the model compiles.

## Usage

``` r
.set_compile_args(code, backend, stan_model_args = NULL)
```

## Arguments

- code:

  Character vector of the model's Stan code.

- backend:

  The `brms` backend that compiles the model.

- stan_model_args:

  A list of `stan_model_args` given by the caller, which take
  precedence.

## Value

The `stan_model_args` to pass to `brms`.
