test_that("epidist_fit_args() leaves the arguments as they are by default", {
  args <- list(chains = 2, threads = brms::threading(2), init = 0)
  expect_identical(epidist_fit_args(prep_obs, args), args)
})

test_that("epidist() applies epidist_fit_args() to the arguments of fn", { # nolint: line_length_linter.
  seen <- new.env()
  local_mocked_bindings(epidist_fit_args = function(data, args, ...) {
    assign("data", data, envir = seen)
    assign("dots", list(...), envir = seen)
    args$chains <- 3
    args$threads <- NULL
    return(args)
  })
  fit <- epidist(
    prep_obs,
    fn = function(...) list(...), chains = 1, threads = brms::threading(2)
  )
  expect_identical(fit$chains, 3)
  expect_null(fit$threads)
  # The method sees the data, family and formula the fit uses.
  expect_s3_class(seen$data, class(prep_obs)[1])
  expect_identical(fit$data, seen$data)
  expect_identical(seen$dots$family, fit$family)
  expect_identical(seen$dots$formula, fit$formula)
})
