test_that("epidist_excluded_rows leaves out no rows by default", {
  expect_identical(
    epidist_excluded_rows(brms::lognormal(), data.frame(x = 1:3)),
    integer(0)
  )
})

# A fit whose model type leaves out its first two rows, through a family
# class with an `epidist_excluded_rows()` method.
excluded_fit <- function(fit) {
  registerS3method(
    "epidist_excluded_rows", "test_excluded_family",
    function(family, data, ...) 1:2,
    envir = asNamespace("epidist")
  )
  class(fit$family) <- c("test_excluded_family", class(fit$family))
  return(fit)
}

test_that("log_lik and posterior_predict leave out the excluded rows", {
  skip_if_not(fits_available)
  fit <- excluded_fit(fit_marginal)
  n <- nrow(fit_marginal$data)
  ll <- brms::log_lik(fit, draw_ids = 1:10)
  expect_identical(dim(ll), c(10L, n - 2L))
  full <- brms::log_lik(fit_marginal, draw_ids = 1:10)
  expect_identical(ll, full[, -(1:2)])
  pp <- brms::posterior_predict(fit, ndraws = 5)
  expect_identical(dim(pp), c(5L, n - 2L))
  # A model type that leaves out no rows is unchanged.
  expect_identical(dim(brms::log_lik(fit_marginal, ndraws = 10)), c(10L, n))
})

test_that("loo sees only the rows a model type keeps", {
  skip_if_not(fits_available)
  skip_if_not_installed("loo")
  fit <- excluded_fit(fit_marginal)
  out <- suppressWarnings(brms::loo(fit))
  expect_identical(nrow(out$pointwise), nrow(fit_marginal$data) - 2L)
})

test_that("pp_check plots only the rows a model type keeps", {
  skip_if_not(fits_available)
  skip_if_not_installed("bayesplot")
  fit <- excluded_fit(fit_marginal)
  p <- brms::pp_check(fit, ndraws = 5)
  expect_s3_class(p, "ggplot")
  expect_length(p$data$value[p$data$is_y], nrow(fit_marginal$data) - 2L)
})
