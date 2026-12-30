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

test_that("posterior_epred and fitted leave out the excluded rows", {
  skip_if_not(fits_available)
  fit <- excluded_fit(fit_marginal)
  n <- nrow(fit_marginal$data)
  full <- brms::posterior_epred(fit_marginal, draw_ids = 1:10)
  expect_identical(
    brms::posterior_epred(fit, draw_ids = 1:10), full[, -(1:2)]
  )
  # The parameters of the excluded rows are kept.
  expect_identical(
    dim(brms::posterior_epred(fit, draw_ids = 1:10, dpar = "sigma")),
    c(10L, n)
  )
  full <- fitted(fit_marginal, draw_ids = 1:10)
  expect_identical(fitted(fit, draw_ids = 1:10), full[-(1:2), ])
  expect_identical(
    dim(fitted(fit, draw_ids = 1:10, summary = FALSE)), c(10L, n - 2L)
  )
  expect_identical(
    nrow(fitted(fit, draw_ids = 1:10, dpar = "sigma")), n
  )
})

test_that("predictive_error and residuals leave out the excluded rows", {
  skip_if_not(fits_available)
  fit <- excluded_fit(fit_marginal)
  n <- nrow(fit_marginal$data)
  full <- brms::predictive_error(
    fit_marginal,
    method = "posterior_epred", draw_ids = 1:10
  )
  expect_equal(
    brms::predictive_error(fit, method = "posterior_epred", draw_ids = 1:10),
    full[, -(1:2)],
    ignore_attr = TRUE
  )
  full <- residuals(fit_marginal, method = "posterior_epred", draw_ids = 1:10)
  expect_equal(
    residuals(fit, method = "posterior_epred", draw_ids = 1:10),
    full[-(1:2), ],
    ignore_attr = TRUE
  )
  expect_identical(dim(residuals(fit, ndraws = 10)), c(n - 2L, 4L))
  pearson <- residuals(fit, type = "pearson", summary = FALSE)
  expect_identical(ncol(pearson), n - 2L)
  expect_true(all(is.finite(pearson)))
  # Each subset of the data keeps its own rows.
  some <- fit_marginal$data[1:5, ]
  expect_identical(dim(residuals(fit, newdata = some)), c(3L, 4L))
})
