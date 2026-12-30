# fmt: skip file
test_that("Integration with priorsense works as expected", {
  skip_if_not_installed("priorsense")
  skip_on_cran()
  skip_if_no_fits()

  expect_error(
    priorsense::powerscale_sensitivity(
      fit_marginal,
      variable = "Intercept"
    ),
    NA
  )

  expect_error(
    priorsense::powerscale_sensitivity(
      fit_marginal_gamma,
      variable = "Intercept"
    ),
    NA
  )

  expect_error(
    priorsense::powerscale_sensitivity(
      fit_marginal_weibull,
      variable = "Intercept"
    ),
    NA
  )
})

test_that("Integration with marginaleffects works as expected", {
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("collapse")
  skip_if_not_installed("reformulas")
  skip_on_cran()
  skip_if_no_fits()

  # The delay is shorter for sex 1 in the simulated data, see setup.R. Every
  # row costs a prediction per draw, so the comparison averages over a few.
  for (fit in list(fit_sex, fit_marginal_sex)) {
    comparison <- marginaleffects::avg_comparisons(
      fit,
      variables = list(sex = c(0, 1)), newdata = fit$data[1:5, ]
    )
    expect_s3_class(comparison, "data.frame")
    expect_identical(nrow(comparison), 1L)
    expect_identical(comparison$term, "sex")
    expect_lt(comparison$estimate, 0)
    expect_lt(comparison$conf.low, comparison$estimate)
    expect_gt(comparison$conf.high, comparison$estimate)
  }
})

test_that("Integration with loo works as expected", {
  skip_if_not_installed("loo")
  skip_on_cran()
  skip_if_no_fits()

  suppressWarnings(expect_error(loo::loo(fit_marginal, cores = 2), NA))
  suppressWarnings(expect_error(loo::loo(fit_marginal_gamma, cores = 2), NA))
  suppressWarnings(
    expect_error(
      loo::loo(fit_marginal_weibull, cores = 2),
      NA
    )
  )
})
