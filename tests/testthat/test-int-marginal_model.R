# fmt: skip file
test_that("epidist.epidist_marginal_model Stan code has no syntax errors in the default case", { # nolint: line_length_linter.
  skip_on_cran()
  stancode <- suppressMessages(epidist(
    data = prep_marginal_obs,
    fn = brms::make_stancode
  ))
  expect_no_error(rstan::stanc(model_code = stancode))
})

test_that("epidist.epidist_marginal_model compiles and fits with cmdstanr", { # nolint: line_length_linter.
  skip_on_cran()
  skip_if_not_installed("cmdstanr")
  cmdstan_path <- getExportedValue("cmdstanr", "cmdstan_path")
  skip_if(is.null(tryCatch(cmdstan_path(), error = function(e) NULL)))
  fit <- suppressMessages(epidist(
    data = prep_marginal_obs, backend = "cmdstanr", chains = 1,
    iter = 200, refresh = 0, seed = 1, silent = 2
  ))
  expect_s3_class(fit, "epidist_fit")
  expect_identical(dim(brms::log_lik(fit)), c(100L, nrow(fit$data)))
})

test_that("epidist.epidist_marginal_model fits and the MCMC converges in the default case", { # nolint: line_length_linter.
  # Note: this test is stochastic. See note at the top of this script
  skip_on_cran()
  skip_if_no_fits()
  expect_s3_class(fit_marginal, "brmsfit")
  expect_s3_class(fit_marginal, "epidist_fit")
  expect_convergence(fit_marginal)
})

test_that("epidist.epidist_marginal_model recovers the simulation settings for the delay distribution in the default case", { # nolint: line_length_linter.
  # Note: this test is stochastic. See note at the top of this script
  skip_on_cran()
  skip_if_no_fits()
  withr::local_seed(1)
  pred <- delay_parameter_draws(fit_marginal)
  expect_equal(mean(pred$mu), meanlog, tolerance = 0.1)
  expect_equal(mean(pred$sigma), sdlog, tolerance = 0.1)
})

test_that("epidist.epidist_marginal_model fits and the MCMC converges in the gamma delay case", { # nolint: line_length_linter.
  # Note: this test is stochastic. See note at the top of this script
  skip_on_cran()
  skip_if_no_fits()
  withr::local_seed(1)
  expect_s3_class(fit_marginal_gamma, "brmsfit")
  expect_s3_class(fit_marginal_gamma, "epidist_fit")
  expect_convergence(fit_marginal_gamma)
})

test_that("epidist.epidist_marginal_model recovers the simulation settings for the delay distribution in the gamma delay case", { # nolint: line_length_linter.
  # Note: this test is stochastic. See note at the top of this script
  skip_on_cran()
  skip_if_no_fits()
  withr::local_seed(1)
  draws_gamma <- posterior::as_draws_df(fit_marginal_gamma$fit)
  draws_gamma_mu <- exp(draws_gamma$Intercept)
  draws_gamma_shape <- exp(draws_gamma$Intercept_shape)
  draws_gamma_mu_ecdf <- ecdf(draws_gamma_mu)
  draws_gamma_shape_ecdf <- ecdf(draws_gamma_shape)
  quantile_mu <- draws_gamma_mu_ecdf(mu)
  quantile_shape <- draws_gamma_shape_ecdf(shape)
  expect_gte(quantile_mu, 0.025)
  expect_lte(quantile_mu, 0.975)
  expect_gte(quantile_shape, 0.025)
  expect_lte(quantile_shape, 0.975)
})

test_that("epidist.epidist_marginal_model fits and recovers a sex effect", { # nolint: line_length_linter.
  # Note: this test is stochastic. See note at the top of this script
  skip_on_cran()
  skip_if_no_fits()
  withr::local_seed(1)
  expect_s3_class(fit_marginal_sex, "brmsfit")
  expect_s3_class(fit_marginal_sex, "epidist_fit")
  expect_convergence(fit_marginal_sex)

  draws <- posterior::as_draws_df(fit_marginal_sex$fit)
  expect_equal(mean(draws$b_Intercept), meanlog_m, tolerance = 0.3)
  expect_equal(
    mean(draws$b_Intercept + draws$b_sex), meanlog_f,
    tolerance = 0.3
  )
  expect_equal(mean(exp(draws$b_sigma_Intercept)), sdlog_m, tolerance = 0.3)
  expect_equal(
    mean(exp(draws$b_sigma_Intercept + draws$b_sigma_sex)),
    sdlog_f,
    tolerance = 0.3
  )
})

test_that("epidist.epidist_marginal_model recovers a sex effect with center = FALSE", { # nolint: line_length_linter.
  # Note: this test is stochastic. See note at the top of this script
  skip_on_cran()
  skip_if_no_fits()
  fit <- suppressMessages(epidist(
    data = prep_marginal_obs_sex,
    formula = bf(mu ~ 1 + sex, center = FALSE) +
      brms::lf(sigma ~ 1 + sex, center = FALSE),
    seed = 1,
    iter = 1000,
    cores = 2,
    chains = 2,
    silent = 2,
    refresh = 0
  ))
  expect_convergence(fit)

  draws <- posterior::as_draws_df(fit$fit)
  # The centred intercepts `brms` samples by default are not in the model.
  expect_false(any(c("Intercept", "Intercept_sigma") %in% names(draws)))
  expect_equal(mean(draws$b_Intercept), meanlog_m, tolerance = 0.3)
  expect_equal(
    mean(draws$b_Intercept + draws$b_sex), meanlog_f,
    tolerance = 0.3
  )
  expect_equal(mean(exp(draws$b_sigma_Intercept)), sdlog_m, tolerance = 0.3)
  expect_equal(
    mean(exp(draws$b_sigma_Intercept + draws$b_sigma_sex)),
    sdlog_f,
    tolerance = 0.3
  )

  prior <- brms::prior_summary(fit)
  intercepts <- prior[prior$class == "b" & prior$coef == "Intercept", ]
  expect_setequal(intercepts$prior, c("normal(1, 1)", "normal(-0.7, 0.4)"))
})

test_that("epidist.epidist_marginal_model fits the gengamma family and recovers a gamma delay", { # nolint: line_length_linter.
  # Note: this test is stochastic. See note at the top of this script
  skip_on_cran()
  skip_if_no_fits()
  skip_if_not_installed("flexsurv")
  set.seed(1)
  fit <- suppressMessages(epidist(
    data = prep_marginal_obs_gamma,
    family = gengamma(),
    seed = 1,
    chains = 2,
    cores = 2,
    silent = 2,
    refresh = 0,
    iter = 1000
  ))
  expect_s3_class(fit, "epidist_fit")
  expect_convergence(fit)
  # The data are gamma with shape 2 and scale 3, the shape = 1 special case,
  # so the delay mean and standard deviation are recovered even though the
  # two shape parameters trade off against each other
  draws <- add_summaries(delay_parameter_draws(fit))
  expect_equal(mean(draws$mean), shape / rate, tolerance = 0.1)
  expect_equal(mean(draws$sd), sqrt(shape) / rate, tolerance = 0.15)
  log_lik <- brms::log_lik(fit, draw_ids = 1:5)
  expect_true(all(is.finite(log_lik)))
  pred <- brms::posterior_predict(fit, draw_ids = 1:5)
  expect_identical(dim(pred), c(5L, nrow(fit$data)))
  expect_true(all(pred >= 0))
})
