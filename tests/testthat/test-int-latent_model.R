# fmt: skip file
test_that("epidist.epidist_latent_model Stan code has no syntax errors in the default case", { # nolint: line_length_linter.
  skip_on_cran()
  stancode <- epidist(
    data = prep_obs,
    fn = brms::make_stancode
  )
  expect_no_error(rstan::stanc(model_code = stancode))
})

test_that("epidist.epidist_latent_model samples from the prior according to marginal Kolmogorov-Smirnov tests in the default case.", { # nolint: line_length_linter.
  # Note: this test is stochastic. See note at the top of this script
  skip_on_cran()
  skip_if_no_fits()
  withr::local_seed(1)
  prior_samples <- epidist(
    data = prep_obs,
    fn = brms::brm,
    sample_prior = "only",
    seed = 1,
    silent = 2, refresh = 0,
    cores = 2
  )
  pred <- delay_parameter_draws(prior_samples)
  family <- lognormal()
  epidist_family <- epidist_family(data = prep_obs, family = family)
  epidist_formula <- epidist_formula(
    data = prep_obs,
    family = epidist_family,
    formula = mu ~ 1
  )
  epidist_prior <- epidist_prior(
    data = prep_obs,
    family = epidist_family,
    formula = epidist_formula,
    prior = NULL
  )
  param1 <- extract_normal_parameters_brms(epidist_prior[1, ])
  param2 <- extract_normal_parameters_brms(epidist_prior[2, ])
  samples1 <- rnorm(1000, mean = param1$mean, sd = param1$sd)
  samples2 <- exp(rnorm(1000, mean = param2$mean, sd = param2$sd))
  # suppressWarnings here used to prevent warnings about ties
  ks1 <- suppressWarnings(stats::ks.test(pred$mu, samples1))
  ks2 <- suppressWarnings(stats::ks.test(pred$sigma, samples2))
  # A correct prior gives a uniform p value, so a threshold of 0.01 rejects
  # one run in a hundred per parameter for no reason, on each of the four
  # platforms. A wrong prior on either parameter is separated from this one
  # by orders of magnitude rather than by a factor of ten, so 0.001 keeps
  # the check and makes the false alarm ten times rarer. See #733.
  testthat::expect_gt(ks1$p.value, 0.001)
  testthat::expect_gt(ks2$p.value, 0.001)
})

test_that("epidist.epidist_latent_model fits and the MCMC converges in the default case", { # nolint: line_length_linter.
  # Note: this test is stochastic. See note at the top of this script
  skip_on_cran()
  skip_if_no_fits()
  expect_s3_class(fit, "brmsfit")
  expect_s3_class(fit, "epidist_fit")
  expect_convergence(fit)
})

test_that("epidist.epidist_latent_model fits, the MCMC converges, and the draws of sigma are indeed a constant, when setting sigma = 1 (a constant)", { # nolint: line_length_linter.
  # Note: this test is stochastic. See note at the top of this script
  skip_on_cran()
  skip_if_no_fits()
  withr::local_seed(1)
  fit_constant <- epidist(
    data = prep_obs,
    formula = bf(mu ~ 1, sigma = 1),
    seed = 1,
    silent = 2, refresh = 0,
    cores = 2,
    chains = 2
  )
  expect_s3_class(fit_constant, "brmsfit")
  expect_s3_class(fit_constant, "epidist_fit")
  expect_convergence(fit_constant)
  sigma <- rstan::extract(fit_constant$fit, pars = "sigma")$sigma
  expect_true(all(sigma == 1))
})

test_that("epidist.epidist_latent_model Stan code has no syntax errors", { # nolint: line_length_linter.
  # Note: this test is stochastic. See note at the top of this script
  skip_on_cran()
  withr::local_seed(1)
  stancode_string <- epidist(
    data = prep_obs,
    family = lognormal(),
    seed = 1,
    silent = 2, refresh = 0,
    fn = brms::make_stancode
  )
  expect_no_error(rstan::stanc(model_code = stancode_string))
})

test_that("epidist.epidist_latent_model recovers the simulation settings for the delay distribution in the default case", { # nolint: line_length_linter.
  # Note: this test is stochastic. See note at the top of this script
  skip_on_cran()
  skip_if_no_fits()
  withr::local_seed(1)
  pred <- delay_parameter_draws(fit)
  # Unclear the extent to which we should expect parameter recovery here
  expect_equal(mean(pred$mu), meanlog, tolerance = 0.1)
  expect_equal(mean(pred$sigma), sdlog, tolerance = 0.1)
})

test_that("epidist.epidist_latent_model Stan code has no syntax errors in the gamma delay case", { # nolint: line_length_linter.
  skip_on_cran()
  stancode_gamma <- epidist(
    data = prep_obs_gamma,
    family = Gamma(link = "log"),
    formula = mu ~ 1,
    cores = 2,
    fn = brms::make_stancode
  )
  expect_no_error(rstan::stanc(model_code = stancode_gamma))
})

test_that("epidist.epidist_latent_model fits and the MCMC converges in the gamma delay case", { # nolint: line_length_linter.
  # Note: this test is stochastic. See note at the top of this script
  skip_on_cran()
  skip_if_no_fits()
  withr::local_seed(1)
  expect_s3_class(fit_gamma, "brmsfit")
  expect_s3_class(fit_gamma, "epidist_fit")
  expect_convergence(fit_gamma)
})

test_that("epidist.epidist_latent_model recovers the simulation settings for the delay distribution in the gamma delay case", { # nolint: line_length_linter.
  # Note: this test is stochastic. See note at the top of this script
  skip_on_cran()
  skip_if_no_fits()
  withr::local_seed(1)
  draws_gamma <- posterior::as_draws_df(fit_gamma$fit)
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

test_that("epidist.epidist_latent_model Stan code has no syntax errors for an alternative formula", { # nolint: line_length_linter.
  skip_on_cran()
  stancode_sex <- epidist(
    data = prep_obs_sex,
    formula = bf(mu ~ 1 + sex, sigma ~ 1 + sex),
    fn = brms::make_stancode,
    cores = 2
  )
  expect_no_error(rstan::stanc(model_code = stancode_sex))
})

test_that("epidist.epidist_latent_model recovers a sex effect", { # nolint: line_length_linter.
  # Note: this test is stochastic. See note at the top of this script
  skip_on_cran()
  skip_if_no_fits()
  withr::local_seed(1)
  draws <- posterior::as_draws_df(fit_sex$fit)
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
  expect_s3_class(fit_sex, "brmsfit")
  expect_s3_class(fit_sex, "epidist_fit")
  expect_convergence(fit_sex)
})

test_that("the latent model refits to some of its rows when windows overlap", {
  skip_on_cran()
  skip_if_no_fits()
  rows <- fit_overlap$data[-(1:10), ]
  refit <- update(
    fit_overlap,
    newdata = rows, chains = 1, iter = 500, seed = 1, refresh = 0
  )
  expect_identical(nrow(refit$data), nrow(rows))
  expect_identical(brms::ndraws(refit), 250L)
  np <- brms::nuts_params(refit)
  expect_identical(sum(np$Value[np$Parameter == "divergent__"]), 0)
})

test_that("the latent and marginal models agree when censoring windows overlap", { # nolint: line_length_linter.
  # Note: this test is stochastic. See note at the top of this script
  # The latent model bounds the primary event offset by the sampled secondary
  # offset when the two censoring windows overlap. That bound is a parameter,
  # so the reparameterisation carries a log(swindow) Jacobian. Without it the
  # latent model targets a different likelihood to the marginal model, and the
  # two disagree. The fixtures use weekly censoring windows, which leaves
  # around a quarter of observations overlapping.
  skip_on_cran()
  skip_if_no_fits()

  overlap_fraction <- mean(prep_obs_overlap$woverlap > 0)
  # Guard against the fixture drifting into a case with no overlap at all,
  # which would make the comparison below pass regardless of the adjustment.
  expect_gt(overlap_fraction, 0.2)

  pred_latent <- delay_parameter_draws(fit_overlap)
  pred_marginal <- delay_parameter_draws(fit_marginal_overlap)

  # The adjustment shows up in the standard deviation rather than the mean.
  # On this fixture the latent model gives sigma 0.518 against the marginal
  # model's 0.501, a relative difference of 0.03. Removing the Jacobian term
  # from the Stan code inflates it to 0.779, a relative difference of 0.56,
  # so the sigma check below is what makes this test worth having.
  expect_equal(
    mean(pred_latent$mu), mean(pred_marginal$mu),
    tolerance = 0.05
  )
  expect_equal(
    mean(pred_latent$sigma), mean(pred_marginal$sigma),
    tolerance = 0.1
  )
})

test_that("epidist.epidist_latent_model fits the gengamma family and recovers a gamma delay", { # nolint: line_length_linter.
  # Note: this test is stochastic. See note at the top of this script
  skip_on_cran()
  skip_if_no_fits()
  skip_if_not_installed("flexsurv")
  set.seed(1)
  fit <- epidist(
    data = prep_obs_gamma,
    family = gengamma(),
    seed = 1,
    chains = 2,
    cores = 2,
    silent = 2,
    refresh = 0,
    iter = 1000
  )
  expect_s3_class(fit, "epidist_fit")
  expect_convergence(fit)
  draws <- add_summaries(delay_parameter_draws(fit))
  expect_equal(mean(draws$mean), shape / rate, tolerance = 0.1)
  expect_equal(mean(draws$sd), sqrt(shape) / rate, tolerance = 0.15)
  log_lik <- brms::log_lik(fit, draw_ids = 1:5)
  expect_true(all(is.finite(log_lik)))
})
