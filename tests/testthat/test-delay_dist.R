test_that("epidist_delay_dist maps brms parameters to stats functions", {
  x <- c(0.5, 2, 7)
  ln <- epidist_delay_dist("lognormal")
  expect_identical(ln$dpars, c("mu", "sigma"))
  expect_identical(ln$dist, "plnorm")
  args <- ln$native(list(mu = 1.5, sigma = 0.4))
  expect_identical(args, list(meanlog = 1.5, sdlog = 0.4))
  expect_identical(do.call(ln$d, c(list(x), args)), dlnorm(x, 1.5, 0.4))
  expect_identical(do.call(ln$p, c(list(x), args)), plnorm(x, 1.5, 0.4))
  expect_identical(do.call(ln$q, c(list(0.5), args)), qlnorm(0.5, 1.5, 0.4))

  gam <- epidist_delay_dist(brms::brmsfamily("gamma", link = "log"))
  args <- gam$native(list(mu = 4, shape = 2))
  expect_identical(do.call(gam$d, c(list(x), args)), dgamma(x, 2, rate = 0.5))

  wb <- epidist_delay_dist(brms::weibull())
  args <- wb$native(list(mu = 4, shape = 2))
  expect_equal(
    do.call(wb$p, c(list(x), args)),
    pweibull(x, 2, scale = 4 / gamma(1.5)),
    tolerance = 1e-12
  )

  ex <- epidist_delay_dist("exponential")
  expect_identical(ex$dpars, "mu")
  args <- ex$native(list(mu = 4))
  expect_identical(do.call(ex$d, c(list(x), args)), dexp(x, rate = 0.25))
})

test_that("epidist_delay_dist inverts the mean and sd of each family", {
  mean <- c(4, 6)
  sd <- c(2, 5)
  for (name in c("lognormal", "gamma", "weibull")) {
    spec <- epidist_delay_dist(name)
    dpars <- spec$from_moments(mean, sd)
    expect_named(dpars, spec$dpars)
    withr::local_seed(1)
    args <- spec$native(lapply(dpars, `[`, 2))
    draws <- do.call(spec$r, c(list(2e5), args))
    expect_equal(mean(draws), mean[2], tolerance = 0.02)
    expect_equal(stats::sd(draws), sd[2], tolerance = 0.03)
    # The first element matches the analytic mean too
    expect_equal(
      .analytic_delay_summaries(name)$mean(lapply(dpars, `[`, 1)),
      mean[1],
      tolerance = 1e-8
    )
  }
  expect_identical(
    epidist_delay_dist("exponential")$from_moments(4, 4),
    list(mu = 4)
  )
})

test_that("epidist_delay_dist covers gengamma without an inverse", {
  skip_if_not_installed("flexsurv")
  spec <- epidist_delay_dist(gengamma())
  expect_identical(spec$dpars, c("mu", "sigma", "Q"))
  expect_null(spec$from_moments)
  args <- spec$native(list(mu = 1, sigma = 0.5, Q = 0.8))
  expect_equal(
    do.call(spec$d, c(list(2), args)),
    flexsurv::dgengamma(2, mu = 1, sigma = 0.5, Q = 0.8),
    tolerance = 1e-10
  )
})

test_that("epidist_delay_dist dispatches on the family class", {
  fit_family <- epidist_family(family = brms::lognormal())
  expect_identical(
    epidist_delay_dist(fit_family)$dist,
    epidist_delay_dist("lognormal")$dist
  )
  expect_error(epidist_delay_dist("not_a_family"))
  # Other packages add a method for their own family class
  epidist_delay_dist.mydelay <- function(family, ...) {
    return(list(dist = "pmine"))
  }
  registerS3method(
    "epidist_delay_dist", "mydelay", epidist_delay_dist.mydelay
  )
  mine <- structure(list(), class = "mydelay")
  expect_identical(epidist_delay_dist(mine)$dist, "pmine")
})
