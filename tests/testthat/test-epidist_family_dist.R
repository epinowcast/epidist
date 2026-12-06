test_that("epidist_family_dist gives the stats functions of a family", {
  x <- c(0.5, 2, 7)
  ln <- epidist_family_dist("lognormal")
  expect_identical(ln$name, "lognormal")
  expect_identical(ln$dpars, c("mu", "sigma"))
  expect_identical(ln$dist, "plnorm")
  args <- ln$args(list(mu = 1.5, sigma = 0.4))
  expect_identical(args, list(meanlog = 1.5, sdlog = 0.4))
  expect_identical(do.call(ln$d, c(list(x), args)), dlnorm(x, 1.5, 0.4))
  expect_identical(do.call(ln$p, c(list(x), args)), plnorm(x, 1.5, 0.4))
  expect_identical(do.call(ln$q, c(list(0.5), args)), qlnorm(0.5, 1.5, 0.4))
  withr::local_seed(1)
  draws <- do.call(ln$r, c(list(3), args))
  withr::local_seed(1)
  expect_identical(draws, rlnorm(3, 1.5, 0.4))

  gam <- epidist_family_dist(brms::brmsfamily("gamma", link = "log"))
  expect_identical(gam$dpars, c("mu", "shape"))
  args <- gam$args(list(mu = 4, shape = 2))
  expect_identical(do.call(gam$d, c(list(x), args)), dgamma(x, 2, rate = 0.5))

  wb <- epidist_family_dist(brms::weibull())
  args <- wb$args(list(mu = 4, shape = 2))
  expect_identical(
    do.call(wb$p, c(list(x), args)),
    pweibull(x, 2, scale = 4 / gamma(1.5))
  )

  ex <- epidist_family_dist("exponential")
  expect_identical(ex$dpars, "mu")
  args <- ex$args(list(mu = 4))
  expect_identical(do.call(ex$d, c(list(x), args)), dexp(x, rate = 0.25))
})

test_that("epidist_family_dist gives the gengamma functions of flexsurv", {
  skip_if_not_installed("flexsurv")
  gg <- epidist_family_dist(gengamma())
  expect_identical(gg$name, "gengamma")
  expect_identical(gg$dpars, c("mu", "sigma", "Q"))
  args <- gg$args(list(mu = 1, sigma = 0.5, Q = 0.8))
  expect_equal(
    do.call(gg$d, c(list(c(1, 2, 5)), args)),
    flexsurv::dgengamma(c(1, 2, 5), mu = 1, sigma = 0.5, Q = 0.8),
    tolerance = 1e-10
  )
  expect_equal(
    do.call(gg$p, c(list(2), args)),
    flexsurv::pgengamma(2, mu = 1, sigma = 0.5, Q = 0.8),
    tolerance = 1e-10
  )
  expect_type(gg$r, "closure")
})

test_that("epidist_family_dist resolves the families of models and fits", {
  family <- epidist_family(family = brms::lognormal())
  expect_identical(epidist_family_dist(family)$dist, "plnorm")
  fit <- structure(list(family = brms::weibull()), class = "brmsfit")
  expect_identical(epidist_family_dist(fit)$dist, "pweibull")
  expect_error(epidist_family_dist("student"), "student")
})
