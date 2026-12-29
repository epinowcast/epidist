# A group effect with a known covariance matrix, `gr(site, cov = A)`. `brms`
# looks the matrix up in `data2`.
sites <- c("s1", "s2", "s3")
known <- diag(0.5, 3) + 0.5
dimnames(known) <- list(sites, sites)

add_site <- function(data) {
  data$site <- rep_len(sites, nrow(data))
  return(data)
}

data2_models <- list(
  naive = as_epidist_naive_model(add_site(sim_obs)),
  marginal = as_epidist_marginal_model(add_site(sim_obs)),
  latent = as_epidist_latent_model(add_site(sim_obs)),
  meta = add_site(prep_meta_obs)
)

by_site <- bf(mu ~ 1 + (1 | gr(site, cov = A)))

data2_fit <- function(data, ...) {
  return(suppressMessages(
    epidist(data, ..., backend = "rstan", empty = TRUE)
  ))
}

test_that("epidist() fits a term that needs data2", {
  for (data in data2_models) {
    fit <- data2_fit(data, formula = by_site, data2 = list(A = known))
    expect_identical(fit$data2$A, known)
    expect_equal(
      tcrossprod(brms::standata(fit)$Lcov_1), known,
      ignore_attr = TRUE, tolerance = 1e-8
    )
    # The priors are those of the same term without the matrix.
    plain <- data2_fit(data, formula = bf(mu ~ 1 + (1 | site)))
    expect_identical(as.data.frame(fit$prior), as.data.frame(plain$prior))
  }
})

test_that("epidist() fits other terms that need data2", {
  near <- 1 - diag(3)
  dimnames(near) <- dimnames(known)
  many <- data2_fit(
    data2_models$marginal,
    formula = bf(mu ~ 1, sigma ~ 1 + (1 | mm(site, site, cov = A))),
    data2 = list(A = known)
  )
  expect_identical(many$data2$A, known)
  spatial <- data2_fit(
    data2_models$marginal,
    formula = bf(mu ~ 1 + car(A, gr = site)), data2 = list(A = near)
  )
  expect_equal(
    as.matrix(spatial$data2$A), near,
    tolerance = 1e-8
  )
})

test_that("epidist() gives data2 to the methods of a model", {
  seen <- new.env()
  local_mocked_bindings(
    epidist_stancode = function(data, ...) {
      seen$stancode <- list(...)$data2
      return(NULL)
    },
    epidist_model_prior = function(data, ...) {
      seen$prior <- list(...)$data2
      return(NULL)
    }
  )
  epidist(
    data2_models$naive,
    formula = by_site, data2 = list(A = known), fn = function(...) list()
  )
  expect_identical(seen$stancode, list(A = known))
  expect_identical(seen$prior, list(A = known))
})

test_that("epidist_model_prior() uses data2 for a study's growth rate", {
  estimates <- suppressMessages(as_epidist_estimates_data(data.frame(
    study = rep(sites, each = 2),
    type = c("mean", "sd"),
    value = c(7.5, 3.6, 6.4, 3.0, 7, 3.2),
    n = 120,
    relative_obs_time = 20,
    trunc_adjusted = FALSE,
    trunc_design = "accrual",
    cens_adjusted = 0,
    growth_rate = c(NA, NA, 0.1, 0.1, NA, NA),
    growth_rate_sd = c(NA, NA, 0.02, 0.02, NA, NA),
    stringsAsFactors = FALSE
  )))
  meta <- suppressMessages(as_epidist_meta_model(estimates = estimates))
  family <- epidist_family(meta, lognormal())
  formula <- epidist_formula(
    meta, family, bf(mu ~ 1 + (1 | gr(study, cov = A)))
  )
  prior <- epidist_model_prior(meta, formula, data2 = list(A = known))
  expect_identical(prior$prior[prior$coef == "studys2"], "normal(0.1, 0.02)")
})

test_that("update() keeps or replaces data2", {
  other <- diag(3)
  dimnames(other) <- dimnames(known)
  fit <- data2_fit(
    data2_models$marginal,
    formula = by_site, data2 = list(A = known)
  )
  fit$fit <- methods::new(
    methods::getClass("stanfit", where = asNamespace("rstan"))
  )
  refit <- function(...) {
    return(suppressMessages(update(
      fit,
      recompile = TRUE, empty = TRUE, chains = 1, iter = 10, warmup = 5,
      thin = 1, control = list(), ...
    )))
  }
  expect_identical(refit()$data2$A, known)
  expect_identical(refit(data2 = list(A = other))$data2$A, other)
  sigma <- prior("normal(-1, 0.2)", class = "Intercept", dpar = "sigma")
  changed <- refit(prior = sigma)
  expect_identical(changed$data2$A, known)
  expect_match(brms::stancode(changed), "-1, 0.2", fixed = TRUE)
})
