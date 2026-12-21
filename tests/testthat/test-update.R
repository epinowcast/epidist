# `brms::update.brmsfit()` rebuilds a fit through `brms::brm()`. Mocking
# `brm()` shows what a recompile would be given without compiling a model.
# The fits are empty, so they get a blank `stanfit` and the sampler settings
# are given rather than read from the draws. The class is looked up in rstan,
# as only a fit loads its namespace and the integration tests are skipped on
# CRAN.
capture_recompile <- function(fit, ...) {
  fit$fit <- methods::new(
    methods::getClass("stanfit", where = asNamespace("rstan"))
  )
  seen <- new.env()
  local_mocked_bindings(
    brm = function(...) {
      seen$cxxflags <- Sys.getenv("PKG_CXXFLAGS")
      seen$args <- list(...)
      # A refit is a new `brmsfit`, without the `epidist_fit` class.
      class(fit) <- "brmsfit"
      return(fit)
    },
    .package = "brms"
  )
  out <- update(
    fit,
    recompile = TRUE, chains = 1, iter = 10, warmup = 5, thin = 1,
    control = list(), ...
  )
  return(list(out = out, seen = seen))
}

test_that("update passes rstan the primarycensored C++ header on recompile", {
  fit <- suppressMessages(
    epidist(prep_marginal_obs, backend = "rstan", empty = TRUE)
  )
  before <- Sys.getenv("PKG_CXXFLAGS", unset = NA)
  res <- capture_recompile(fit)
  expect_match(
    res$seen$cxxflags, primarycensored::pcd_stan_header(),
    fixed = TRUE
  )
  expect_true(res$seen$args$stan_model_args$allow_undefined)
  expect_identical(Sys.getenv("PKG_CXXFLAGS", unset = NA), before)
  expect_s3_class(res$out, "epidist_fit")
})

test_that("update passes cmdstanr the primarycensored C++ header on recompile", { # nolint: line_length_linter.
  skip_if_not_installed("cmdstanr")
  # brms records the CmdStan version in the fit, even an empty one.
  cmdstan_path <- getExportedValue("cmdstanr", "cmdstan_path")
  skip_if(is.null(tryCatch(cmdstan_path(), error = function(e) NULL)))
  fit <- suppressMessages(
    epidist(prep_marginal_obs, backend = "cmdstanr", empty = TRUE)
  )
  res <- capture_recompile(fit)
  expect_identical(
    res$seen$args$stan_model_args$user_header,
    primarycensored::pcd_stan_header()
  )
})

test_that("update keeps stan_model_args the caller gives", {
  fit <- suppressMessages(
    epidist(prep_marginal_obs, backend = "rstan", empty = TRUE)
  )
  res <- capture_recompile(fit, stan_model_args = list(verbose = TRUE))
  expect_true(res$seen$args$stan_model_args$verbose)
  expect_true(res$seen$args$stan_model_args$allow_undefined)
})

test_that("update applies epidist_fit_args() as epidist() does", {
  fit <- suppressMessages(
    epidist(prep_marginal_obs, backend = "rstan", empty = TRUE)
  )
  seen <- new.env()
  local_mocked_bindings(epidist_fit_args = function(data, args, ...) {
    assign("data", data, envir = seen)
    assign("dots", list(...), envir = seen)
    args$init <- 0
    args$cores <- NULL
    return(args)
  })
  res <- capture_recompile(fit, cores = 3)
  expect_identical(res$seen$args$init, 0)
  expect_null(res$seen$args$cores)
  # The method dispatches on the model the fit was made with.
  expect_s3_class(seen$data, "epidist_marginal_model")
  expect_identical(seen$dots$family, fit$family)
  expect_identical(seen$dots$formula, fit$formula)
})
