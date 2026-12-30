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

empty_fit <- function(data, ...) {
  return(suppressMessages(
    epidist(data, ..., backend = "rstan", empty = TRUE)
  ))
}

# The priors a first fit has and those an update() would refit with.
prior_rows <- function(prior) {
  cols <- c("prior", .prior_match_cols(), "lb", "ub")
  rows <- as.data.frame(prior)[cols]
  return(sort(do.call(paste, c(rows, sep = "|"))))
}

expect_first_fit_priors <- function(fit, first, ...) {
  refit <- capture_recompile(fit, ...)$seen$args
  prior <- brms::validate_prior(
    refit$prior, refit$formula,
    data = refit$data, stanvars = refit$stanvars
  )
  return(expect_identical(prior_rows(prior), prior_rows(first$prior)))
}

test_that("update puts the user's priors over the default ones, as a first fit does", { # nolint: line_length_linter.
  mu <- prior("normal(2, 0.5)", class = "Intercept")
  sigma <- prior("normal(-1, 0.2)", class = "Intercept", dpar = "sigma")
  models <- list(
    naive = prep_naive_obs, marginal = prep_marginal_obs, latent = prep_obs,
    meta = prep_meta_obs
  )
  for (model in models) {
    fit <- empty_fit(model)
    expect_first_fit_priors(fit, empty_fit(model, prior = mu), prior = mu)
    expect_first_fit_priors(fit, empty_fit(model, prior = sigma), prior = sigma)
    # Priors the user gave the first fit are kept too.
    fit <- empty_fit(model, prior = sigma)
    both <- empty_fit(model, prior = mu + sigma)
    expect_first_fit_priors(fit, both, prior = mu)
    # Without the default priors, there are none to keep.
    fit <- empty_fit(model, prior = sigma, merge_priors = FALSE)
    both <- empty_fit(model, prior = mu + sigma, merge_priors = FALSE)
    expect_first_fit_priors(fit, both, prior = mu)
  }
})

test_that("summary() names the data of a fit rather than printing it", {
  for (model in list(prep_naive_obs, prep_marginal_obs, prep_obs)) {
    fit <- empty_fit(model)
    expect_identical(summary(fit)$data_name, "transformed_data")
    again <- capture_recompile(fit)$out
    expect_identical(summary(again)$data_name, "transformed_data")

    refit <- capture_recompile(fit, newdata = fit$data[1:5, ])
    expect_identical(nrow(refit$seen$args$data), 5L)
    expect_identical(summary(refit$out)$data_name, "newdata")
  }
})

test_that("update keeps the latent model's window priors", {
  fit <- suppressMessages(epidist(prep_obs, backend = "rstan", empty = TRUE))
  window <- set_prior("pwindow_raw ~ beta(2, 2)", check = FALSE)
  res <- NULL
  expect_warning(
    {
      res <- capture_recompile(fit, prior = window)
    },
    "not fully supported"
  )
  manual <- res$seen$args$prior
  manual <- manual$prior[.is_manual_prior(manual)]
  expect_setequal(
    manual, c("pwindow_raw ~ beta(2, 2)", "swindow_raw ~ uniform(0, 1);")
  )
  # They stay through a second update with another prior.
  fit$prior <- res$seen$args$prior
  again <- capture_recompile(
    fit,
    prior = prior("normal(2, 0.5)", class = "Intercept")
  )$seen$args$prior
  expect_setequal(again$prior[.is_manual_prior(again)], manual)
  expect_error(
    capture_recompile(
      fit,
      prior = set_prior("swindow_raw ~ beta(2, 2)", check = FALSE)
    ),
    "must be uniform"
  )
})

test_that("update leaves the priors alone when it is given none", {
  fit <- suppressMessages(
    epidist(prep_marginal_obs, backend = "rstan", empty = TRUE)
  )
  expect_identical(capture_recompile(fit)$seen$args$prior, fit$prior,
    ignore_attr = TRUE
  )
  expect_error(capture_recompile(fit, prior = "normal(0, 1)"), "brmsprior")
})

test_that("update with a prior matches a first fit to new data or a new formula", { # nolint: line_length_linter.
  sigma <- prior("normal(-1, 0.2)", class = "Intercept", dpar = "sigma")
  # `brms` sets its own default for `mu` from the delays, so it changes too.
  longer <- prep_naive_obs
  longer$delay <- longer$delay * 4
  for (merge in c(TRUE, FALSE)) {
    fit <- empty_fit(prep_naive_obs, prior = sigma, merge_priors = merge)
    first <- empty_fit(longer, prior = sigma, merge_priors = merge)
    expect_first_fit_priors(fit, first, prior = sigma, newdata = first$data)
  }

  slope <- prior("normal(0, 1)", class = "b")
  model <- prep_naive_obs
  model$x <- rep_len(c(0.5, 1, 2), nrow(model))
  with_x <- empty_fit(model, formula = mu ~ x, prior = slope + sigma)
  expect_first_fit_priors(
    empty_fit(model), with_x,
    prior = slope + sigma, formula. = ~ . + x, newdata = model
  )
  expect_first_fit_priors(
    with_x, empty_fit(model, prior = sigma),
    prior = sigma, formula. = ~ . - x
  )
})

test_that("a second update keeps the priors of the first and the defaults", {
  mu <- prior("normal(2, 0.5)", class = "Intercept")
  sigma <- prior("normal(-1, 0.2)", class = "Intercept", dpar = "sigma")
  fit <- empty_fit(prep_obs)
  once <- fit
  once$prior <- capture_recompile(fit, prior = mu)$seen$args$prior
  expect_first_fit_priors(
    once, empty_fit(prep_obs, prior = mu + sigma),
    prior = sigma
  )
})

test_that("the latent model has the overlaps of the rows it is fitted to", {
  # The windows of the first rows overlap in some and not in others, so
  # leaving them out moves the rest.
  dropped <- 1:10
  kept <- prep_obs_overlap[-dropped, ]
  kept$.row_id <- seq_len(nrow(kept))
  first <- brms::standata(empty_fit(kept))

  # An update() to some of the rows, as in kfold().
  fit <- empty_fit(prep_obs_overlap)
  refit <- capture_recompile(fit, newdata = fit$data[-dropped, ])$seen$args
  refit <- brms::make_standata(
    refit$formula,
    data = refit$data, stanvars = refit$stanvars
  )
  expect_equal(refit, first, ignore_attr = TRUE)

  # Rows left out of the model data before the fit.
  subset <- brms::standata(empty_fit(prep_obs_overlap[-dropped, ]))
  expect_equal(subset, first, ignore_attr = TRUE)

  # Rows brms drops as a covariate is missing.
  model <- prep_obs_overlap
  model$x <- rep_len(0:1, nrow(model))
  kept$x <- model$x[-dropped]
  model$x[dropped] <- NA
  missing <- suppressWarnings(empty_fit(model, formula = mu ~ x))
  first <- empty_fit(kept, formula = mu ~ x)
  expect_equal(
    brms::standata(missing), brms::standata(first),
    ignore_attr = TRUE
  )
})

test_that("update() uses the stanvars it is given", {
  # A package that extends epidist can rebuild them for the new data.
  fit <- empty_fit(prep_obs_overlap)
  own <- fit$stanvars + brms::stanvar(3, name = "extra", scode = "int extra;")
  args <- capture_recompile(
    fit,
    newdata = fit$data[-(1:10), ], stanvars = own
  )$seen$args
  expect_identical(args$stanvars, own)
})
