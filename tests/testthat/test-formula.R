# fmt: skip file
prep_obs_gamma <- as_epidist_latent_model(sim_obs_gamma)

family_lognormal <- epidist_family(prep_obs, family = lognormal())

test_that("epidist_formula with default settings produces a brmsformula with the correct intercept only formula", { # nolint: line_length_linter.
  form <- epidist_formula(
    prep_obs,
    family = family_lognormal, formula = mu ~ 1
  )
  expect_s3_class(form, "brmsformula")
  expect_identical(
    as_string_formula(form$formula),
    "delay | vreal(relative_obs_time, pwindow, swindow) ~ 1"
  )
  expect_identical(
    as_string_formula(form$pforms$sigma),
    "sigma ~ 1"
  )
  form_explicit <- epidist_formula(
    prep_obs,
    family = family_lognormal, formula = bf(mu ~ 1, sigma ~ 1)
  )
  attr(form$pforms$sigma, ".Environment") <- NULL
  attr(form_explicit$pforms$sigma, ".Environment") <- NULL
  expect_identical(form, form_explicit)
})

test_that("epidist_formula with custom formulas produces a brmsformula with correct custom formulas", { # nolint: line_length_linter.
  prep_obs$sex <- rbinom(n = nrow(prep_obs), size = 1, prob = 0.5)
  form_sex <- epidist_formula(
    prep_obs,
    family = family_lognormal,
    formula = bf(mu ~ 1 + sex, sigma ~ 1 + sex)
  )
  expect_s3_class(form_sex, "brmsformula")
  expect_identical(
    as_string_formula(form_sex$formula),
    "delay | vreal(relative_obs_time, pwindow, swindow) ~ 1 + sex"
  )
  expect_identical(
    as_string_formula(form_sex$pforms$sigma),
    "sigma ~ 1 + sex"
  )
})

test_that("epidist_formula with custom formulas errors for incorrect custom formulas", { # nolint: line_length_linter.
  expect_error(
    epidist_formula(
      prep_obs,
      family = family_lognormal,
      formula = bf(mu ~ 1 + age, sigma ~ 1)
    )
  )
  expect_error(
    epidist_formula(
      prep_obs,
      family = family_lognormal,
      formula = bf(mu ~ 1, sigma ~ 1 + age)
    )
  )
  expect_error(
    epidist_formula(
      prep_obs,
      family = family_lognormal,
      formula = bf(list(), sigma ~ 1)
    )
  )
  expect_error(
    epidist_formula(
      prep_obs,
      family = family_lognormal,
      formula = bf(mu ~ 1, shape ~ 1)
    )
  )
})

test_that("epidist_formula keeps a non-linear formula as it is written", {
  models <- list(
    naive = prep_naive_obs, marginal = prep_marginal_obs, latent = prep_obs,
    meta = prep_meta_obs
  )
  # `-`, `*` and `^` are arithmetic here, not terms to remove or expand.
  rhs <- c("a - b * x", "a * exp(-b * x)", "a * (1 + x)^b")
  for (model in models) {
    model$x <- rep_len(c(0.5, 1, 2), nrow(model))
    family <- epidist_family(model, family = lognormal())
    for (f in rhs) {
      form <- epidist_formula(
        model,
        family = family,
        formula = bf(
          as.formula(paste("mu ~", f)), a + b ~ 1,
          nl = TRUE, loop = FALSE
        )
      )
      expect_identical(form$formula[[3]], str2lang(f))
      expect_true(attr(form$formula, "nl"))
      expect_false(attr(form$formula, "loop"))
      expect_true("x" %in% all.vars(brms::brmsterms(form)$allvars))
    }
  }
})

test_that("epidist passes the covariates of a non-linear formula to Stan", {
  models <- list(
    naive = prep_naive_obs, marginal = prep_marginal_obs, latent = prep_obs,
    meta = prep_meta_obs
  )
  for (model in models) {
    model$x <- rep_len(c(0.5, 1, 2), nrow(model))
    model$z <- rep_len(c(0, 1), nrow(model))
    # `x` is in the main formula and `z` only in that of a parameter of it.
    formula <- bf(mu ~ a - b * x, a ~ 1 + z, b ~ 1, nl = TRUE)
    code <- suppressMessages(
      epidist(model, formula = formula, fn = brms::make_stancode)
    )
    expect_match(code, "mu[n] = (nlp_a[n] - nlp_b[n] * C_1[n]);", fixed = TRUE)
    data <- suppressMessages(
      epidist(model, formula = formula, fn = brms::make_standata)
    )
    expect_setequal(data$C_1, c(0.5, 1, 2))
    expect_setequal(data$X_a[, "z"], c(0, 1))
  }
})

test_that("epidist_formula keeps the options of a linear formula", {
  models <- list(
    naive = prep_naive_obs, marginal = prep_marginal_obs, latent = prep_obs,
    meta = prep_meta_obs
  )
  for (model in models) {
    model$x <- rep_len(c(0.5, 1, 2), nrow(model))
    form <- epidist_formula(
      model,
      family = epidist_family(model, family = lognormal()),
      formula = bf(
        mu ~ 1 + x,
        center = FALSE, cmc = FALSE, sparse = TRUE, decomp = "QR"
      )
    )
    options <- attributes(form$formula)
    expect_false(options$center)
    expect_false(options$cmc)
    expect_true(options$sparse)
    expect_identical(options$decomp, "QR")
    expect_identical(form$formula[[3]], quote(1 + x))
  }
})

test_that("epidist passes center = FALSE to Stan for every parameter", {
  models <- list(
    naive = prep_naive_obs, marginal = prep_marginal_obs, latent = prep_obs,
    meta = prep_meta_obs
  )
  formula <- bf(mu ~ 1 + x, center = FALSE) +
    brms::lf(sigma ~ 1 + x, center = FALSE)
  for (model in models) {
    model$x <- rep_len(c(0.5, 1, 2), nrow(model))
    code <- suppressMessages(
      epidist(model, formula = formula, fn = brms::make_stancode)
    )
    expect_no_match(code, "Intercept;", fixed = TRUE)
    expect_no_match(code, "Xc", fixed = TRUE)
    expect_match(code, "normal_lpdf(b[1] | 1, 1)", fixed = TRUE)
    expect_match(code, "normal_lpdf(b_sigma[1] | -0.7, 0.4)", fixed = TRUE)
  }
})

test_that("epidist keeps the unused variables of a formula in the data", {
  models <- list(
    naive = prep_naive_obs, marginal = prep_marginal_obs, latent = prep_obs,
    meta = prep_meta_obs
  )
  for (model in models) {
    model$x <- rep_len(c(0.5, 1, 2), nrow(model))
    expect_no_error(suppressMessages(epidist(
      model,
      formula = bf(mu ~ 1, unused = ~x), fn = brms::make_standata
    )))
  }
})

test_that("epidist_formula_model accepts a plain formula", {
  models <- list(
    naive = prep_naive_obs, marginal = prep_marginal_obs, latent = prep_obs
  )
  for (model in models) {
    form <- epidist_formula_model(model, mu ~ sex)
    expect_identical(form[[3]], quote(sex))
    expect_match(as_string_formula(form), "^delay")
  }
})
