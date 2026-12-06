# fmt: skip file
test_that("as_epidist_marginal_model.epidist_linelist_data with default settings an object with the correct classes", { # nolint: line_length_linter.
  prep_marginal_obs <- as_epidist_marginal_model(sim_obs)
  expect_s3_class(prep_marginal_obs, "data.frame")
  expect_s3_class(prep_marginal_obs, "epidist_marginal_model")
})

test_that("as_epidist_marginal_model.epidist_linelist_data errors when passed incorrect inputs", { # nolint: line_length_linter.
  expect_error(as_epidist_marginal_model(list()))
  expect_error(as_epidist_marginal_model(suppressWarnings(sim_obs[, 1])))
})

test_that("as_epidist_marginal_model.epidist_linelist_data respects weight variable", { # nolint: line_length_linter.
  # Create test data with a weight column
  weighted_data <- sim_obs
  weighted_data$counts <- rep_len(c(1, 2), nrow(weighted_data))

  # Check weighted model has correct n values
  weighted_model <- as_epidist_marginal_model(
    weighted_data,
    weight = "counts"
  )
  expect_identical(weighted_model$n, weighted_data$counts)

  # Check unweighted model has n=1
  unweighted_model <- as_epidist_marginal_model(sim_obs)
  expect_true(all(unweighted_model$n == 1))
})

test_that(
  "as_epidist_marginal_model.epidist_linelist_data errors with invalid weight column", # nolint: line_length_linter.
  {
    expect_error(
      as_epidist_marginal_model(sim_obs, weight = "nonexistent_column"),
      regexp = "Names must include the elements"
    )
  }
)

test_that(
  "as_epidist_marginal_model defaults delay_min to 0",
  {
    model <- as_epidist_marginal_model(sim_obs)
    expect_true("delay_min" %in% names(model))
    expect_true(all(model$delay_min == 0))
  }
)

test_that(
  "as_epidist_marginal_model handles scalar delay_min",
  {
    model <- as_epidist_marginal_model(sim_obs, delay_min = 1)
    expect_true(all(model$delay_min == 1))
  }
)

test_that(
  "as_epidist_marginal_model handles column name delay_min",
  {
    data_with_min <- sim_obs
    data_with_min$my_min <- 0
    model <- as_epidist_marginal_model(
      data_with_min,
      delay_min = "my_min"
    )
    expect_true(all(model$delay_min == 0))
  }
)

test_that(
  "as_epidist_marginal_model inherits delay_min from data",
  {
    data_with_min <- sim_obs
    data_with_min$delay_min <- 0
    model <- as_epidist_marginal_model(data_with_min)
    expect_true(all(model$delay_min == 0))
  }
)

test_that(
  "as_epidist_marginal_model errors with invalid delay_min",
  {
    expect_error(
      as_epidist_marginal_model(
        sim_obs,
        delay_min = "nonexistent"
      ),
      regexp = "Names must include the elements"
    )
    expect_error(
      as_epidist_marginal_model(sim_obs, delay_min = -1)
    )
    expect_error(
      as_epidist_marginal_model(sim_obs, delay_min = TRUE),
      "delay_min"
    )
    expect_error(
      as_epidist_marginal_model(sim_obs, delay_min = NA_real_)
    )
    expect_error(
      as_epidist_marginal_model(sim_obs, delay_min = c(1, 2))
    )
  }
)

test_that(
  "assert_epidist.epidist_marginal_model errors when delay_lwr < delay_min", # nolint
  {
    bad_data <- prep_marginal_obs
    expect_warning(
      {
        bad_data$delay_min <- bad_data$delay_lwr + 1
      },
      "delay_lwr must be greater than or equal to delay_min"
    )
    expect_false(is_epidist_marginal_model(bad_data))
    expect_error(
      assert_epidist(new_epidist_marginal_model(bad_data)),
      "delay_lwr must be greater than or equal to delay_min"
    )
  }
)

test_that(
  "as_epidist_marginal_model.epidist_linelist_data handles obs_time_threshold correctly", # nolint
  {
    # Create test data with some large observation times
    test_data <- sierra_leone_ebola_data |>
      dplyr::filter(date_of_sample_tested < as.Date("2015-01-01")) |>
      as_epidist_linelist_data(
        pdate_lwr = "date_of_symptom_onset",
        sdate_lwr = "date_of_sample_tested"
      ) |>
      suppressMessages()

    # Check threshold behaviour with default threshold = 2
    msgs <- capture_messages(
      model_default <- as_epidist_marginal_model(test_data) # nolint
    )
    expect_match(msgs, "Setting 2008", all = FALSE)
    expect_match(msgs, "relative observation time", all = FALSE)
    expect_match(msgs, "relative_obs_time", all = FALSE)
    expect_match(msgs, "maximum delay", all = FALSE)
    expect_match(msgs, "orig_relative_obs_time", all = FALSE)
    expect_match(msgs, "right[[:space:]]+truncation", all = FALSE)
    expect_match(msgs, "obs_time_threshold", all = FALSE)
    expect_true(any(is.infinite(model_default$relative_obs_time)))
    expect_identical(sum(is.infinite(model_default$relative_obs_time)), 2008L)

    # Check threshold behaviour with custom threshold = 4
    expect_message(
      model_custom <- as_epidist_marginal_model( # nolint
        test_data,
        obs_time_threshold = 1
      ),
      "Setting"
    )
    expect_true(any(is.infinite(model_custom$relative_obs_time)))
    expect_identical(sum(is.infinite(model_custom$relative_obs_time)), 4949L)

    # Check threshold behaviour with no observations beyond threshold
    expect_no_message(
      model_none <- as_epidist_marginal_model( # nolint
        test_data,
        obs_time_threshold = 100
      )
    )
    expect_false(any(is.infinite(model_none$relative_obs_time)))
  }
)


test_that(
  "as_epidist_marginal_model.epidist_aggregate_data works with aggregate data",
  {
    # Check no error when creating marginal model from aggregate data
    expect_no_error(
      marginal_agg <- as_epidist_marginal_model(agg_sim_obs) # nolint
    )

    # Check classes
    expect_s3_class(marginal_agg, "data.frame")
    expect_s3_class(marginal_agg, "epidist_marginal_model")
    expect_s3_class(marginal_agg, "epidist_aggregate_data")
    expect_s3_class(marginal_agg, "epidist_linelist_data")
    # Check passes assert_epidist for each class using S3 dispatch
    expect_no_error(assert_epidist.epidist_marginal_model(marginal_agg))
    expect_no_error(assert_epidist.epidist_aggregate_data(marginal_agg))
    expect_no_error(assert_epidist.epidist_linelist_data(marginal_agg))

    # Check n values preserved
    expect_identical(marginal_agg$n, agg_sim_obs$n)
  }
)

test_that(
  "as_epidist_marginal_model.epidist_aggregate_data preserves stratification",
  {
    # Create marginal model from stratified aggregate data
    marginal_agg_sex <- as_epidist_marginal_model(agg_sim_obs_sex)

    # Check sex column preserved
    expect_true("sex" %in% names(marginal_agg_sex))

    # Check sex values match original data
    expect_identical(
      sort(unique(marginal_agg_sex$sex)),
      sort(unique(agg_sim_obs_sex$sex))
    )

    # Check n values preserved
    expect_identical(marginal_agg_sex$n, agg_sim_obs_sex$n)
  }
)

# Make this data available for other tests
family_lognormal <- epidist_family(prep_marginal_obs, family = lognormal())

test_that("is_epidist_marginal_model returns TRUE for correct input", { # nolint: line_length_linter.
  expect_true(is_epidist_marginal_model(prep_marginal_obs))
  expect_true({
    x <- list()
    class(x) <- "epidist_marginal_model"
    is_epidist_marginal_model(x)
  })
})

test_that("is_epidist_marginal_model returns FALSE for incorrect input", { # nolint: line_length_linter.
  expect_false(is_epidist_marginal_model(list()))
  expect_false({
    x <- list()
    class(x) <- "epidist_marginal_model_extension"
    is_epidist_marginal_model(x)
  })
})

test_that("assert_epidist.epidist_marginal_model doesn't produce an error for correct input", { # nolint: line_length_linter.
  expect_no_error(assert_epidist(prep_marginal_obs))
})

test_that("assert_epidist.epidist_marginal_model returns FALSE for incorrect input", { # nolint: line_length_linter.
  expect_error(assert_epidist(list()))
  expect_error(
    assert_epidist(suppressWarnings(prep_marginal_obs[, 1]))
  )
  expect_error({
    x <- list()
    class(x) <- "epidist_marginal_model"
    assert_epidist(x)
  })
})

test_that(
  "assert_epidist.epidist_marginal_model errors when delay_upr != delay_lwr + swindow", # nolint
  {
    bad_data <- prep_marginal_obs
    expect_warning(
      {
        bad_data$delay_upr <- bad_data$delay_lwr + bad_data$swindow + 1
      },
      "delay_upr must equal delay_lwr \\+ swindow" # nolint
    )
    expect_false(is_epidist_marginal_model(bad_data))
    expect_error(
      assert_epidist(new_epidist_marginal_model(bad_data)),
      "delay_upr must equal delay_lwr \\+ swindow" # nolint
    )
  }
)

test_that(
  "assert_epidist.epidist_marginal_model errors when relative_obs_time < delay_upr", # nolint
  {
    bad_data <- prep_marginal_obs
    expect_warning(
      {
        bad_data$relative_obs_time <- bad_data$delay_upr - 1
      },
      "relative_obs_time must be greater than or equal to delay_upr"
    )
    expect_false(is_epidist_marginal_model(bad_data))
    expect_error(
      assert_epidist(new_epidist_marginal_model(bad_data)),
      "relative_obs_time must be greater than or equal to delay_upr"
    )
  }
)


test_that("epidist_stancode.epidist_marginal_model produces valid stanvars", { # nolint: line_length_linter.
  epidist_family <- epidist_family(prep_marginal_obs)
  epidist_formula <- epidist_formula(
    prep_marginal_obs, epidist_family,
    formula = bf(mu ~ 1)
  )
  stancode <- epidist_stancode(
    prep_marginal_obs,
    family = epidist_family, formula = epidist_formula
  )
  expect_s3_class(stancode, "stanvars")
})

test_that("epidist_transform_data_model.epidist_marginal_model correctly transforms data and messages", { # nolint: line_length_linter.
  family <- epidist_family(prep_marginal_obs, family = lognormal())
  formula <- epidist_formula(
    prep_marginal_obs,
    formula = bf(mu ~ 1),
    family = family
  )
  expect_no_message(
    expect_message(
      expect_message(
        expect_message(
          epidist_transform_data_model(
            prep_marginal_obs,
            family = family,
            formula = formula
          ),
          "Reduced from 500 to 144 rows."
        ),
        "Data summarised by unique combinations of:"
      ),
      "Model variables"
    )
  )

  family <- epidist_family(prep_marginal_obs, family = lognormal())
  formula <- epidist_formula(
    prep_marginal_obs,
    formula = bf(mu ~ 1 + ptime_lwr),
    family = family
  )
  expect_message(
    expect_message(
      expect_message(
        expect_message(
          epidist_transform_data_model(
            prep_marginal_obs,
            family = family,
            formula = formula
          ),
          "Reduced from 500 to 144 rows."
        ),
        "Data summarised by unique combinations of:"
      ),
      "Model variables"
    ),
    "ptime_lwr"
  )
})

test_that("as_epidist_marginal_model defaults to a uniform primary event", {
  model <- as_epidist_marginal_model(sim_obs)
  expect_identical(attr(model, "primary"), "uniform")
  family <- epidist_family(model)
  expect_identical(family$primary, "uniform")
  expect_false("pgrowth" %in% family$dpars)

  code <- as.character(epidist(model, fn = brms::make_stancode))
  # No parameter to estimate, and the empty parameter array is passed on.
  expect_no_match(code, "b_pgrowth", fixed = TRUE)
  expect_match(code, "1, primary_params", fixed = TRUE)
})

test_that("an expgrowth primary event adds a pgrowth parameter", {
  model <- as_epidist_marginal_model(sim_obs, primary = "expgrowth")
  expect_identical(attr(model, "primary"), "expgrowth")
  family <- epidist_family(model)
  # The family records the distribution so post-processing uses the same one.
  expect_identical(family$primary, "expgrowth")
  expect_true("pgrowth" %in% family$dpars)

  code <- as.character(epidist(model, fn = brms::make_stancode))
  # The rate has to be estimated, not fixed.
  expect_match(code, "b_pgrowth", fixed = TRUE)
  # The registry id selects expgrowth within primarycensored.
  expect_match(code, "2, {pgrowth}", fixed = TRUE)
  expect_match(code, "real primary_lpdf", fixed = TRUE)
})

test_that("the marginal model growth rate takes a formula", {
  model <- as_epidist_marginal_model(sim_obs_sex, primary = "expgrowth")
  code <- as.character(epidist(
    model,
    formula = brms::bf(mu ~ 1, pgrowth ~ 1 + sex),
    fn = brms::make_stancode
  ))
  # A design matrix for pgrowth means the rate can vary by covariate.
  expect_match(code, "X_pgrowth", fixed = TRUE)
})

test_that("the primary event distribution survives the data transform", {
  model <- as_epidist_marginal_model(sim_obs, primary = "expgrowth")
  family <- epidist_family(model)
  formula <- epidist_formula(model, family, brms::bf(mu ~ 1, pgrowth ~ 1))
  transformed <- suppressMessages(
    epidist_transform_data(model, family, formula)
  )
  expect_identical(attr(transformed, "primary"), "expgrowth")
})

test_that("the marginal model rejects an unsupported primary event", {
  expect_error(as_epidist_marginal_model(sim_obs, primary = "gaussian"))
  expect_error(new_epidist_marginal_model(sim_obs, primary = "gaussian"))
})

test_that("a lognormal family given by name puts sigma on the log scale", {
  by_name <- as.character(epidist(
    prep_marginal_obs,
    family = "lognormal", fn = brms::make_stancode
  ))
  by_object <- as.character(epidist(
    prep_marginal_obs,
    family = brms::lognormal(), fn = brms::make_stancode
  ))
  expect_match(by_object, "sigma = exp(sigma)", fixed = TRUE)
  expect_match(by_name, "sigma = exp(sigma)", fixed = TRUE)
  expect_identical(by_name, by_object)
})
