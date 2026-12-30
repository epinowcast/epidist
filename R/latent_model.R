#' Convert an object to an `epidist_latent_model` object
#'
#' Creates an `epidist_latent_model` object from various input formats.
#' This enables fitting latent variable models for epidemiological delays using
#' [epidist()], as described in Park et al. (2024) and Charniga et al. (2024)
#' The latent model approach accounts for double interval censoring and right
#' truncation in delay data.
#'
#' @param data An object to be converted to  the class `epidist_latent_model`
#'
#' @param ... Additional arguments passed to methods.
#' @references
#'   - Park et al. (2024) \doi{10.1101/2024.01.12.24301247}
#'   - Charniga et al. (2024) \doi{10.1371/journal.pcbi.1012520}
#' @family latent_model
#' @returns An object of class `epidist_latent_model`.
#'
#' @export
as_epidist_latent_model <- function(data, ...) {
  UseMethod("as_epidist_latent_model")
}


#' The latent model method for `epidist_linelist_data` objects
#'
#' This method takes an `epidist_linelist_data` object and converts it to a
#'  format suitable for fitting latent variable models. It calculates key
#'  variables needed for the latent variable method described in Park et al.
#'  (2024) and Charniga et al. (2024). This approach adjusts for double
#'  interval censoring and right truncation in the data.
#'
#' @param data An `epidist_linelist_data` object containing individual-level
#'   observations with primary and secondary event times. See
#'   [as_epidist_linelist_data()] for details on creating this object.
#'
#' @param primary The distribution of the primary event within its
#'  censoring window. `"uniform"`, the default, assumes it is equally
#'  likely at any point. `"expgrowth"` tilts it, with the growth rate
#'  estimated as the `pgrowth` distributional parameter. Its default prior is
#'  `normal(0, 0.25)` per day. Give your own where the rate is known from case
#'  counts.
#'
#' @param ... Not used in this method.
#'
#' @method as_epidist_latent_model epidist_linelist_data
#' @family latent_model
#' @autoglobal
#' @returns An object of class `epidist_latent_model`.
#'
#' @export
#' @references
#'   - Park et al. (2024) \doi{10.1101/2024.01.12.24301247}
#'   - Charniga et al. (2024) \doi{10.1371/journal.pcbi.1012520}
#' @examples
#' sierra_leone_ebola_data |>
#'   as_epidist_linelist_data(
#'     pdate_lwr = "date_of_symptom_onset",
#'     sdate_lwr = "date_of_sample_tested"
#'   ) |>
#'   as_epidist_latent_model()
as_epidist_latent_model.epidist_linelist_data <- function(
  data,
  primary = .primary_choices(),
  ...
) {
  .assert_ungrouped(data)
  assert_epidist.epidist_linelist_data(data)
  primary <- match.arg(primary)

  data <- data |>
    mutate(
      # Time since primary event to observation
      relative_obs_time = .data$obs_time - .data$ptime_lwr,
      # Primary event window accounting for overlap with secondary event
      pwindow = ifelse(
        .data$stime_lwr < .data$ptime_upr,
        .data$stime_upr - .data$ptime_lwr,
        .data$ptime_upr - .data$ptime_lwr
      ),
      # Indicator for overlapping primary and secondary windows
      woverlap = as.numeric(.data$stime_lwr < .data$ptime_upr),
      # Secondary event window size
      swindow = .data$stime_upr - .data$stime_lwr,
      # Delay between primary and secondary events
      delay = .data$stime_lwr - .data$ptime_lwr,
      .row_id = dplyr::row_number()
    )
  data <- new_epidist_latent_model(data, primary = primary)
  assert_epidist(data)
  return(data)
}

#' The latent model method for `epidist_aggregate_data` objects
#'
#' This method converts aggregate data to a latent model format by first
#' converting it to linelist format using
#' [as_epidist_linelist_data.epidist_aggregate_data()] and then passing it to
#' [as_epidist_latent_model.epidist_linelist_data()]. This ensures that the
#' counts in the aggregate data are properly expanded into individual
#' observations before fitting the latent model.
#'
#' @param data An `epidist_aggregate_data` object
#'
#' @param primary The distribution of the primary event within its censoring
#'  window. `"uniform"`, the default, assumes it is equally likely at any
#'  point. `"expgrowth"` tilts it, with the growth rate estimated as the
#'  `pgrowth` distributional parameter. Its default prior is
#'  `normal(0, 0.25)` per day. Give your own where the rate is known from case
#'  counts.
#'
#' @param ... Not used in this method.
#' @method as_epidist_latent_model epidist_aggregate_data
#' @family latent_model
#' @autoglobal
#' @returns An object of class `epidist_latent_model`.
#'
#' @export
#' @examples
#' sierra_leone_ebola_data |>
#'   dplyr::count(date_of_symptom_onset, date_of_sample_tested) |>
#'   as_epidist_aggregate_data(
#'     pdate_lwr = "date_of_symptom_onset",
#'     sdate_lwr = "date_of_sample_tested",
#'     n = "n"
#'   ) |>
#'   as_epidist_latent_model()
as_epidist_latent_model.epidist_aggregate_data <- function(
  data,
  primary = .primary_choices(),
  ...
) {
  primary <- match.arg(primary)
  linelist_data <- as_epidist_linelist_data.epidist_aggregate_data(data)
  return(as_epidist_latent_model(linelist_data, primary = primary))
}

#' Class constructor for `epidist_latent_model` objects
#'
#' @param data An object to be set with the class `epidist_latent_model`
#'
#' @param primary The distribution of the primary event within its censoring
#'  window. `"uniform"`, the default, assumes it is equally likely at any
#'  point. `"expgrowth"` tilts it, with the growth rate estimated as the
#'  `pgrowth` distributional parameter. Its default prior is
#'  `normal(0, 0.25)` per day. Give your own where the rate is known from case
#'  counts.
#'
#'
#' @param ... Additional arguments passed to methods.
#'
#' @returns An object of class `epidist_latent_model`
#'
#' @family latent_model
#' @export
new_epidist_latent_model <- function(
  data,
  primary = .primary_choices(),
  ...
) {
  attr(data, "primary") <- match.arg(primary)
  return(.new_epidist_data(data, "epidist_latent_model"))
}

#' Check if data has the `epidist_latent_model` class
#'
#' @param data An object
#'
#' @family latent_model
#' @returns A logical, `TRUE` if `data` inherits from `epidist_latent_model` and
#'  `FALSE` otherwise.
#'
#' @export
is_epidist_latent_model <- function(data) {
  return(inherits(data, "epidist_latent_model"))
}

#' @method assert_epidist epidist_latent_model
#' @family latent_model
#' @importFrom checkmate assert_names assert_numeric assert_integerish
#' @returns `NULL`, invisibly. Called for the side effect of validating `data`.
#'
#' @export
assert_epidist.epidist_latent_model <- function(data, ...) {
  assert_names(names(data), must.include = .latent_required_cols())
  assert_numeric(data$relative_obs_time, lower = 0)
  assert_numeric(data$pwindow, lower = 0)
  assert_numeric(data$woverlap, lower = 0)
  assert_numeric(data$swindow, lower = 0)
  assert_numeric(data$delay, lower = 0)
  assert_integerish(data$.row_id, lower = 1)
  return(invisible(NULL))
}

#' Create the model-specific component of an `epidist` custom family
#'
#' @inheritParams epidist_family_model
#'
#' @param ... Additional arguments passed to method.
#'
#' @method epidist_family_model epidist_latent_model
#'
#' @family latent_model
#' @returns A `brms` custom family object.
#'
#' @export
epidist_family_model.epidist_latent_model <- function(
  data,
  family,
  ...
) {
  family <- .add_primary_dpars(family, data)
  # Really the name and vars are the "model-specific" parts here
  custom_family <- brms::custom_family(
    paste0("latent_", .family_name(family)),
    dpars = family$dpars,
    links = c(family$link, family$other_links),
    lb = c(
      as.numeric(family$ybounds[1]),
      as.numeric(lapply(family$other_bounds, "[[", "lb"))
    ),
    ub = c(
      as.numeric(family$ybounds[2]),
      as.numeric(lapply(family$other_bounds, "[[", "ub"))
    ),
    type = family$type,
    vars = c(
      "vreal1",
      "vreal2",
      "vreal3",
      "pwindow_raw",
      "swindow_raw",
      "woverlap",
      "wN"
    ),
    loop = FALSE,
    log_lik = epidist_gen_log_lik(family),
    posterior_predict = epidist_gen_posterior_predict(family),
    posterior_epred = epidist_gen_posterior_epred(family)
  )
  custom_family$reparm <- family$reparm
  custom_family$primary <- family$primary
  return(custom_family)
}

#' Define the model-specific component of an `epidist` custom formula for the
#' latent model
#'
#' @inheritParams epidist_formula_model
#'
#' @param ... Additional arguments passed to method.
#'
#' @method epidist_formula_model epidist_latent_model
#'
#' @family latent_model
#' @returns A `brmsformula` object.
#'
#' @export
epidist_formula_model.epidist_latent_model <- function(
  data,
  formula,
  ...
) {
  response <- quote(delay | vreal(relative_obs_time, pwindow, swindow))
  return(.set_response(formula, response))
}

#' Model specific prior distributions for latent models
#'
#' Defines prior distributions for the latent model parameters `pwindow_raw` and
#' `swindow_raw` which control the width of the observation windows. With
#' `primary = "expgrowth"` the growth rate `pgrowth` gets the same prior as in
#' the marginal model, see [epidist_model_prior.epidist_marginal_model()].
#'
#' @inheritParams epidist
#'
#' @importFrom brms set_prior
#'
#' @family latent_model
#' @returns A `brmsprior` object, or `NULL` when the model adds no priors.
#'
#' @export
epidist_model_prior.epidist_latent_model <- function(data, formula, ...) {
  priors <- prior(
    "pwindow_raw ~ uniform(0, 1);",
    dpar = "pwindow_raw",
    check = FALSE
  ) +
    prior(
      "swindow_raw ~ uniform(0, 1);",
      dpar = "swindow_raw",
      check = FALSE
    )
  return(c(priors, .growth_prior(formula)))
}

# nolint start: object_length_linter.
#' Check user supplied prior distributions for latent models
#'
#' The latent model reparameterises the event windows so that `pwindow_raw` and
#' `swindow_raw` are on the unit interval. A non uniform prior on
#' `swindow_raw` is not supported and a non uniform prior on `pwindow_raw` is
#' only partially supported.
#'
#' @inheritParams epidist_prior
#'
#' @method .check_model_prior epidist_latent_model
#' @exportS3Method
#'
#' @returns `NULL`, invisibly, called for the messages it may raise.
#'
#' @keywords internal
.check_model_prior.epidist_latent_model <- function(data, prior) {
  if (is.null(prior)) {
    return(invisible(NULL))
  }
  if (.has_non_uniform_window_prior(prior, "swindow_raw")) {
    cli::cli_abort(
      "Priors for the secondary event window (swindow_raw) must be uniform(0, 1).", # nolint
      call = NULL
    )
  }
  if (.has_non_uniform_window_prior(prior, "pwindow_raw")) {
    cli::cli_warn(
      "Non-uniform priors for the primary event window (pwindow_raw) are not fully supported and may lead to misleading posterior predictions and log-likelihoods.", # nolint
      call = NULL
    )
  }
  return(invisible(NULL))
}
# nolint end

#' Check for a non uniform prior on a latent model event window
#'
#' @inheritParams epidist_prior
#'
#' @param parameter The name of the event window parameter to check.
#'
#' @returns A logical, `TRUE` if a non uniform prior has been supplied.
#'
#' @keywords internal
.has_non_uniform_window_prior <- function(prior, parameter) {
  rows <- prior$dpar == parameter |
    grepl(parameter, prior$prior, fixed = TRUE)
  supplied <- gsub("\\s+", "", prior$prior[which(rows)])
  return(!all(grepl("uniform(0,1)", supplied, fixed = TRUE)))
}

#' @method epidist_stancode epidist_latent_model
#'
#' @importFrom brms stanvar
#'
#' @family latent_model
#' @autoglobal
#' @returns A list of `stanvars` objects, or `NULL` when none are needed.
#'
#' @export
epidist_stancode.epidist_latent_model <- function(
  data,
  family = epidist_family(data),
  formula = epidist_formula(data),
  ...
) {
  stanvars_version <- .version_stanvar()

  stanvars_functions <- stanvar(
    block = "functions",
    scode = .stan_chunk(file.path("latent_model", "functions.stan"))
  )

  family_name <- gsub("latent_", "", family$name, fixed = TRUE)

  stanvars_functions[[1]]$scode <- gsub(
    "family",
    family_name,
    stanvars_functions[[1]]$scode,
    fixed = TRUE
  )

  # Inject vector or real depending if there is a model for each dpar
  vector_real <- purrr::map_vec(family$dpars, function(dpar) {
    return(ifelse(dpar %in% c("mu", names(formula$pforms)), "vector", "real"))
  })

  stanvars_functions[[1]]$scode <- gsub(
    "dpars_A",
    toString(paste0(vector_real, " ", family$dpars)),
    stanvars_functions[[1]]$scode,
    fixed = TRUE
  )

  stanvars_functions[[1]]$scode <- gsub(
    "dpars_B",
    family$param,
    stanvars_functions[[1]]$scode,
    fixed = TRUE
  )

  # A uniform primary event contributes a constant, which Stan can drop.
  spec <- .primary_spec(.primary_dist(data))
  primary_term <- if (length(spec$dpars) == 0) {
    "0"
  } else {
    paste0(
      "dot_primary_raw_lpdf(pwindow_raw | ",
      .primary_stancode_args(spec), ", pbound)"
    )
  }

  stanvars_functions[[1]]$scode <- gsub(
    "primary_lpdf_term",
    primary_term,
    stanvars_functions[[1]]$scode,
    fixed = TRUE
  )

  stanvars_data <- stanvar(
    block = "data",
    scode = "int wN;",
    x = sum(data$woverlap > 0, na.rm = TRUE),
    name = "wN"
  ) +
    stanvar(
      block = "data",
      scode = "array[wN] int woverlap;",
      x = filter(data, woverlap > 0)$.row_id,
      name = "woverlap"
    )

  stanvars_parameters <- stanvar(
    block = "parameters",
    scode = "vector<lower=0,upper=1>[N] pwindow_raw;"
  ) +
    stanvar(
      block = "parameters",
      scode = "vector<lower=0,upper=1>[N] swindow_raw;"
    )

  stanvars_all <- stanvars_version +
    stanvars_functions +
    stanvars_data +
    stanvars_parameters

  family_stanvars <- .family_stanvars(family)
  if (!is.null(family_stanvars)) {
    stanvars_all <- stanvars_all + family_stanvars
  }

  if (length(spec$dpars) > 0) {
    stanvars_all <- stanvars_all +
      stanvar(
        block = "functions",
        scode = paste0(
          primarycensored::pcd_load_stan_functions(
            "primary_lpdf",
            dependencies = TRUE,
            cpp = FALSE
          ),
          "\n",
          .stan_chunk(file.path("latent_model", "primary.stan"))
        )
      )
  }

  return(stanvars_all)
}

#' Build `newdata` for the latent model
#'
#' The latent model uses the response, the observation time relative to the
#' primary event, and the primary and secondary censoring windows. This method
#' adds all of them. The response is set to `NA` because it is the quantity
#' being predicted. The rest are set here.
#'
#' The defaults give the delay distribution with no censoring and no
#' truncation, which is a continuous probability density function. For a
#' discrete probability mass function with daily censoring set `pwindow` and
#' `swindow` to 1. For the delay distribution as it would be seen at a given
#' time set `relative_obs_time` to that time relative to the primary event.
#'
#' @inheritParams epidist_newdata
#'
#' @param pwindow Width of the primary event censoring window. Defaults to 0,
#'  which is no censoring.
#'
#' @param swindow Width of the secondary event censoring window. Defaults to 0,
#'  which is no censoring.
#'
#' @param relative_obs_time Observation time relative to the primary event.
#'  Defaults to `Inf`, which is no right truncation. `brms` warns about
#'  infinite values in the data when this is `Inf`. That warning is safe here,
#'  because prediction is done in R and never passes the value to Stan.
#'
#' @method epidist_newdata epidist_latent_model
#' @family latent_model
#' @family newdata
#' @returns A [tibble::tibble()] of `newdata` ready to predict from.
#'
#' @export
#' @examples
#' prep_obs <- sierra_leone_ebola_data |>
#'   as_epidist_linelist_data(
#'     pdate_lwr = "date_of_symptom_onset",
#'     sdate_lwr = "date_of_sample_tested"
#'   ) |>
#'   as_epidist_latent_model()
#'
#' # A row for each sex, with no censoring and no truncation
#' epidist_newdata(prep_obs, sex)
#'
#' # The same, with daily censoring
#' epidist_newdata(prep_obs, sex, pwindow = 1, swindow = 1)
epidist_newdata.epidist_latent_model <- function(
  data,
  ...,
  pwindow = 0,
  swindow = 0,
  relative_obs_time = Inf
) {
  assert_numeric(pwindow, lower = 0, any.missing = FALSE)
  assert_numeric(swindow, lower = 0, any.missing = FALSE)
  assert_numeric(relative_obs_time, lower = 0, any.missing = FALSE)
  newdata <- .build_newdata(
    data,
    ...,
    .cols = list(
      delay = NA_real_,
      relative_obs_time = relative_obs_time,
      pwindow = pwindow,
      swindow = swindow
    ),
    .supplied = intersect(names(match.call()), names(formals()))
  )
  return(newdata)
}

.latent_required_cols <- function() {
  return(c(
    .linelist_required_cols(),
    "relative_obs_time",
    "pwindow",
    "woverlap",
    "swindow",
    "delay",
    ".row_id"
  ))
}
