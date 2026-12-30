#' Define custom prior distributions for epidist models
#'
#' This function combines model specific prior distributions from
#' [epidist_model_prior()], family specific prior distributions from
#' [epidist_family_prior()], and user provided prior distributions into a single
#' set of custom priors. Each element overwrites previous elements, such that
#' user provided prior distributions have the highest priority. If a user prior
#' distribution is provided which is not a parameter of the model, a warning
#' will be shown.
#'
#' Note that the matching of priors is imperfect as it does not use brms'
#' internal prior matching functionality. For example, it cannot distinguish
#' between a prior for all coefficients (class = "b") and a prior for a
#' specific coefficient (class = "b" and coef specified).
#'
#' Some models add parameters which `brms` does not know about, such as the
#' event windows of the latent model. Priors for these are written using the
#' `parameter ~ distribution` syntax of [brms::set_prior()] and are passed to
#' Stan unchanged. A prior written this way replaces any existing prior for the
#' same parameter and is not checked against the parameters of the model. Note
#' that the latent model requires a `uniform(0, 1)` prior on its event windows.
#'
#' @section Intercepts with `center = FALSE`:
#' By default `brms` centres the covariates of a formula, so the prior on the
#' `Intercept` class is a prior on the parameter at the mean of the covariates.
#' With `center = FALSE` or `sparse = TRUE` in [brms::bf()] or [brms::lf()],
#' the intercept is instead the coefficient named `Intercept`, which is the
#' parameter where every covariate is zero and every factor is at its
#' reference level. The default intercept priors of `epidist` then apply to
#' this coefficient.
#'
#' These defaults describe a plausible delay, so they still make sense where
#' zero is a value the covariate can take. Where zero is far from the data,
#' such as for a year, the delay at zero is an extrapolation and the default
#' also constrains the slope. Centre the covariate yourself, or set a prior
#' with `set_prior(..., class = "b", coef = "Intercept")`. A prior for all
#' coefficients (`class = "b"`) does not replace the default of the intercept.
#' Adding `decomp = "QR"` puts the prior back on the parameter at close to the
#' mean of the covariates.
#'
#' `epidist` has no intercept priors for some families, such as the Gamma and
#' Weibull. The `brms` defaults they use do not cover the `Intercept`
#' coefficient, so its prior is flat unless you set one.
#'
#' @inheritParams epidist
#'
#' @param family A description of the response distribution and link function to
#'   be used in the model created using [epidist_family()].
#'
#' @param formula A symbolic description of the model to be fitted created using
#'   [epidist_formula()].
#'
#' @param merge If `TRUE` then merge new priors with existing ones, if `FALSE`
#'   only use new priors. Defaults to `TRUE`. This may be useful if the built in
#'   approaches for merging priors are not flexible enough for a particular use
#'   case.
#' @param enforce_presence If `TRUE` then only allow user priors that match
#'   existing default priors. If `FALSE` then allow user priors that are not
#'   present in the default set. Defaults to `FALSE`.
#'
#' @param data2 A named list of the objects `brms` looks up for terms such as
#'   `gr(site, cov = A)`, as given to [brms::brm()]. Defaults to `NULL`.
#'
#' @returns A `brmsprior` object containing the combined custom prior
#'  distributions.
#'
#' @rdname epidist_prior
#' @family prior
#' @export
#' @examples
#' data <- sierra_leone_ebola_data |>
#'   as_epidist_linelist_data(
#'     pdate_lwr = "date_of_symptom_onset",
#'     sdate_lwr = "date_of_sample_tested"
#'   ) |>
#'   as_epidist_aggregate_data() |>
#'   as_epidist_marginal_model()
#' family <- epidist_family(data, family = lognormal())
#' formula <- epidist_formula(data, family = family, formula = mu ~ 1)
#' epidist_prior(data, family = family, formula = formula, prior = NULL)
epidist_prior <- function(
  data,
  family,
  formula,
  prior,
  merge = TRUE,
  enforce_presence = FALSE,
  data2 = NULL
) {
  assert_epidist(data)
  .check_model_prior(data, prior)

  if (!isTRUE(merge)) {
    return(prior)
  }

  default <- brms::default_prior(formula, data = data, data2 = data2)
  internal <- .internal_prior(data, family, formula, default, data2)
  .warn_unmatched_prior(prior, bind_rows(default, internal))

  return(.replace_prior(internal, prior, enforce_presence = enforce_presence))
}

#' Combine the model and family specific prior distributions
#'
#' Model specific priors from [epidist_model_prior()] overwrite family specific
#' priors from [epidist_family_prior()]. The result is then restricted to the
#' parameters `brms` recognises, so that priors for parameters which are not in
#' the model are dropped.
#'
#' @inheritParams epidist_prior
#'
#' @param default The default prior distributions from
#'   [brms::default_prior()].
#'
#' @returns A `brmsprior` object, or `NULL` when there are no internal priors.
#'
#' @keywords internal
.internal_prior <- function(data, family, formula, default, data2 = NULL) {
  model <- epidist_model_prior(
    data, formula,
    default = default, data2 = data2
  )
  if (!is.null(model)) {
    model$source <- "model"
  }
  family <- epidist_family_prior(family, formula)
  if (!is.null(family)) {
    family$source <- "family"
  }
  custom <- .replace_prior(family, model, enforce_presence = FALSE)
  custom <- .match_intercept_prior(custom, default)
  return(.replace_prior(default, custom))
}

#' Match intercept priors to the way the formula writes the intercept
#'
#' `brms` has no parameter of class `Intercept` for a formula with
#' `center = FALSE`. Its intercept is the coefficient named `Intercept`, which
#' has a flat prior by default. This moves the intercept priors of `epidist` to
#' that coefficient, unless it already has one.
#'
#' @inheritParams .internal_prior
#'
#' @param prior A `brmsprior` object, or `NULL`.
#'
#' @returns `prior`, with the class and coefficient of its intercept priors as
#'   they are in `default`.
#'
#' @keywords internal
.match_intercept_prior <- function(prior, default) {
  if (is.null(prior)) {
    return(prior)
  }
  coefs <- default[default$class == "b" & default$coef == "Intercept", ]
  coefs <- dplyr::anti_join(coefs, prior, by = .prior_match_cols())
  parameter <- function(x) paste(x$resp, x$dpar, x$nlpar, sep = "\r")
  uncentred <- prior$class == "Intercept" &
    parameter(prior) %in% parameter(coefs)
  prior$class[uncentred] <- "b"
  prior$coef[uncentred] <- "Intercept"
  return(prior)
}

#' Warn about user priors which are not parameters of the model
#'
#' Manually specified priors are passed to Stan unchanged and so are not
#' checked here.
#'
#' @inheritParams epidist_prior
#'
#' @param known One or more prior distributions in the class `brmsprior`
#'   covering the parameters of the model.
#'
#' @returns `NULL`, invisibly, called for the warning it may raise.
#'
#' @keywords internal
.warn_unmatched_prior <- function(prior, known) {
  if (is.null(prior) || is.null(known)) {
    return(invisible(NULL))
  }
  standard <- prior[!.is_manual_prior(prior), ]
  if (nrow(standard) == 0) {
    return(invisible(NULL))
  }
  unmatched <- dplyr::anti_join(standard, known, by = .prior_match_cols())
  if (nrow(unmatched) > 0) {
    msg <- c(
      "!" = "One or more priors have no match in existing parameters:",
      stats::setNames(.describe_prior(unmatched), rep("*", nrow(unmatched))),
      "i" = "To remove this warning consider changing prior specification." # nolint
    )
    cli_warn(message = msg)
  }
  return(invisible(NULL))
}

#' Describe prior distributions for use in messages
#'
#' Gives each prior as its distribution followed by the parameter it applies
#' to, dropping the matching columns which are empty. Braces are escaped so
#' that the result can be passed to `cli`.
#'
#' @inheritParams epidist_prior
#'
#' @returns A character vector with one entry per prior.
#'
#' @keywords internal
.describe_prior <- function(prior) {
  cols <- .prior_match_cols()
  described <- vapply(
    seq_len(nrow(prior)),
    function(i) {
      values <- unlist(prior[i, cols])
      values <- values[!is.na(values) & nzchar(values)]
      if (length(values) == 0) {
        return(prior$prior[i])
      }
      parameter <- paste0(names(values), " = ", values, collapse = ", ")
      return(paste0(prior$prior[i], " (", parameter, ")"))
    },
    character(1)
  )
  described <- gsub("{", "{{", described, fixed = TRUE)
  return(gsub("}", "}}", described, fixed = TRUE))
}

#' Model specific checks of user supplied prior distributions
#'
#' Dispatches on the class of `data` so that a model can reject or warn about
#' prior distributions it does not support. By default no checks are made.
#'
#' @inheritParams epidist_prior
#'
#' @returns `NULL`, invisibly, called for the messages it may raise.
#'
#' @keywords internal
.check_model_prior <- function(data, prior) {
  UseMethod(".check_model_prior")
}

#' @keywords internal
.check_model_prior.default <- function(data, prior) {
  return(invisible(NULL))
}

#' Model specific prior distributions
#'
#' This function contains `brms` prior distributions which are specific to
#' particular `epidist` models e.g. the `latent_lognormal` model.
#'
#' @inheritParams epidist
#' @rdname epidist_model_prior
#' @family prior
#' @returns A `brmsprior` object, or `NULL` when the model adds no priors.
#'
#' @export
epidist_model_prior <- function(data, ...) {
  UseMethod("epidist_model_prior")
}

#' Default model specific prior distributions
#'
#' By default, we do not return any model specific prior distributions.
#'
#' @inheritParams epidist
#' @family prior
#' @returns A `brmsprior` object, or `NULL` when the model adds no priors.
#'
#' @export
epidist_model_prior.default <- function(data, formula, ...) {
  return(NULL)
}

#' Model specific prior distributions for the marginal model
#'
#' With `primary = "expgrowth"` the coefficients and intercept of the growth
#' rate `pgrowth` get a `normal(0, 0.25)` prior per day. The `brms` default is
#' flat, and delays say little about the rate, so a fit could otherwise reach
#' rates no epidemic has. A rate estimated from case counts makes a better
#' prior where there is one. No other priors are added.
#'
#' @inheritParams epidist
#' @method epidist_model_prior epidist_marginal_model
#' @family prior
#' @family marginal_model
#' @returns A `brmsprior` object, or `NULL` when the model adds no priors.
#'
#' @export
epidist_model_prior.epidist_marginal_model <- function(data, formula, ...) {
  return(.growth_prior(formula))
}

#' Prior distributions for an estimated growth rate
#'
#' @param formula A `brmsformula` object whose `family$dpars` say whether
#'  the model estimates `pgrowth`.
#'
#' @returns A `brmsprior` object, or `NULL` where the model has no `pgrowth`
#'  parameter.
#'
#' @keywords internal
.growth_prior <- function(formula) {
  if (!"pgrowth" %in% formula$family$dpars) {
    return(NULL)
  }
  return(
    set_prior("normal(0, 0.25)", class = "b", dpar = "pgrowth") +
      set_prior("normal(0, 0.25)", class = "Intercept", dpar = "pgrowth")
  )
}

#' Model specific prior distributions for the meta model
#'
#' The response column of a meta model is a placeholder on every summary row,
#' and `brms` centres its default prior for the intercept of `mu` on the
#' response. For a model fitted to summaries alone that default is centred on
#' a delay of zero. This method puts a `normal(1, 1)` prior on the intercept
#' instead, the scale of the lognormal family prior in
#' [epidist_family_prior()], so that a Gamma or Weibull meta fit gets a prior
#' on the same scale as a lognormal one. On the log scale it is a median
#' delay of about 3 days with a 95% range of roughly 0.4 to 20 days.
#'
#' The centre is fixed rather than taken from the reported values, because a
#' prior chosen from the data is not a prior. It would put the posterior of a
#' small review where the data already sit and understate how much the
#' studies disagree. The prior is added where `mu` is on the log scale, which
#' is the lognormal family, whose `mu` is the log of the median under an
#' identity link, and any family with a log link. Nothing is added for other
#' links or for a model with individual level rows only, so the family or
#' `brms` default applies as it does for the marginal model.
#'
#' The between study spread of any group level term, such as `(1 | study)`,
#' gets a half normal prior with a standard deviation of 0.25 on the scale of
#' the linear predictor, so that a small review cannot fit that spread from
#' almost nothing under the wide `brms` default. It is dropped where the
#' formula has no group level term. The prior on the intercept of the other
#' distributional parameters is left to the family or to `brms`.
#'
#' Where the model estimates a growth rate as the `pgrowth`
#' distributional parameter, see [as_epidist_meta_model()], the coefficients
#' and intercept of `pgrowth` get a `normal(0, 0.25)` prior, which is weakly
#' informative for a delay measured in days, because the `brms` default is
#' flat and the data carry little information about the rate. A study
#' that reported its rate with a `growth_rate_sd` gets a normal prior with
#' that centre and spread on its own coefficient, which exists under the
#' default `pgrowth ~ 0 + study` formula, or on the intercept of `pgrowth`
#' where it is the only study. Under another `pgrowth` formula the reported
#' rates have no coefficient to act on and are dropped with a warning, so
#' set their priors yourself.
#'
#' @inheritParams epidist
#' @param default The default prior distributions from
#'  [brms::default_prior()], which [epidist_prior()] passes so that they are
#'  not built twice. Built here where missing.
#' @param data2 The `data2` given to [epidist_prior()], used to build
#'  `default` where it is missing.
#' @method epidist_model_prior epidist_meta_model
#' @family prior
#' @family meta_model
#' @returns A `brmsprior` object, or `NULL` when the model adds no priors.
#'
#' @export
epidist_model_prior.epidist_meta_model <- function(
  data,
  formula,
  default = NULL,
  data2 = NULL,
  ...
) {
  growth <- .meta_growth_prior(data, formula, default, data2)
  link <- formula$family$link
  if (all(data$obs_type == 1L) || is.null(link)) {
    return(growth)
  }
  lognormal <- identical(epidist_delay_family(formula$family)$name, "lognormal")
  if (link != "log" && !(lognormal && link == "identity")) {
    return(growth)
  }
  # Between study spread on the scale of the linear predictor, for every
  # distributional parameter. A study random effect on the log of a delay
  # mean rarely spreads by more than a quarter, and the brms default of a
  # half Student t with scale 2.5 lets a small review fit that spread from
  # almost nothing. Dropped where the formula has no group level terms.
  dpars <- setdiff(formula$family$dpars, "mu")
  spread <- c(
    list(set_prior("normal(0, 0.25)", class = "sd")),
    lapply(dpars, function(dpar) {
      return(set_prior("normal(0, 0.25)", class = "sd", dpar = dpar))
    })
  )
  return(do.call(c, c(
    list(set_prior("normal(1, 1)", class = "Intercept")),
    spread,
    list(growth)
  )))
}

#' Prior distributions for the growth rate of a meta model
#'
#' See [epidist_model_prior.epidist_meta_model()].
#'
#' @param data An `epidist_meta_model` object, optionally holding a `study`
#'  and a `growth_rate_sd` column.
#'
#' @param formula A `brmsformula` object whose `family$dpars` say whether
#'  the model estimates `pgrowth`.
#'
#' @param default The result of `brms::default_prior()` on `data` and
#'  `formula`, or `NULL` to compute it here.
#'
#' @param data2 The `data2` to compute `default` with, or `NULL`.
#'
#' @returns A `brmsprior` object, or `NULL` where the model has no `pgrowth`
#'  parameter.
#'
#' @keywords internal
.meta_growth_prior <- function(
  data,
  formula,
  default = NULL,
  data2 = NULL
) {
  prior <- .growth_prior(formula)
  if (is.null(prior) || !all(hasName(data, c("study", "growth_rate_sd")))) {
    return(prior)
  }
  plain <- tibble::as_tibble(unclass(data))
  reported <- plain[
    plain$obs_type != 1L & plain$growth_known == 0L &
      !is.na(plain$growth_rate_sd) & plain$growth_rate_sd > 0,
    c("study", "growth_rate", "growth_rate_sd"),
    drop = FALSE
  ]
  reported <- unique(reported)
  if (nrow(reported) == 0) {
    return(prior)
  }
  if (is.null(default)) {
    default <- brms::default_prior(formula, data = data, data2 = data2)
  }
  growth <- default[default$dpar == "pgrowth", , drop = FALSE]
  coefs <- growth$coef[growth$class == "b" & nzchar(growth$coef)]
  # `0 + study` orders its `b` coefficients by the levels of the study
  # factor, whatever punctuation `brms` mangles into each coefficient name,
  # so pair them up by position rather than re-deriving the mangling.
  study_levels <- levels(factor(plain$study))
  coef_lookup <- character(0)
  if (length(coefs) == length(study_levels)) {
    coef_lookup <- stats::setNames(coefs, study_levels)
  }
  coef_name <- unname(coef_lookup[as.character(reported$study)])
  matched <- !is.na(coef_name)
  # The only study of a model has the intercept to itself.
  if (
    nrow(reported) == 1 && length(unique(plain$study)) == 1 &&
      !any(matched) && "Intercept" %in% growth$class
  ) {
    return(.replace_prior(prior, set_prior(
      sprintf(
        "normal(%s, %s)", reported$growth_rate[1], reported$growth_rate_sd[1]
      ),
      class = "Intercept", dpar = "pgrowth"
    ), enforce_presence = FALSE))
  }
  if (!all(matched)) {
    cli::cli_warn(c(
      paste0(
        "The reported growth rate of {.val {reported$study[!matched]}} is ",
        "not used, because the {.var pgrowth} formula has no coefficient ",
        "for that study."
      ),
      i = paste0(
        "Give the prior yourself, or leave the {.var pgrowth} formula to ",
        "{.fn as_epidist_meta_model}."
      )
    ))
  }
  for (i in which(matched)) {
    prior <- prior + set_prior(
      sprintf(
        "normal(%s, %s)", reported$growth_rate[i], reported$growth_rate_sd[i]
      ),
      class = "b", coef = coef_name[i], dpar = "pgrowth"
    )
  }
  return(prior)
}

#' Family specific prior distributions
#'
#' This function contains `brms` prior distributions which are specific to
#' particular likelihood families e.g. [brms::lognormal()].
#'
#' @inheritParams epidist
#' @rdname epidist_family_prior
#' @family prior
#' @returns A `brmsprior` object, or `NULL` when the model adds no priors.
#'
#' @export
epidist_family_prior <- function(family, ...) {
  UseMethod("epidist_family_prior")
}

#' Default family specific prior distributions
#'
#' By default, we do not return any family specific prior distributions.
#'
#' @inheritParams epidist
#' @family prior
#' @returns A `brmsprior` object, or `NULL` when the model adds no priors.
#'
#' @export
epidist_family_prior.default <- function(family, formula, ...) {
  return(NULL)
}

#' Family specific prior distributions for the lognormal family
#'
#' We suggest priors to overwrite the `brms` defaults for the lognormal family.
#'
#' @inheritParams epidist
#' @method epidist_family_prior lognormal
#' @family prior
#' @returns A `brmsprior` object, or `NULL` when the model adds no priors.
#'
#' @export
epidist_family_prior.lognormal <- function(family, formula, ...) {
  prior <- prior("normal(1, 1)", class = "Intercept")
  sigma_prior <- prior("normal(-0.7, 0.4)", class = "Intercept", dpar = "sigma")
  prior <- prior + sigma_prior
  return(prior)
}
