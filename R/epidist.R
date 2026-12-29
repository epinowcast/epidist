#' Fit epidemiological delay distributions using a `brms` interface
#'
#' @details
#' Some `brms` terms look up an object in `data2`, such as the matrix `A` of
#' `(1 | gr(site, cov = A))`. Give it in `...`, as `data2 = list(A = A)`.
#'
#' @param data An object with class corresponding to an implemented model.
#'
#' @param formula An object of class [stats::formula] or [brms::brmsformula]
#'  (or one that can be coerced to those classes). A symbolic description of
#'  the model to be fitted. A formula must be provided for the distributional
#'  parameter `mu`, and may optionally be provided for other distributional
#'  parameters. Options given to [brms::bf()], such as `center`, are used. See
#'  [epidist_prior()] for how `center = FALSE` changes the default priors.
#'
#' @param family A description of the response distribution and link function to
#'  be used in the model. Every family function has a link argument allowing
#'  users to specify the link function to be applied on the response variable.
#'  If not specified, default links are used. For details of all supported
#'  families see [brms::brmsfamily()]. Commonly used, such as
#'  [brms::lognormal()], are also
#'  reexported as part of `epidist`.
#'
#' @param prior One or more `brmsprior` objects created by [brms::set_prior()]
#'  or related functions. These priors are passed to [epidist_prior()] in the
#'  `prior` argument. Some models have default priors that are automatically
#'  added (see [epidist_model_prior()]). These can be merged with user-provided
#'  priors using the `merge_priors` argument.
#'
#' @param merge_priors If `TRUE` then merge user priors with default priors, if
#'  `FALSE` only use user priors. Defaults to `TRUE`. This may be useful if
#'  the built in approaches for merging priors are not flexible enough for a
#'  particular use case.
#'
#' @param fn The internal function to be called. By default this is
#' [brms::brm()] which performs inference for the specified model. Other options
#' are [brms::make_stancode()] which returns the Stan code for the specified
#' model, or [brms::make_standata()] which returns the data passed to Stan.
#' These two later options may be useful for model debugging and extensions.
#'
#' @param ... Additional arguments passed to `fn` method.
#'
#' @family fit
#' @returns A fitted model of class `epidist_fit`.
#'
#' @export
#' @examples
#' \dontrun{
#' fit <- sierra_leone_ebola_data |>
#'   as_epidist_linelist_data(
#'     pdate_lwr = "date_of_symptom_onset",
#'     sdate_lwr = "date_of_sample_tested"
#'   ) |>
#'   as_epidist_aggregate_data() |>
#'   as_epidist_marginal_model() |>
#'   epidist(chains = 2, cores = 2, refresh = ifelse(interactive(), 250, 0))
#'
#' summary(fit)
#' }
epidist <- function(
  data,
  formula = mu ~ 1,
  family = lognormal(),
  prior = NULL,
  merge_priors = TRUE,
  fn = brms::brm,
  ...
) {
  assert_epidist(data)
  compile_env <- .capture_compile_env()
  on.exit(.restore_compile_env(compile_env), add = TRUE)
  # `brms` looks up what some terms need in `data2`, such as the matrix of
  # `gr(site, cov = A)`, so each step that calls it needs `data2` too.
  data2 <- list(...)$data2
  epidist_family <- epidist_family(data, family)
  epidist_formula <- epidist_formula(
    data = data,
    family = epidist_family,
    formula = formula
  )
  transformed_data <- epidist_transform_data(
    data,
    epidist_family,
    epidist_formula
  )
  epidist_prior <- epidist_prior(
    data = transformed_data,
    family = epidist_family,
    formula = epidist_formula,
    prior,
    merge = merge_priors,
    data2 = data2
  )
  epidist_stancode <- epidist_stancode(
    data = transformed_data,
    family = epidist_family,
    formula = epidist_formula,
    prior = epidist_prior,
    data2 = data2
  )
  dots <- epidist_fit_args(
    transformed_data, list(...),
    family = epidist_family, formula = epidist_formula
  )
  backend <- dots$backend
  if (is.null(backend)) {
    backend <- getOption("brms.backend", "rstan")
  }
  dots$stan_model_args <- .set_compile_args(
    vapply(epidist_stancode, function(x) x$scode, character(1)),
    backend = backend,
    stan_model_args = dots$stan_model_args
  )
  # The data are passed by name, as `brms` prints the expression it is given
  # for them in `summary()`.
  fit <- do.call(fn, c(
    list(
      formula = epidist_formula,
      family = epidist_family,
      prior = epidist_prior,
      stanvars = epidist_stancode,
      data = quote(transformed_data)
    ),
    dots
  ))
  # First, so that methods for `epidist_fit` come before those for `brmsfit`.
  class(fit) <- c("epidist_fit", class(fit))
  # `brms` keeps the data as a plain data frame, so `update()` needs the
  # model's class to dispatch `epidist_fit_args()`.
  attr(fit, "epidist_model_class") <- class(transformed_data)
  return(fit)
}

#' Update a fitted `epidist` model
#'
#' @description
#' Calls [brms::update.brmsfit()] with what the `primarycensored` C++ header
#' needs to compile, as [epidist()] does, so a recompiled model keeps it on
#' both backends.
#'
#' `brms` keeps the `stan_model_args` of a fit when it recompiles, but the
#' `rstan` backend takes the header through the `PKG_CXXFLAGS` environment
#' variable, which is set here while the model compiles.
#' It adjusts the arguments through [epidist_fit_args()], as [epidist()]
#' does, so a refit gets the same model defaults.
#'
#' A `prior` replaces the priors of the fit for the same parameters. The other
#' priors of the fit are kept, both those the user gave and the defaults
#' [epidist_prior()] added.
#'
#' @param object A fitted model of class `epidist_fit`.
#'
#' @param ... Additional arguments passed to [brms::update.brmsfit()].
#'
#' @family fit
#' @returns A fitted model of class `epidist_fit`.
#'
#' @importFrom stats update
#' @export
update.epidist_fit <- function(object, ...) {
  compile_env <- .capture_compile_env()
  on.exit(.restore_compile_env(compile_env), add = TRUE)
  model <- attr(object, "epidist_model_class")
  model_data <- .update_data(object, list(...)$newdata)
  fit_args <- epidist_fit_args(
    model_data, list(...),
    family = object$family, formula = object$formula
  )
  backend <- fit_args$backend
  if (is.null(backend)) {
    backend <- object$backend
  }
  stan_model_args <- .set_compile_args(
    object$model,
    backend = backend,
    stan_model_args = fit_args$stan_model_args
  )
  if (!is.null(fit_args$stan_model_args)) {
    fit_args$stan_model_args <- stan_model_args
  }
  if (brms::is.brmsprior(fit_args$prior)) {
    .check_model_prior(model_data, fit_args$prior)
    object$prior <- .update_prior(object$prior, fit_args$prior)
    fit_args$prior <- NULL
  }
  newdata <- fit_args$newdata
  if (!is.null(newdata)) {
    # By name, for the reason given in `epidist()`.
    fit_args$newdata <- quote(newdata)
  }
  update_brmsfit <- utils::getS3method("update", "brmsfit")
  fit <- do.call(update_brmsfit, c(list(object), fit_args))
  class(fit) <- unique(c("epidist_fit", class(fit)))
  attr(fit, "epidist_model_class") <- model
  return(fit)
}

#' The data an `update()` dispatches `epidist_fit_args()` on
#'
#' `brms` keeps the data of a fit as a plain data frame, so it takes the
#' class of the model the fit was made with.
#'
#' @param object A fitted model of class `epidist_fit`.
#'
#' @param newdata The `newdata` given to `update()`, or `NULL`.
#'
#' @returns `newdata`, or the data of `object`, with the model's class.
#'
#' @keywords internal
.update_data <- function(object, newdata = NULL) {
  out <- newdata
  if (is.null(out)) {
    out <- object$data
  }
  model <- setdiff(
    attr(object, "epidist_model_class"), c("tbl_df", "tbl", "data.frame")
  )
  if (length(model) > 0 && !inherits(out, model[1])) {
    class(out) <- unique(c(model, class(out)))
  }
  return(out)
}

#' The priors an `update()` with a new `prior` refits with
#'
#' `brms` only keeps the priors of a fit that it records as the user's, which
#' leaves out the defaults of the model and family. Its own defaults are left
#' out here, as it sets them again for the refit.
#'
#' @param old_prior The `brmsprior` object of the fit.
#'
#' @inheritParams .replace_prior
#'
#' @returns A `brmsprior` object, with the attributes of `old_prior`.
#'
#' @keywords internal
.update_prior <- function(old_prior, prior) {
  kept <- old_prior[old_prior$source != "default", ]
  out <- .replace_prior(kept, prior, enforce_presence = FALSE)
  attr(out, "sample_prior") <- attr(old_prior, "sample_prior")
  return(out)
}

#' Set up compiling a model with the `primarycensored` C++ header
#'
#' Sets the environment variables [primarycensored::pcd_stan_compile_args()]
#' gives for `backend`. Capture them first with [.capture_compile_env()] and
#' restore them after the model compiles.
#'
#' @param code Character vector of the model's Stan code.
#'
#' @param backend The `brms` backend that compiles the model.
#'
#' @param stan_model_args A list of `stan_model_args` given by the caller,
#'  which take precedence.
#'
#' @returns The `stan_model_args` to pass to `brms`.
#'
#' @keywords internal
.set_compile_args <- function(code, backend, stan_model_args = NULL) {
  compile_args <- primarycensored::pcd_stan_compile_args(
    code,
    backend = backend
  )
  if (length(compile_args$env) > 0) {
    do.call(Sys.setenv, as.list(compile_args$env))
  }
  return(utils::modifyList(
    compile_args$stan_model_args, as.list(stan_model_args)
  ))
}
