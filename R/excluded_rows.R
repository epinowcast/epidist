#' Rows a model type leaves out of its pointwise summaries
#'
#' This function is used by the `log_lik()`, `posterior_predict()` and
#' `pp_check()` methods for fits from [epidist()] to drop rows of the data
#' that are not observations. The default method leaves out none.
#'
#' @details
#' A model type may add rows to the data it passes to `brms` that hold no
#' observations, for example rows that only let `brms` evaluate a
#' distributional parameter on a grid. They add nothing to the likelihood,
#' but `brms` returns a column for each in [brms::log_lik()] and
#' [brms::posterior_predict()], so [loo::loo()] and [brms::pp_check()] would
#' count them. A method returns the rows to leave out, and those columns are
#' dropped. The rows stay in the data `brms` uses, so the model can still
#' read them.
#'
#' @param family The family of the fit, `fit$family`, which carries the
#'   class of the model type's family.
#'
#' @param data The data the summary is for: the data of the fit, or the
#'   `newdata` given.
#'
#' @param ... Not used by the default method.
#'
#' @family fit
#' @returns An integer vector of rows of `data` to leave out.
#'
#' @export
#' @examples
#' epidist_excluded_rows(brms::lognormal(), data.frame(x = 1:3))
epidist_excluded_rows <- function(family, data, ...) {
  UseMethod("epidist_excluded_rows")
}

#' Default method for the rows a model type leaves out
#'
#' @inheritParams epidist_excluded_rows
#' @family fit
#' @returns An empty integer vector.
#'
#' @export
epidist_excluded_rows.default <- function(family, data, ...) {
  return(integer(0))
}

#' The rows of a fit's data, or of `newdata`, its model type leaves out
#'
#' @param object A fit from [epidist()].
#' @param newdata The `newdata` given, or `NULL` for the fit's data.
#' @returns An integer vector of rows to leave out.
#' @keywords internal
.excluded_rows <- function(object, newdata = NULL) {
  if (is.null(newdata)) {
    newdata <- object$data
  }
  return(as.integer(epidist_excluded_rows(object$family, newdata)))
}

#' Drop the columns of a draws by rows matrix for left out rows
#'
#' @param x A matrix with a column per row of the data.
#' @param excluded Rows to leave out, from [.excluded_rows()].
#' @returns `x` without those columns.
#' @keywords internal
.drop_excluded_cols <- function(x, excluded) {
  if (length(excluded) == 0 || !is.matrix(x)) {
    return(x)
  }
  return(x[, -excluded, drop = FALSE])
}

#' Pointwise log-likelihood of a fit from [epidist()]
#'
#' Calls [brms::log_lik()] and leaves out the rows the model type does not
#' count as observations (see [epidist_excluded_rows()]), so [loo::loo()]
#' and [brms::loo()] see only the observations.
#'
#' @param object A fit from [epidist()].
#' @param newdata Optional new data, as in [brms::log_lik()].
#' @param ... Passed to [brms::log_lik()].
#' @family fit
#' @returns As [brms::log_lik()], without the left out rows.
#' @importFrom brms log_lik
#' @export
log_lik.epidist_fit <- function(object, newdata = NULL, ...) {
  out <- NextMethod()
  return(.drop_excluded_cols(out, .excluded_rows(object, newdata)))
}

#' Posterior predictions of a fit from [epidist()]
#'
#' Calls [brms::posterior_predict()] and leaves out the rows the model type
#' does not count as observations (see [epidist_excluded_rows()]).
#'
#' @inheritParams log_lik.epidist_fit
#' @param ... Passed to [brms::posterior_predict()].
#' @family fit
#' @returns As [brms::posterior_predict()], without the left out rows.
#' @importFrom brms posterior_predict
#' @export
posterior_predict.epidist_fit <- function(object, newdata = NULL, ...) {
  out <- NextMethod()
  return(.drop_excluded_cols(out, .excluded_rows(object, newdata)))
}

#' Posterior predictive checks of a fit from [epidist()]
#'
#' As [brms::pp_check()]. When the model type leaves rows out (see
#' [epidist_excluded_rows()]), the observations and predictions of those
#' rows are dropped and the plot is drawn with the `bayesplot` function for
#' `type`, `ppc_<type>()`. Further arguments, such as `group`, then go to
#' that function rather than through [brms::pp_check()].
#'
#' @inheritParams log_lik.epidist_fit
#' @param type The type of check, a `bayesplot` `ppc_` function without its
#'   prefix, as in [brms::pp_check()]. Defaults to `"dens_overlay"`.
#' @param ndraws The number of draws to plot. If `NULL`, the default, as in
#'   [brms::pp_check()], and 10 when rows are left out.
#' @param ... Passed to [brms::pp_check()], or to the `bayesplot` function
#'   when rows are left out.
#' @family fit
#' @returns A `ggplot` object.
#' @exportS3Method bayesplot::pp_check
pp_check.epidist_fit <- function(object, type = "dens_overlay",
                                 ndraws = NULL, newdata = NULL, ...) {
  excluded <- .excluded_rows(object, newdata)
  if (length(excluded) == 0) {
    return(NextMethod())
  }
  if (is.null(ndraws)) {
    ndraws <- 10
  }
  y <- brms::get_y(object, newdata = newdata)[-excluded]
  yrep <- posterior_predict(object, newdata = newdata, ndraws = ndraws)
  check <- utils::getFromNamespace(paste0("ppc_", type), "bayesplot")
  return(check(y, yrep, ...))
}
