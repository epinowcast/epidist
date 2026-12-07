#' Adjust the arguments a model is fitted with
#'
#' This function is used within [epidist()] to adjust the arguments passed on
#' to `fn`, such as [brms::brm()]. The default method returns them as they are.
#'
#' @details
#' A model that needs its own defaults, such as initial values, or that cannot
#' use an option, such as threading, can add a method. A method should keep any
#' argument the user gave unless the model cannot use it, and say so when it
#' drops one. [update.epidist_fit()] does not call it, as a fit keeps the
#' arguments it was fitted with and `update()` passes its own on to `brms`.
#'
#' @param data The transformed data, the output of
#'   [epidist_transform_data_model()].
#'
#' @param args A named list of the arguments given to [epidist()] in `...`,
#'   which are passed on to `fn`.
#'
#' @param ... Further arguments: [epidist()] passes `family` and `formula`,
#'   the outputs of [epidist_family()] and [epidist_formula()].
#'
#' @family fit
#' @returns The named list of arguments to pass to `fn`.
#'
#' @export
#' @examples
#' data <- sierra_leone_ebola_data |>
#'   as_epidist_linelist_data(
#'     pdate_lwr = "date_of_symptom_onset",
#'     sdate_lwr = "date_of_sample_tested"
#'   ) |>
#'   as_epidist_aggregate_data() |>
#'   as_epidist_marginal_model()
#' epidist_fit_args(data, list(chains = 2))
epidist_fit_args <- function(data, args, ...) {
  UseMethod("epidist_fit_args")
}

#' Default method for adjusting the arguments a model is fitted with
#'
#' @inheritParams epidist_fit_args
#' @family fit
#' @returns `args`, unchanged.
#'
#' @export
epidist_fit_args.default <- function(data, args, ...) {
  return(args)
}
