#' Define a model specific formula
#'
#' This function is used within [epidist()] to create the formula object passed
#' to `brms`. It is unlikely that as a user you will need this function, but we
#' export it nonetheless to be transparent about what exactly is happening
#' inside of a call to [epidist()].
#'
#' @inheritParams epidist
#'
#' @param family A description of the response distribution and link function to
#'  be used in the model created using [epidist_family()].
#'
#' @family formula
#' @returns A `brmsformula` object.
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
#' family <- epidist_family(data, family = lognormal())
#' formula <- epidist_formula(data, family = family, formula = mu ~ 1)
#' formula
epidist_formula <- function(data, family, formula, ...) {
  assert_epidist(data)
  formula <- .validate_formula(formula, family = family, data = data)
  # The model adds its own defaults for distributional parameters before the
  # remaining ones are given an intercept.
  formula <- epidist_formula_model(data, formula)
  formula <- .make_intercepts_explicit(formula)
  # Using this here for checking purposes
  bterms <- brms::brmsterms(formula)
  .validate_data(data, bterms)
  return(formula)
}

#' The model-specific parts of an `epidist_formula()` call
#'
#' @inheritParams epidist
#'
#' @rdname epidist_formula_model
#' @family formula
#' @returns A `brmsformula` object.
#'
#' @export
epidist_formula_model <- function(data, formula, ...) {
  UseMethod("epidist_formula_model")
}

#' Default method for defining a model specific formula
#'
#' @inheritParams epidist
#'
#' @family formula
#' @returns A `brmsformula` object.
#'
#' @export
epidist_formula_model.default <- function(data, formula, ...) {
  return(.set_response(formula, quote(delay)))
}

#' Set the response of a model formula
#'
#' Only the left-hand side of a non-linear formula changes, as `stats::update()`
#' would treat its right-hand side as linear terms, so that `a - b * x` loses
#' `b * x`. A linear formula is updated with `stats::update()`, which simplifies
#' its terms and drops options such as `center`.
#'
#' @param formula A `brmsformula` object.
#'
#' @param response An unevaluated expression for the response, with any
#'  additional response information, such as `quote(delay | weights(n))`.
#'
#' @returns The `brmsformula` object with its response set to `response`.
#'
#' @keywords internal
.set_response <- function(formula, response) {
  if (!isTRUE(attr(formula$formula, "nl"))) {
    return(stats::update(formula, as.formula(call("~", response, quote(.)))))
  }
  main <- formula$formula
  main[[3]] <- main[[length(main)]]
  main[[2]] <- response
  formula$formula <- main
  # `brms` also stores the name of the response, which this updates.
  return(brms::bf(formula))
}
