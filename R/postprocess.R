#' Posterior draws of the delay distribution parameters
#'
#' @description
#' Returns posterior draws of the parameters of the delay distribution in the
#' long format used by `tidybayes`. The delay parameters are the distributional
#' parameters of the `brms` family, evaluated on the response scale for each
#' row of `newdata`. For a lognormal model they are `mu` and `sigma`. They are
#' the parameters of the delay distribution itself, so they do not describe the
#' censoring or truncation of the observation process, and they are not the
#' natural scale mean and standard deviation of the delay. Use
#' [add_summaries()] to add those.
#'
#' `add_delay_parameter_draws()` is the same function with `newdata` first, for
#' use at the start of a pipeline as with [tidybayes::add_epred_draws()].
#'
#' @details
#' The returned columns follow the `tidybayes` conventions. The columns of
#' `newdata` come first, followed by `.row`, `.chain`, `.iteration` and
#' `.draw`, followed by one column per distributional parameter. The result is
#' grouped by the columns of `newdata` and by `.row`. `.chain` and `.iteration`
#' are `NA` when the draws have been subset, because the chain a subset draw
#' came from is not recoverable.
#'
#' Every row of `newdata` gets its own draws, so passing the data the model was
#' fitted to produces many identical draws when the model has few unique
#' combinations of predictors. [epidist_strata()] returns one row per unique
#' combination and is usually the better input.
#'
#' @param object A model fit with [epidist::epidist()].
#'
#' @param newdata A `data.frame` of data to predict for. If `NULL`, the default,
#'  the data the model was fitted to is used. The `brms` models `epidist` fits
#'  need the model variables as well as the predictors, so build `newdata` with
#'  [epidist_strata()] rather than from the predictors alone.
#'
#' @param ... Additional arguments passed to [brms::prepare_predictions()],
#'  such as `ndraws` or `re_formula`.
#'
#' @family postprocess
#' @returns A `tibble` of posterior draws of the delay distribution parameters,
#'  grouped by the columns of `newdata` and by `.row`. It has the
#'  `epidist_delay_draws` class, which records the delay distribution family
#'  and gives it a [plot()][plot.epidist_delay_draws] method.
#'
#' @seealso [add_summaries()] to add natural scale summaries of the delay,
#'  [epidist_strata()] to build `newdata`, and [plot.epidist_delay_draws()]
#'  to plot the draws.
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
#' fit |>
#'   epidist_strata() |>
#'   add_delay_parameter_draws(fit) |>
#'   add_summaries(probs = c(0.05, 0.95))
#' }
delay_parameter_draws <- function(object, newdata = NULL, ...) {
  delays <- epidist_delays(object)
  draws <- .split_delays(.dpar_draws(object, newdata = newdata, ...), delays)
  pred_data <- newdata
  if (is.null(pred_data)) {
    pred_data <- object$data
  }
  pred_data <- tibble::as_tibble(pred_data)
  out <- dplyr::bind_cols(pred_data[draws$.row, , drop = FALSE], draws)
  # Matrix and list columns cannot be grouped by
  vector_cols <- vapply(
    pred_data,
    function(x) {
      return(is.atomic(x) && is.null(dim(x)))
    },
    logical(1)
  )
  group_cols <- c(
    names(pred_data)[vector_cols],
    ".row",
    intersect("delay", names(draws))
  )
  out <- dplyr::group_by(out, dplyr::across(dplyr::all_of(group_cols)))
  vars <- NULL
  if (!is.null(object$formula)) {
    vars <- intersect(
      .extract_dpar_terms(object$formula, .delay_dpars(delays)),
      names(pred_data)
    )
  }
  return(.new_delay_draws(out, delays, vars))
}

#' The delays of a fitted model
#'
#' @description
#' Describes the delay distributions a fitted model holds, for the
#' post-processing functions: [delay_parameter_draws()], [add_summaries()],
#' [epidist_strata()] and [plot()][plot.epidist_delay_draws].
#'
#' The models `epidist` provides hold one delay, whose parameters are the
#' distributional parameters of the fit. Packages that build models on
#' `epidist` with a custom family, or with several delays in one model, write
#' a method for the class their fits carry. [epidist()] names that class
#' after the model type, as `epidist_<type>_fit`.
#'
#' @param object A model fit with [epidist()].
#'
#' @param ... Additional arguments passed to methods.
#'
#' @family postprocess
#' @returns A `tibble` with one row per delay and the columns:
#'  * `delay`: the name of the delay, or `NA` for the single delay of a model
#'    with one. Draws of a named delay carry its name in a `delay` column.
#'  * `family`: a list column holding, for each delay, a list with the name
#'    of its delay distribution, such as `"lognormal"`, as `name`, and its
#'    distributional parameters, such as `c("mu", "sigma")`, as `dpars`.
#'  * `dpars`: a list column holding, for each delay, the names of the
#'    distributional parameters of the fit that are its `family$dpars`, in
#'    the same order.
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
#' epidist_delays(fit)
#' }
epidist_delays <- function(object, ...) {
  UseMethod("epidist_delays")
}

#' @rdname epidist_delays
#' @export
epidist_delays.default <- function(object, ...) {
  return(.single_delay(.delay_family(object$family)))
}

#' The table of delays of a model with one delay
#'
#' @param family A list with the delay distribution `name` and its
#'  distributional parameters `dpars`, as returned by `.delay_family()`.
#'
#' @returns A `tibble` with one unnamed delay whose parameters are the
#'  distributional parameters of the fit, as described in [epidist_delays()].
#'
#' @keywords internal
.single_delay <- function(family) {
  return(.new_delays(NA_character_, list(family), list(family$dpars)))
}

#' Build the table of delays `epidist_delays()` returns
#'
#' @param delay The names of the delays.
#'
#' @param family A list holding the delay family of each delay, as returned by
#'  `.delay_family()`.
#'
#' @param dpars A list holding the names of the distributional parameters of
#'  the fit that hold each delay's parameters.
#'
#' @returns A `tibble`, as described in [epidist_delays()].
#'
#' @keywords internal
.new_delays <- function(delay, family, dpars) {
  return(tibble::tibble(delay = delay, family = family, dpars = dpars))
}

#' The distributional parameters of the fit that hold the delays
#'
#' @param delays A `tibble` of delays, as returned by [epidist_delays()].
#'
#' @returns A character vector.
#'
#' @keywords internal
.delay_dpars <- function(delays) {
  return(unique(unlist(delays$dpars)))
}

#' Split draws of the distributional parameters into draws of each delay
#'
#' Takes the distributional parameters of each delay and renames them to the
#' parameters of its family, so a delay whose `mu` the fit holds as `mu2`
#' gets a `mu` column. The draws of each delay are stacked, with the name of
#' the delay in a `delay` column when it has one.
#'
#' @param draws A `tibble` of draws as returned by `.dpar_draws()`.
#'
#' @param delays A `tibble` of delays, as returned by [epidist_delays()].
#'
#' @returns A `tibble` with columns `.row`, `.chain`, `.iteration`, `.draw`,
#'  `delay` when the delays are named, and the parameters of each delay's
#'  family. A parameter that a delay's family does not have is `NA` for it.
#'
#' @keywords internal
.split_delays <- function(draws, delays) {
  ids <- c(".row", ".chain", ".iteration", ".draw")
  cols <- c("delay", "family", "dpars")
  out <- purrr::pmap(delays[cols], function(delay, family, dpars) {
    one <- draws[c(ids, dpars)]
    names(one) <- c(ids, family$dpars)
    if (!is.na(delay)) {
      one <- tibble::add_column(one, delay = delay, .after = ".draw")
    }
    return(one)
  })
  return(dplyr::bind_rows(out))
}

#' Class constructor for `epidist_delay_draws` objects
#'
#' Records the delays, and the variables that define the strata, on a
#' `data.frame` of draws of the distributional parameters, and adds the
#' `epidist_delay_draws` class in front of its existing classes. The class
#' gives the draws a [plot()][plot.epidist_delay_draws] method. Most `dplyr`
#' verbs rebuild their input and so drop the class and what it records.
#'
#' @inheritParams add_summaries
#'
#' @param delays A `tibble` of delays, as returned by [epidist_delays()].
#'
#' @param vars A character vector of the columns of `data` that define the
#'  strata, or `NULL` when there are none.
#'
#' @returns `data` with the `epidist_delay_draws` class and the
#'  `epidist_delays` and `epidist_vars` attributes.
#'
#' @keywords internal
.new_delay_draws <- function(data, delays, vars = NULL) {
  attr(data, "epidist_delays") <- delays
  attr(data, "epidist_vars") <- vars
  class(data) <- c(
    "epidist_delay_draws",
    setdiff(class(data), "epidist_delay_draws")
  )
  return(data)
}

#' @rdname delay_parameter_draws
#' @export
add_delay_parameter_draws <- function(newdata, object, ...) {
  return(delay_parameter_draws(object, newdata = newdata, ...))
}

#' Posterior draws of the delay distribution, summarised
#'
#' @description
#' The usual last step of a fit. Builds one row per unique combination of the
#' predictors with [epidist_strata()], draws the delay distribution parameters
#' for each with [delay_parameter_draws()], and adds the natural scale mean and
#' standard deviation, and any quantiles asked for, with [add_summaries()].
#'
#' Each of those three steps is available on its own where a step needs
#' different arguments, or where `newdata` is built some other way.
#'
#' @inheritParams delay_parameter_draws
#'
#' @param newdata A `data.frame` of data to predict for. If `NULL`, the
#'  default, [epidist_strata()] builds one row per unique combination of the
#'  predictors the model uses.
#'
#' @param vars A character vector of variables to stratify by, passed to
#'  [epidist_strata()]. Only used when `newdata` is `NULL`.
#'
#' @param probs A numeric vector of probabilities to add quantiles of the delay
#'  distribution for. If `NULL`, the default, no quantiles are added.
#'
#' @param method Passed to [add_summaries()]. Either `"auto"`, the default,
#'  which uses the analytic solution when there is one and simulates
#'  otherwise, `"analytic"`, or `"sample"`.
#'
#' @param nsim The number of delays to simulate per row. Passed to
#'  [add_summaries()] and only used when simulating.
#'
#' @family postprocess
#' @returns A `tibble` of posterior draws of the delay distribution parameters
#'  with `mean` and `sd` columns added, and one column per element of `probs`.
#'  Grouped as [delay_parameter_draws()] returns it.
#'
#' @seealso [delay_parameter_draws()] for the parameters alone,
#'  [add_summaries()] to summarise draws you already have, and
#'  [epidist_strata()] to build `newdata`.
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
#' delay_summary_draws(fit, probs = c(0.05, 0.95))
#' }
delay_summary_draws <- function(
  object,
  newdata = NULL,
  vars = NULL,
  probs = NULL,
  method = c("auto", "analytic", "sample"),
  nsim = 1000,
  ...
) {
  method <- match.arg(method)
  if (is.null(newdata)) {
    newdata <- epidist_strata(object, vars = vars)
  }
  draws <- delay_parameter_draws(object, newdata = newdata, ...)
  out <- add_summaries(draws, probs = probs, method = method, nsim = nsim)
  return(out)
}

#' Columns that `epidist` may set to an infinite observation time
#'
#' The relative observation time is infinite when the delay is not right
#' truncated, which is the default of the [epidist_newdata()] methods. The
#' marginal model also sets it for observation times far beyond the longest
#' delay, keeping the original in `orig_relative_obs_time`.
#'
#' @returns A character vector of column names.
#'
#' @keywords internal
.obs_time_cols <- function() {
  return(c("relative_obs_time", "orig_relative_obs_time"))
}

#' Are the infinite values of `data` all observation times?
#'
#' @param data A `data.frame`, or `NULL`.
#'
#' @returns `TRUE` when `data` holds at least one infinite value and every
#'  column holding one is an [`.obs_time_cols()`] column, and `FALSE`
#'  otherwise.
#'
#' @keywords internal
.inf_is_obs_time_only <- function(data) {
  if (!is.data.frame(data)) {
    return(FALSE)
  }
  has_inf <- vapply(
    data,
    function(x) {
      return(is.numeric(x) && any(is.infinite(x)))
    },
    logical(1)
  )
  if (!any(has_inf)) {
    return(FALSE)
  }
  return(all(names(data)[has_inf] %in% .obs_time_cols()))
}

#' The `brms` warning about infinite values in the data
#'
#' A substring of the message `brms:::validate_data()` warns with, which
#' `brms::prepare_predictions()` reaches through `brms:::validate_newdata()`.
#' Matching a substring rather than the whole message keeps the match narrow
#' enough not to catch another warning, while surviving a change to the rest
#' of the sentence. A reworded message brings the warning back rather than
#' muffling something else.
#'
#' @returns A string to match against a warning message.
#'
#' @keywords internal
.infinite_data_warning <- function() {
  return("infinite values in the data")
}

#' Evaluate an expression, muffling the `brms` infinite data warning
#'
#' Muffles only the warning [`.infinite_data_warning()`] matches, through the
#' `muffleWarning` restart, so every other warning `expr` raises is left to
#' propagate. The restart is only invoked when it exists, so a condition
#' signalled without one is passed on rather than erroring.
#'
#' @param expr An expression to evaluate.
#'
#' @param muffle A logical. `expr` is evaluated unguarded when `FALSE`.
#'
#' @returns The value of `expr`.
#'
#' @keywords internal
.muffle_infinite_data_warning <- function(expr, muffle = TRUE) {
  if (!isTRUE(muffle)) {
    return(expr)
  }
  return(withCallingHandlers(
    expr,
    warning = function(w) {
      matched <- grepl(
        .infinite_data_warning(),
        conditionMessage(w),
        fixed = TRUE
      )
      if (any(matched) && !is.null(findRestart("muffleWarning"))) {
        invokeRestart("muffleWarning")
      }
      return(invisible(NULL))
    }
  ))
}

#' Draws of each distributional parameter in a long `data.frame`
#'
#' @inheritParams delay_parameter_draws
#'
#' @returns A `data.frame` with columns `.row`, `.chain`, `.iteration`, `.draw`
#'  and one column per distributional parameter.
#'
#' @keywords internal
.dpar_draws <- function(object, newdata = NULL, ...) {
  # An infinite relative observation time is how `epidist` says there is no
  # truncation, so the warning `brms` raises for it is expected noise here.
  # It is only muffled when every infinite value is an observation time, so
  # a user's own infinite values still warn.
  pp <- .muffle_infinite_data_warning(
    brms::prepare_predictions(
      object,
      newdata = newdata,
      check_response = FALSE,
      ...
    ),
    muffle = .inf_is_obs_time_only(newdata)
  )
  ndraws <- pp$ndraws
  n_obs <- pp$nobs
  out <- expand.grid(.draw = seq_len(ndraws), .row = seq_len(n_obs))
  ids <- epidist_draw_index(object, ndraws = ndraws)
  out[[".chain"]] <- ids$.chain[out$.draw]
  out[[".iteration"]] <- ids$.iteration[out$.draw]
  out <- out[, c(".row", ".chain", ".iteration", ".draw")]
  # `mu` is a parameter of every `brms` family so it always comes first
  dpars <- c("mu", setdiff(names(pp$dpars), "mu"))
  for (dpar in dpars) {
    lp <- brms::get_dpar(pp, dpar = dpar, inv_link = TRUE)
    if (!is.matrix(lp)) {
      lp <- matrix(lp, nrow = ndraws, ncol = n_obs)
    }
    out[[dpar]] <- as.vector(lp)
  }
  return(tibble::as_tibble(out))
}

#' Chain, iteration and draw of each posterior draw
#'
#' @description
#' Numbers posterior draws as the post-processing functions of `epidist`, such
#' as [delay_parameter_draws()], do, following `tidybayes`.
#' `brms` stores draws ordered by chain, so the chain and iteration of a draw
#' follow from its position.
#' A subset of the draws cannot be placed this way, so both are `NA` then, as
#' they are in `tidybayes`.
#'
#' @param object A `brmsfit` object.
#'
#' @param ndraws The number of draws, or `NULL`, the default, for all of them.
#'
#' @returns A `tibble` with one row per draw and columns `.chain`,
#'  `.iteration` and `.draw`.
#'
#' @family postprocess
#' @export
#' @examples
#' \dontrun{
#' fit <- sierra_leone_ebola_data |>
#'   as_epidist_linelist_data(
#'     pdate_lwr = "date_of_symptom_onset",
#'     sdate_lwr = "date_of_sample_tested"
#'   ) |>
#'   as_epidist_naive_model() |>
#'   epidist(chains = 2, cores = 2)
#' epidist_draw_index(fit)
#' }
epidist_draw_index <- function(object, ndraws = NULL) {
  if (is.null(ndraws)) {
    ndraws <- brms::ndraws(object)
  }
  return(.draw_index(
    ndraws,
    nchains = brms::nchains(object),
    niterations = brms::niterations(object)
  ))
}

#' Number draws by chain and iteration
#'
#' @inheritParams epidist_draw_index
#'
#' @param nchains The number of chains of the fit.
#'
#' @param niterations The number of post-warmup iterations per chain.
#'
#' @returns See [epidist_draw_index()].
#'
#' @keywords internal
.draw_index <- function(ndraws, nchains, niterations) {
  draws <- seq_len(ndraws)
  if (nchains * niterations != ndraws) {
    chain <- iteration <- rep(NA_integer_, ndraws)
  } else {
    chain <- as.integer((draws - 1) %/% niterations + 1)
    iteration <- as.integer((draws - 1) %% niterations + 1)
  }
  return(tibble::tibble(.chain = chain, .iteration = iteration, .draw = draws))
}

#' Unique combinations of the predictors in a model
#'
#' @description
#' Returns one row of the model data for each unique combination of the
#' variables used to predict the delay distribution parameters. Passing this to
#' [delay_parameter_draws()] gives one set of draws per combination rather than
#' one per observation, which is the same result with far fewer draws.
#'
#' @details
#' The variables are taken from the right hand side of each distributional
#' parameter formula. The remaining columns are kept from the first row of the
#' model data in which each combination occurs. This keeps the model variables
#' that `brms` requires in `newdata`, such as the relative observation time and
#' the censoring windows for the latent and marginal models. Those variables do
#' not enter the distributional parameters, so the values kept do not change
#' the draws.
#'
#' A model with only an intercept has no predictors and so returns a single
#' row. A continuous predictor has as many combinations as it has distinct
#' values, so consider passing `vars` and a grid of your own instead.
#'
#' @inheritParams delay_parameter_draws
#'
#' @param vars A character vector of variables to take unique combinations of.
#'  If `NULL`, the default, the variables in the distributional parameter
#'  formulas are used.
#'
#' @family postprocess
#' @returns A `tibble` with one row per unique combination of `vars`, with the
#'  combination columns first.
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
#' epidist_strata(fit)
#' }
epidist_strata <- function(object, vars = NULL) {
  model_data <- object$data
  if (is.null(model_data)) {
    cli_abort("{.arg object} does not contain the data it was fitted to.")
  }
  model_data <- tibble::as_tibble(model_data)
  if (is.null(vars)) {
    dpars <- .delay_dpars(epidist_delays(object))
    vars <- intersect(
      .extract_dpar_terms(object$formula, dpars),
      names(model_data)
    )
  } else {
    assert_character(vars, any.missing = FALSE)
    assert_names(names(model_data), must.include = vars)
  }
  if (length(vars) == 0) {
    return(model_data[1, , drop = FALSE])
  }
  strata <- dplyr::distinct(
    model_data,
    dplyr::across(dplyr::all_of(vars)),
    .keep_all = TRUE
  )
  return(dplyr::relocate(strata, dplyr::all_of(vars)))
}

#' Add natural scale summaries of the delay distribution
#'
#' @description
#' Adds the mean and standard deviation of the delay distribution implied by
#' each draw of the distributional parameters, and quantiles of that
#' distribution if `probs` is given. Analytic solutions are used for the
#' lognormal, gamma, Weibull, exponential and generalised gamma families.
#'
#' @details
#' The summaries describe the delay distribution, not the posterior. A row of
#' `data` holds one draw of the distributional parameters, and the columns
#' added are the mean, standard deviation and quantiles of the delay
#' distribution those parameters define. Summarise the resulting columns across
#' draws to get posterior summaries of them.
#'
#' Quantile columns are named as in [posterior::quantile2()], so `probs = 0.05`
#' gives a `q5` column.
#'
#' Simulation adds Monte Carlo error to the summaries. The standard error of
#' the mean is the delay standard deviation divided by the square root of
#' `nsim`. Simulation is also memory hungry, because it draws `nsim` delays for
#' every row of `data`. Reduce the number of rows with [epidist_strata()], or
#' the number of draws with the `ndraws` argument of
#' [delay_parameter_draws()], if it is slow.
#'
#' @param data A `data.frame` of draws of the distributional parameters, as
#'  returned by [delay_parameter_draws()].
#'
#' @param family A model fit with [epidist::epidist()], a `brms` family, an
#'  `epidist` family such as [gengamma()], or
#'  the name of one, giving the delay distribution. A fit gives the family of
#'  each of its delays, from [epidist_delays()]. If `NULL`, the default,
#'  the delays are taken from `data`, which [delay_parameter_draws()] records
#'  on it. Some `dplyr` verbs drop that record, so pass the fit or the family
#'  if `data` has been through one of them.
#'
#' @param probs A numeric vector of probabilities to add quantiles of the delay
#'  distribution for. If `NULL`, the default, no quantiles are added.
#'
#' @param method Either `"auto"`, the default, which uses the analytic solution
#'  when there is one and simulates otherwise, `"analytic"`, which errors when
#'  there is no analytic solution, or `"sample"`, which always simulates.
#'
#' @param nsim The number of delays to simulate per row of `data`. Defaults to
#'  1000. Only used when simulating.
#'
#' @family postprocess
#' @returns The input with `mean` and `sd` columns added, and one column per
#'  element of `probs`. It has the `epidist_delay_draws` class, which records
#'  the family used and gives it a [plot()][plot.epidist_delay_draws] method.
#'
#' @export
#' @examples
#' draws <- data.frame(mu = c(1.8, 2.0), sigma = c(0.5, 0.4))
#' add_summaries(draws, family = "lognormal", probs = c(0.05, 0.95))
add_summaries <- function(
  data,
  family = NULL,
  probs = NULL,
  method = c("auto", "analytic", "sample"),
  nsim = 1000
) {
  method <- match.arg(method)
  assert_data_frame(data)
  assert_numeric(
    probs,
    lower = 0,
    upper = 1,
    any.missing = FALSE,
    null.ok = TRUE
  )
  assert_numeric(nsim, lower = 1, len = 1, any.missing = FALSE)
  delays <- .resolve_delays(data, family)
  out <- data
  for (k in seq_len(nrow(delays))) {
    rows <- .delay_rows(data, delays$delay[k])
    summaries <- .delay_summaries(
      as.data.frame(data)[rows, , drop = FALSE],
      delays$family[[k]],
      probs = probs,
      method = method,
      nsim = nsim
    )
    for (col in names(summaries)) {
      if (is.null(out[[col]])) {
        out[[col]] <- rep(NA_real_, nrow(out))
      }
      out[[col]][rows] <- summaries[[col]]
    }
  }
  # Adding columns to a grouped tibble rebuilds it, dropping the class
  return(.new_delay_draws(out, delays, attr(data, "epidist_vars")))
}

#' The rows of a `data.frame` of draws that hold one delay
#'
#' @inheritParams add_summaries
#'
#' @param delay The name of the delay, or `NA` for the single delay of a
#'  model with one, which every row holds.
#'
#' @returns An integer vector of rows.
#'
#' @keywords internal
.delay_rows <- function(data, delay) {
  if (is.na(delay)) {
    return(seq_len(nrow(data)))
  }
  if (is.null(data[["delay"]])) {
    cli_abort(c(
      "{.arg data} has no {.field delay} column to find the draws of the
       delay {.val {delay}} in.",
      i = "{.fn delay_parameter_draws} names the delay of each draw."
    ))
  }
  return(which(data[["delay"]] == delay))
}

#' Summaries of one delay distribution
#'
#' @inheritParams add_summaries
#'
#' @param data A `data.frame` of draws of one delay.
#'
#' @param family A list with the delay distribution `name` and its
#'  distributional parameters `dpars`, as returned by `.delay_family()`.
#'
#' @returns A `data.frame` with a `mean` and an `sd` column, and one column per
#'  element of `probs`, with one row per row of `data`.
#'
#' @keywords internal
.delay_summaries <- function(data, family, probs = NULL,
                             method = "auto", nsim = 1000) {
  analytic <- .analytic_delay_summaries(family$name)
  has_analytic <- !is.null(analytic) && all(analytic$dpars %in% names(data))
  if (identical(method, "analytic") && !has_analytic) {
    if (is.null(analytic)) {
      cli_abort(c(
        "No analytic delay summaries are available for {.val {family$name}}.",
        i = "Use {.code method = \"sample\"} to summarise by simulation."
      ))
    }
    .assert_dpars(data, family$name, analytic$dpars)
  }
  if (has_analytic && !identical(method, "sample")) {
    out <- .analytic_summaries(data, analytic, probs)
  } else {
    out <- .sample_summaries(data, family, probs, nsim)
  }
  return(out[setdiff(names(out), names(data))])
}

#' Add summaries from an analytic solution
#'
#' @inheritParams add_summaries
#'
#' @param analytic A list of analytic solutions, as returned by
#'  `.analytic_delay_summaries()`.
#'
#' @returns The input with summary columns added.
#'
#' @keywords internal
.analytic_summaries <- function(data, analytic, probs = NULL) {
  dpars <- as.list(data)[analytic$dpars]
  data[["mean"]] <- analytic$mean(dpars)
  data[["sd"]] <- analytic$sd(dpars)
  for (prob in probs) {
    data[[.quantile_name(prob)]] <- analytic$quantile(dpars, prob)
  }
  return(data)
}

#' Add summaries by simulating from the delay distribution
#'
#' @inheritParams add_summaries
#'
#' @returns The input with summary columns added.
#'
#' @keywords internal
.sample_summaries <- function(data, family, probs = NULL, nsim = 1000) {
  .assert_dpars(data, family$name, family$dpars)
  dpars <- as.list(data)[family$dpars]
  samples <- .simulate_delays(family, dpars, nsim)
  data[["mean"]] <- rowMeans(samples)
  data[["sd"]] <- apply(samples, 1, stats::sd)
  for (prob in probs) {
    data[[.quantile_name(prob)]] <- apply(
      samples,
      1,
      stats::quantile,
      probs = prob,
      names = FALSE
    )
  }
  return(data)
}

#' Check that the distributional parameters of a family are present
#'
#' @inheritParams add_summaries
#'
#' @param name The name of a delay distribution family.
#'
#' @param dpars The distributional parameters the family needs.
#'
#' @returns The input, invisibly.
#'
#' @keywords internal
.assert_dpars <- function(data, name, dpars) {
  missing_dpars <- setdiff(dpars, names(data))
  if (length(missing_dpars) > 0) {
    cli_abort(c(
      "{.arg data} is missing distributional parameters of the {.val {name}}
       family: {.val {missing_dpars}}.",
      i = "{.fn delay_parameter_draws} returns every distributional parameter."
    ))
  }
  return(invisible(data))
}

#' Simulate delays from each draw of the distributional parameters
#'
#' Simulation goes through the posterior prediction function
#' [.get_brms_fn()] gives for the family. Rows are
#' simulated in chunks to bound the memory used.
#'
#' @inheritParams add_summaries
#'
#' @param family A delay distribution family as returned by
#'  `.delay_family()`, a list with the family `name` and its distributional
#'  parameters `dpars`.
#'
#' @param dpars A named list of distributional parameter vectors.
#'
#' @returns A matrix with one row per element of the vectors in `dpars` and
#'  `nsim` columns.
#'
#' @keywords internal
.simulate_delays <- function(family, dpars, nsim = 1000) {
  predict_fn <- .get_brms_fn("posterior_predict", list(family = family$name))
  n <- length(dpars[[1]])
  samples <- matrix(NA_real_, nrow = n, ncol = nsim)
  # A chunk holds `chunk * nsim` delays, so this bounds the memory used
  chunk <- max(1L, floor(1e6 / nsim))
  for (start in seq(1, n, by = chunk)) {
    rows <- seq(start, min(start + chunk - 1, n))
    prep <- list(
      ndraws = length(rows) * nsim,
      nobs = 1L,
      dpars = lapply(dpars, function(x) rep(x[rows], each = nsim)),
      data = list()
    )
    class(prep) <- "brmsprep"
    drawn <- try(predict_fn(i = 1, prep = prep), silent = TRUE)
    if (inherits(drawn, "try-error")) {
      cli_abort(c(
        "Could not simulate delays from the {.val {family$name}} family.",
        i = "The error was: {conditionMessage(attr(drawn, 'condition'))}" # nolint: line_length_linter.
      ))
    }
    samples[rows, ] <- matrix(
      as.vector(drawn),
      nrow = length(rows),
      ncol = nsim,
      byrow = TRUE
    )
  }
  return(samples)
}

#' Analytic delay summaries for the families that have them
#'
#' Each gives the `brms` parameters of the family and functions of them
#' returning the mean, the standard deviation, the quantile function and the
#' density of the delay distribution, built by [.analytic_family()].
#'
#' @param name The name of a delay distribution family.
#'
#' @returns A list of solutions, or `NULL` when the family has none.
#'
#' @keywords internal
.analytic_delay_summaries <- function(name) {
  return(switch(name,
    lognormal = .analytic_family(
      dpars = c("mu", "sigma"),
      dist = "plnorm",
      natural = function(d) {
        return(list(meanlog = d$mu, sdlog = d$sigma))
      },
      mean = function(d) {
        return(exp(d$mu + d$sigma^2 / 2))
      },
      sd = function(d) {
        return(exp(d$mu + d$sigma^2 / 2) * sqrt(exp(d$sigma^2) - 1))
      }
    ),
    gamma = .analytic_family(
      dpars = c("mu", "shape"),
      dist = "pgamma",
      natural = function(d) {
        return(list(shape = d$shape, rate = d$shape / d$mu))
      },
      mean = function(d) {
        return(d$mu)
      },
      sd = function(d) {
        return(d$mu / sqrt(d$shape))
      }
    ),
    weibull = .analytic_family(
      dpars = c("mu", "shape"),
      dist = "pweibull",
      natural = function(d) {
        return(list(shape = d$shape, scale = d$mu / gamma(1 + 1 / d$shape)))
      },
      mean = function(d) {
        return(d$mu)
      },
      sd = function(d) {
        return(
          d$mu * sqrt(gamma(1 + 2 / d$shape) / gamma(1 + 1 / d$shape)^2 - 1)
        )
      }
    ),
    exponential = .analytic_family(
      dpars = "mu",
      dist = "pexp",
      natural = function(d) {
        return(list(rate = 1 / d$mu))
      },
      mean = function(d) {
        return(d$mu)
      },
      sd = function(d) {
        return(d$mu)
      }
    ),
    gengamma = .analytic_family(
      dpars = c("mu", "sigma", "Q"),
      dist = "pgengamma.orig",
      natural = function(d) {
        return(.gengamma_stacy(d$mu, d$sigma, d$Q))
      },
      mean = function(d) {
        s <- .gengamma_stacy(d$mu, d$sigma, d$Q)
        return(.gengamma_mean(s$scale, s$shape, s$k))
      },
      sd = function(d) {
        s <- .gengamma_stacy(d$mu, d$sigma, d$Q)
        return(.gengamma_sd(s$scale, s$shape, s$k))
      }
    ),
    NULL
  ))
}

#' Build the analytic delay summaries of a family
#'
#' @param dpars The `brms` parameters of the family.
#'
#' @param dist The distribution function name, as used by [.pdist()].
#'
#' @param natural A function of the `brms` parameters returning the named
#'  arguments of the distribution's R functions.
#'
#' @param mean,sd Functions of the `brms` parameters returning the mean and
#'  the standard deviation.
#'
#' @returns A list with `dpars` and the functions `mean(d)`, `sd(d)`,
#'  `quantile(d, p)` and `density(d, x)` of the `brms` parameters `d`.
#'
#' @keywords internal
.analytic_family <- function(dpars, dist, natural, mean, sd) {
  return(list(
    dpars = dpars,
    mean = mean,
    sd = sd,
    quantile = function(d, p) {
      return(do.call(.qdist(dist), c(list(p), natural(d))))
    },
    density = function(d, x) {
      return(do.call(.ddist(dist), c(list(x), natural(d))))
    }
  ))
}

#' Name a quantile column as `posterior` does
#'
#' @param prob A probability.
#'
#' @returns A column name.
#'
#' @keywords internal
.quantile_name <- function(prob) {
  return(paste0("q", format(prob * 100, trim = TRUE, scientific = FALSE)))
}

#' The delay distribution family of a fitted model
#'
#' The families `epidist` builds are `brms` custom families named after the
#' model and the delay distribution, such as `latent_lognormal`. This returns
#' the delay distribution part, which is what the summaries and the simulation
#' need.
#'
#' @param family A `brms` family.
#'
#' @returns A list with the delay distribution `name` and its distributional
#'  parameters `dpars`.
#'
#' @keywords internal
.delay_family <- function(family) {
  name <- family$name
  if (is.null(name)) {
    name <- family$family
  }
  name <- tolower(name)
  # Drop the model prefix `epidist` adds, keeping families whose own name
  # contains an underscore intact
  name <- sub("^(latent|marginal|meta)_", "", name)
  return(list(name = name, dpars = family$dpars))
}

#' Resolve the delays of a `data.frame` of draws
#'
#' A fit gives its delays through [epidist_delays()]. A family gives a single
#' delay. Without either, the delays [delay_parameter_draws()] records on
#' `data` are used.
#'
#' @inheritParams add_summaries
#'
#' @returns A `tibble` of delays, as returned by [epidist_delays()].
#'
#' @keywords internal
.resolve_delays <- function(data, family = NULL) {
  if (inherits(family, "brmsfit")) {
    return(epidist_delays(family))
  }
  if (!is.null(family)) {
    return(.single_delay(.delay_family(.validate_family(family))))
  }
  recorded <- attr(data, "epidist_delays")
  if (!is.null(recorded)) {
    return(recorded)
  }
  return(cli_abort(c(
    "Could not work out the delay distribution family of {.arg data}.",
    i = "Grouping verbs drop the family {.fn delay_parameter_draws} records,
         so pass it with the {.arg family} argument, as {.code family = fit}."
  )))
}
