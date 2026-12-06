# Primary event distributions.
#
# Each entry describes one distribution from `primarycensored`. Adding a new
# one here is all that is needed for both models, provided `primarycensored`
# implements it in `primary_lpdf()` and provides an R density and sampler
# that share their parameter names.
#
# Distributional parameters are prefixed `p` and named after the parameter
# they set, so a bounded normal would use `pmu` and `psigma`, avoiding a clash
# with the delay distribution's own parameters.

#' Supported primary event distributions
#'
#' @returns A named list, one entry per distribution. Each entry gives the
#'  `primarycensored` `id` used to dispatch in Stan, the `dpars` it adds to the
#'  family, their `links` and `bounds`, the R density `ddist` and sampler
#'  `rdist` used in post-processing, and the `args` of those two functions that
#'  the `dpars` supply.
#'
#' @keywords internal
.primary_registry <- function() {
  return(list(
    uniform = list(
      id = 1L,
      dpars = character(0),
      links = character(0),
      bounds = list(),
      ddist = stats::dunif,
      rdist = stats::runif,
      args = character(0)
    ),
    expgrowth = list(
      id = 2L,
      dpars = "pgrowth",
      links = "identity",
      bounds = list(list(lb = NA, ub = NA)),
      ddist = primarycensored::dexpgrowth,
      rdist = primarycensored::rexpgrowth,
      args = "r"
    )
  ))
}

#' Names of the supported primary event distributions
#'
#' @returns A character vector, with the default first.
#'
#' @keywords internal
.primary_choices <- function() {
  return(names(.primary_registry()))
}

#' Look up a primary event distribution
#'
#' @param primary The distribution name.
#'
#' @returns The registry entry for `primary`.
#'
#' @keywords internal
.primary_spec <- function(primary) {
  registry <- .primary_registry()
  primary <- match.arg(primary, names(registry))
  return(registry[[primary]])
}

#' The primary event distribution of an `epidist` object
#'
#' Absent for objects made before this was configurable, which were uniform.
#'
#' @param data An `epidist` data object.
#'
#' @returns The primary event distribution as a string.
#'
#' @keywords internal
.primary_dist <- function(data) {
  primary <- attr(data, "primary")
  if (is.null(primary)) {
    return("uniform")
  }
  return(primary)
}

#' Add the distributional parameters a primary event distribution needs
#'
#' Also records the distribution on the family so that the post-processing
#' functions built from it use the same one.
#'
#' @param family A `brms` family object.
#'
#' @param data An `epidist` data object.
#'
#' @returns The family with any primary event parameters added.
#'
#' @keywords internal
.add_primary_dpars <- function(family, data) {
  primary <- .primary_dist(data)
  spec <- .primary_spec(primary)
  family$primary <- primary
  if (length(spec$dpars) == 0) {
    return(family)
  }
  family <- .fill_other_links(family)
  family$dpars <- c(family$dpars, spec$dpars)
  family$other_links <- c(family$other_links, spec$links)
  family$other_bounds <- c(family$other_bounds, spec$bounds)
  return(family)
}

#' Give every distributional parameter after `mu` a link
#'
#' [brms::custom_family()] recycles a single link over every parameter, and
#' a family such as [brms::brmsfamily()]'s Gamma carries no link for its
#' other parameters, so a link appended for a further parameter would be
#' matched to the wrong one. The missing links are filled with the link of
#' `mu`, which is what the recycling gives.
#'
#' @param family A `brms` family object.
#'
#' @returns The family with one entry of `other_links` per parameter after
#'  `mu`.
#'
#' @keywords internal
.fill_other_links <- function(family) {
  other <- setdiff(family$dpars, "mu")
  links <- family$other_links
  if (length(links) < length(other)) {
    links <- c(links, rep(family$link, length(other) - length(links)))
  }
  family$other_links <- links
  return(family)
}

#' The primary event distribution of a family
#'
#' Families built outside [epidist_family()], and those made before this was
#' configurable, carry no primary event distribution and were uniform.
#'
#' @param family A `brms` family object.
#'
#' @returns The registry entry for the family's primary event distribution.
#'
#' @keywords internal
.primary_spec_from_family <- function(family) {
  primary <- family$primary
  if (is.null(primary)) {
    primary <- "uniform"
  }
  return(.primary_spec(primary))
}

#' The primary event distribution a fit was made with
#'
#' The post-processing functions are built from a family, which the caller may
#' supply directly rather than taking it from the fit. The fit itself is
#' authoritative, so prefer what it carries and fall back on the family.
#'
#' @param prep A `brms` prep object.
#'
#' @param spec The registry entry of the family the caller supplied.
#'
#' @returns A registry entry.
#'
#' @keywords internal
.primary_spec_from_prep <- function(prep, spec) {
  if (is.null(prep$family$primary)) {
    return(spec)
  }
  return(.primary_spec(prep$family$primary))
}

#' Primary event arguments for post-processing
#'
#' The post-processing functions read distributional parameters by name, so
#' without this a fit made with a non-uniform primary event would be
#' post-processed as though it were uniform.
#'
#' @param spec A registry entry, as returned by [.primary_spec()].
#'
#' @param prep A `brms` prep object.
#'
#' @param i The observation index.
#'
#' @param draw The posterior draw index, or `NULL` for all draws.
#'
#' @returns A named list of arguments for `spec$ddist` and `spec$rdist`.
#'
#' @keywords internal
.primary_args <- function(spec, prep, i, draw = NULL) {
  values <- lapply(spec$dpars, function(dpar) {
    value <- brms::get_dpar(prep, dpar, i = i)
    if (!is.null(draw)) {
      value <- value[[min(draw, length(value))]]
    }
    return(value)
  })
  names(values) <- spec$args
  return(values)
}

#' The primary event distribution arguments for Stan
#'
#' @param spec A registry entry, as returned by [.primary_spec()].
#'
#' @inheritParams epidist_primary_stancode
#'
#' @returns The distribution id and its parameters, as Stan code.
#'
#' @keywords internal
.primary_stancode_args <- function(spec, empty = "primary_params",
                                   index = NULL) {
  dpars <- spec$dpars
  if (length(dpars) == 0) {
    return(paste0(spec$id, ", ", empty))
  }
  if (!is.null(index)) {
    dpars <- paste0(dpars, "[", index, "]")
  }
  return(paste0(spec$id, ", {", toString(dpars), "}"))
}

#' Describe a primary event distribution
#'
#' @description
#' Returns what `epidist` uses to model a primary event distribution, as set
#' by the `primary` argument of the model constructors such as
#' [as_epidist_marginal_model()].
#' Packages that build their own models on `epidist` can use this to support
#' the same primary event distributions without coding them again.
#'
#' @param primary The primary event distribution, one of `"uniform"` or
#'  `"expgrowth"`.
#'
#' @returns A named list with elements:
#'  - `id`: the `primarycensored` id of the distribution in Stan.
#'  - `dpars`: the distributional parameters it adds to a family, such as
#'    `"pgrowth"`.
#'  - `links` and `bounds`: the link and bounds of each of `dpars`.
#'  - `ddist` and `rdist`: the R density and sampler, for
#'    [primarycensored::dpcens()] and [primarycensored::rpcens()].
#'  - `args`: the arguments of `ddist` and `rdist` that `dpars` supply.
#'
#' @family primary
#' @export
#' @examples
#' epidist_primary("expgrowth")
epidist_primary <- function(primary) {
  return(.primary_spec(primary))
}

#' Stan arguments of a primary event distribution
#'
#' @description
#' Returns the Stan code `epidist` passes to the `primarycensored` Stan
#' functions for a primary event distribution: its id, then its parameters.
#'
#' @inheritParams epidist_primary
#'
#' @param index The Stan index of each parameter, such as `"i"` to give
#'  `pgrowth[i]`, or `NULL`, the default, for none. Ignored when the
#'  distribution has no parameters, as for `"uniform"`.
#'
#' @param empty The Stan expression to pass when the distribution takes no
#'  parameters.
#'
#' @returns A string of Stan code.
#'
#' @family primary
#' @export
#' @examples
#' epidist_primary_stancode("uniform")
#' epidist_primary_stancode("expgrowth", index = "i")
epidist_primary_stancode <- function(primary, index = NULL,
                                     empty = "primary_params") {
  return(.primary_stancode_args(
    .primary_spec(primary),
    empty = empty, index = index
  ))
}
