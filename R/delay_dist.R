#' The distribution functions of a delay family
#'
#' Maps a delay distribution family to the R functions of its distribution
#' and to the native arguments of those functions. `brms` and `epidist`
#' describe a family by its distributional parameters, such as `mu` and
#' `sigma` for the lognormal. The R functions, such as [stats::dlnorm()],
#' take their own arguments, such as `meanlog` and `sdlog`. The log
#' likelihood, the posterior predictions and the summaries `epidist` gives
#' all use this mapping.
#'
#' @details
#' Methods are provided for the lognormal, gamma, Weibull and exponential
#' families of `brms`, and for [gengamma()]. `brms` gives `mu` as the mean of
#' the gamma, Weibull and exponential families and as the mean of the log
#' delay for the lognormal.
#'
#' The generic dispatches on the class of `family`. A family that is not
#' already classed by its name, such as `"lognormal"` or
#' [brms::lognormal()], is resolved to its name and dispatched on that.
#' Another package can add a method for a family of its own by classing the
#' family with its name and defining `epidist_delay_dist.<name>()`.
#'
#' @param family A model fit with [epidist()], a `brms` family, an `epidist`
#'  family such as [gengamma()], or the name of one.
#'
#' @param ... Additional arguments passed to methods.
#'
#' @returns A list with:
#'  - `dpars`: the distributional parameters of the family, in order.
#'  - `dist`: the name of the distribution function, such as `"plnorm"`, as
#'    `primarycensored` names it.
#'  - `d`, `p`, `q` and `r`: the density, distribution, quantile and random
#'    generation functions.
#'  - `native`: a function of a named list of the distributional parameters
#'    returning the named list of arguments `d`, `p`, `q` and `r` take.
#'  - `from_moments`: a function of the `mean` and standard deviation `sd` of
#'    the delay returning the named list of distributional parameters with
#'    that mean and standard deviation, or `NULL` when there is none.
#'
#' @family family
#' @export
#' @examples
#' spec <- epidist_delay_dist("lognormal")
#' args <- spec$native(list(mu = 1.5, sigma = 0.4))
#' do.call(spec$d, c(list(c(1, 5, 10)), args))
#'
#' # The lognormal with a mean of 5 and a standard deviation of 2
#' dpars <- spec$from_moments(mean = 5, sd = 2)
#' do.call(spec$r, c(list(3), spec$native(dpars)))
epidist_delay_dist <- function(family, ...) {
  UseMethod("epidist_delay_dist")
}

#' @rdname epidist_delay_dist
#' @export
epidist_delay_dist.default <- function(family, ...) {
  name <- .resolve_delay_family(NULL, family)$name
  if (inherits(family, name)) {
    cli_abort(
      "{.fn epidist_delay_dist} has no method for the {.val {name}} family."
    )
  }
  return(epidist_delay_dist(structure(list(), class = name), ...))
}

#' @rdname epidist_delay_dist
#' @export
epidist_delay_dist.lognormal <- function(family, ...) {
  return(.delay_dist(
    dpars = c("mu", "sigma"),
    dist = "lnorm",
    native = function(d) {
      return(list(meanlog = d$mu, sdlog = d$sigma))
    },
    from_moments = function(mean, sd) {
      log_sd <- sqrt(log(1 + (sd / mean)^2))
      return(list(mu = log(mean) - log_sd^2 / 2, sigma = log_sd))
    }
  ))
}

#' @rdname epidist_delay_dist
#' @export
epidist_delay_dist.gamma <- function(family, ...) {
  return(.delay_dist(
    dpars = c("mu", "shape"),
    dist = "gamma",
    native = function(d) {
      return(list(shape = d$shape, scale = d$mu / d$shape))
    },
    from_moments = function(mean, sd) {
      return(list(mu = mean, shape = (mean / sd)^2))
    }
  ))
}

#' @rdname epidist_delay_dist
#' @export
epidist_delay_dist.weibull <- function(family, ...) {
  return(.delay_dist(
    dpars = c("mu", "shape"),
    dist = "weibull",
    native = function(d) {
      return(list(shape = d$shape, scale = d$mu / gamma(1 + 1 / d$shape)))
    },
    from_moments = function(mean, sd) {
      # The coefficient of variation depends on the shape alone
      shape <- vapply(sd / mean, function(cv) {
        return(stats::uniroot(
          function(k) {
            return(sqrt(gamma(1 + 2 / k) / gamma(1 + 1 / k)^2 - 1) - cv)
          },
          c(0.02, 500),
          tol = 1e-10
        )$root)
      }, numeric(1))
      return(list(mu = mean, shape = shape))
    }
  ))
}

#' @rdname epidist_delay_dist
#' @export
epidist_delay_dist.exponential <- function(family, ...) {
  return(.delay_dist(
    dpars = "mu",
    dist = "exp",
    native = function(d) {
      return(list(rate = 1 / d$mu))
    },
    from_moments = function(mean, sd) {
      return(list(mu = mean))
    }
  ))
}

#' @rdname epidist_delay_dist
#' @export
epidist_delay_dist.gengamma <- function(family, ...) {
  .require_flexsurv()
  return(.delay_dist(
    dpars = c("mu", "sigma", "Q"),
    dist = "gengamma.orig",
    native = function(d) {
      return(.gengamma_stacy(d$mu, d$sigma, d$Q))
    },
    from_moments = NULL
  ))
}

#' Build the distribution functions of a delay family
#'
#' @param dpars The distributional parameters of the family.
#'
#' @param dist The name of the distribution without its `d`, `p`, `q` or `r`
#'  prefix, such as `"lnorm"`.
#'
#' @param native,from_moments As returned by [epidist_delay_dist()].
#'
#' @inherit epidist_delay_dist return
#'
#' @keywords internal
.delay_dist <- function(dpars, dist, native, from_moments) {
  pname <- paste0("p", dist)
  return(list(
    dpars = dpars,
    dist = pname,
    d = .ddist(pname),
    p = .pdist(pname),
    q = .qdist(pname),
    r = .dist_fn(pname, "r"),
    native = native,
    from_moments = from_moments
  ))
}
