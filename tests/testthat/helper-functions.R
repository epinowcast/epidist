on_ci <- function() {
  return(isTRUE(as.logical(Sys.getenv("CI"))))
}

not_on_cran <- function() {
  return(identical(Sys.getenv("NOT_CRAN"), "true"))
}

# `fits_available` is set in setup.R, which builds the shared model fits.
# It is looked up from the calling test, because under `devtools::test()` the
# helpers are not evaluated where setup.R assigns it.
skip_if_no_fits <- function() {
  if (isTRUE(get0("fits_available", envir = parent.frame()))) {
    return(invisible(TRUE))
  }
  return(testthat::skip("the shared model fits were not built"))
}

skip_on_local <- function() {
  if (on_ci()) {
    return(invisible(TRUE))
  }
  return(testthat::skip("Not on CI"))
}

as_string_formula <- function(formula) {
  form <- deparse1(formula, collapse = " ")
  form <- gsub("\\s+", " ", form, perl = FALSE)
  return(form)
}

extract_normal_parameters_brms <- function(prior) {
  pattern <- "normal\\(([^,]+), ([^\\)]+)\\)" # nolint
  matched <- regmatches(prior, regexec(pattern, prior))
  prior_mean <- as.numeric(matched[[1]][2])
  prior_sd <- as.numeric(matched[[1]][3])
  return(list(mean = prior_mean, sd = prior_sd))
}

# Study labels for the lockstep fixtures of setup.R, namespaced by the fixture
# that owns them. The fixtures are bound into one object, so a label used by
# two of them merges two distinct studies into one and quietly changes what
# the lockstep tests compare.
lockstep_studies <- function(fixture, labels) {
  return(paste(fixture, labels, sep = "_"))
}

# Check the lockstep fixtures before they are bound. Each must be named, must
# carry only labels from its own namespace, and must share no label with
# another, so that a fixture added on a branch fails here rather than merging
# cleanly into a silent collision.
check_lockstep_studies <- function(fixtures) {
  tags <- names(fixtures)
  if (is.null(tags) || !all(nzchar(tags))) {
    return(cli::cli_abort("Every lockstep fixture must be named."))
  }
  studies <- lapply(fixtures, function(fixture) {
    return(unique(as.character(fixture$study)))
  })
  foreign <- unlist(
    Map(function(name, study) {
      return(study[!startsWith(study, paste0(name, "_"))])
    }, tags, studies),
    use.names = FALSE
  )
  if (length(foreign) > 0) {
    return(cli::cli_abort(c(
      "Every lockstep study label must name the fixture it belongs to.",
      x = "Outside its own fixture: {.val {foreign}}."
    )))
  }
  used <- unlist(studies, use.names = FALSE)
  shared <- unique(used[duplicated(used)])
  if (length(shared) > 0) {
    return(cli::cli_abort(c(
      "Every lockstep study label must be used by one fixture only.",
      x = "Shared between fixtures: {.val {shared}}."
    )))
  }
  return(unname(fixtures))
}

# Keep what `fun` returns, so that it is called once for each set of
# arguments. setup.R uses it to compile each Stan model once in a test run.
#
# `rstan_options(auto_write = TRUE)` also keeps compiled models, but it often
# compiles one again in the session that wrote it, to avoid a crash.
#
# `PKG_CXXFLAGS` names the primarycensored C++ header that epidist() compiles
# with, so a model built with the header is kept apart from the same code built
# without it.
once <- function(fun) {
  force(fun)
  kept <- new.env()
  kept$calls <- list()
  return(function(...) {
    key <- list(list(...), Sys.getenv("PKG_CXXFLAGS"))
    for (call in kept$calls) {
      if (identical(call$key, key)) {
        return(call$value)
      }
    }
    value <- fun(...)
    kept$calls <- c(kept$calls, list(list(key = key, value = value)))
    return(value)
  })
}
