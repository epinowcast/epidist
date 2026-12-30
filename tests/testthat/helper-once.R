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
