test_that("once() calls a function once for each set of arguments", {
  calls <- new.env()
  double <- once(function(x) {
    assign(paste0("x", x), TRUE, envir = calls)
    if (exists("seen", envir = calls)) {
      stop("called again", call. = FALSE)
    }
    return(2 * x)
  })
  expect_identical(double(2), 4)
  assign("seen", TRUE, envir = calls)
  expect_identical(double(2), 4)
  expect_error(double(3), "called again")
  expect_setequal(ls(calls), c("seen", "x2", "x3"))
})

test_that("once() keeps a model built with the C++ header apart", {
  compile <- once(function(model_code) {
    return(Sys.getenv("PKG_CXXFLAGS"))
  })
  withr::local_envvar(PKG_CXXFLAGS = "")
  expect_identical(compile("model {}"), "")
  withr::local_envvar(PKG_CXXFLAGS = "-include header.hpp")
  expect_identical(compile("model {}"), "-include header.hpp")
})
