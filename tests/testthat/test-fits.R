test_that("the shared model fits are built on CI", {
  skip_on_cran()
  skip_on_local()
  # Without them, every test that needs a fit is skipped. setup.R prints why
  # the model did not compile.
  expect_true(fits_available)
})
