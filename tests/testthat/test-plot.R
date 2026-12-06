test_that("plot_events returns a ggplot with the event windows", {
  skip_if_not_installed("ggplot2")
  p <- plot_events(sim_obs)
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
  expect_length(p$layers, 2)
  expect_s3_class(p$layers[[1]]$geom, "GeomSegment")
  expect_s3_class(p$layers[[2]]$geom, "GeomSegment")
  # The default draws every case up to the limit, in primary event order
  expect_identical(nrow(p$data), min(nrow(sim_obs), 200L))
  expect_false(is.unsorted(p$data$primary_lwr))
  expect_identical(p$labels$x, "Event time")
  expect_identical(p$labels$colour, "Event")
})

test_that("plot_events limits the number of cases drawn", {
  skip_if_not_installed("ggplot2")
  p <- plot_events(sim_obs, n = 50)
  expect_identical(nrow(p$data), 50L)
  # The cases kept are spread evenly over the primary event order
  expect_identical(p$data$case[1], 1L)
  expect_identical(p$data$case[50], nrow(sim_obs))
  expect_identical(nrow(p$layers[[2]]$data), 100L)
  p_all <- plot_events(sim_obs, n = Inf)
  expect_identical(nrow(p_all$data), nrow(sim_obs))
})

test_that("plot_events adds an observation time line and a grouping colour", {
  skip_if_not_installed("ggplot2")
  p <- plot_events(sim_obs_sex, obs_time = 20, by = "sex")
  expect_no_error(ggplot2::ggplot_build(p))
  expect_length(p$layers, 3)
  expect_s3_class(p$layers[[3]]$geom, "GeomVline")
  expect_identical(p$layers[[3]]$data$xintercept, 20)
  expect_identical(p$labels$colour, "sex")
  expect_s3_class(p$layers[[2]]$data$sex, "factor")
})

test_that("plot_events uses dates when the data has them", {
  skip_if_not_installed("ggplot2")
  linelist <- suppressMessages(as_epidist_linelist_data(
    sierra_leone_ebola_data,
    pdate_lwr = "date_of_symptom_onset",
    sdate_lwr = "date_of_sample_tested"
  ))
  p <- plot_events(linelist, obs_time = as.Date("2014-10-01"), n = 20)
  expect_s3_class(p, "ggplot")
  expect_s3_class(p$data$primary_lwr, "Date")
  expect_identical(p$labels$x, "Event date")
  expect_error(plot_events(linelist, obs_time = 10), "must be a date")
})

test_that("plot_events errors on bad input", {
  skip_if_not_installed("ggplot2")
  expect_error(plot_events(data.frame(x = 1)), "epidist_linelist_data")
  expect_error(plot_events(sim_obs, by = "missing"), "missing")
  expect_error(plot_events(sim_obs, by = 1), "string")
  expect_error(plot_events(sim_obs, n = 0), "not >= 1")
  expect_error(plot_events(sim_obs, obs_time = "a"), "obs_time")
})

test_that("plot_events uses the package theme and palette", {
  skip_if_not_installed("ggplot2")
  p <- plot_events(sim_obs)
  expect_identical(p$theme$legend.position, "bottom")
  expect_identical(
    unname(p$scales$get_scales("colour")$palette(2))[1:2],
    epidist_palette()[1:2]
  )
  # A stratum with more levels than the palette falls back to viridis
  many <- sim_obs
  many$group <- factor(seq_len(nrow(many)) %% 10)
  p_many <- plot_events(many, by = "group")
  expect_length(unique(p_many$scales$get_scales("colour")$palette(10)), 10)
  expect_no_error(ggplot2::ggplot_build(p_many))
})

test_that("plot functions error when ggplot2 is not installed", {
  with_mocked_bindings(
    requireNamespace = function(...) FALSE,
    .package = "base",
    {
      expect_error(.check_ggplot2(), "ggplot2.*needed to plot")
      expect_error(plot_events(sim_obs), "install.packages")
    }
  )
  expect_null(.check_ggplot2())
})

# Draws of a lognormal delay with an optional second stratum, built as
# delay_parameter_draws() builds them
fake_delay_draws <- function(n = 100, strata = FALSE) {
  withr::local_seed(1)
  draws <- tibble::tibble(
    .row = 1L,
    .draw = seq_len(n),
    mu = rnorm(n, 1.8, 0.05),
    sigma = exp(rnorm(n, log(0.5), 0.05))
  )
  vars <- NULL
  if (strata) {
    draws <- dplyr::bind_rows(
      dplyr::mutate(draws, sex = 0),
      dplyr::mutate(draws, sex = 1, .row = 2L, mu = mu + 0.3)
    )
    vars <- "sex"
  }
  draws <- dplyr::group_by(draws, dplyr::across(dplyr::all_of(c(vars, ".row"))))
  delays <- .single_delay(.delay_family(brms::lognormal()))
  return(.new_delay_draws(draws, delays, vars))
}

test_that("plot.epidist_delay_draws plots the parameter posteriors", {
  skip_if_not_installed("ggplot2")
  draws <- fake_delay_draws()
  p <- plot(draws)
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
  expect_length(p$layers, 1)
  expect_s3_class(p$layers[[1]]$geom, "GeomDensity")
  expect_s3_class(p$facet, "FacetWrap")
  expect_identical(levels(p$data$parameter), c("mu", "sigma"))
  expect_identical(nrow(p$data), 200L)
  # Summary columns are plotted too, and pars picks columns
  summaries <- add_summaries(draws, probs = 0.5)
  expect_identical(
    levels(plot(summaries)$data$parameter),
    c("mu", "sigma", "mean", "sd", "q50")
  )
  p_mean <- plot(summaries, pars = "mean")
  expect_identical(levels(p_mean$data$parameter), "mean")
  expect_identical(plot(draws), ggplot2::autoplot(draws))
})

test_that("plot.epidist_delay_draws marks true values", {
  skip_if_not_installed("ggplot2")
  draws <- fake_delay_draws()
  p <- plot(draws, true_values = c(mu = 1.8, sigma = 0.5))
  expect_no_error(ggplot2::ggplot_build(p))
  expect_length(p$layers, 2)
  expect_s3_class(p$layers[[2]]$geom, "GeomVline")
  expect_identical(p$layers[[2]]$data$value, c(1.8, 0.5))
  expect_identical(as.character(p$layers[[2]]$data$parameter), c("mu", "sigma"))
  expect_error(plot(draws, true_values = c(mean = 7)), "mean")
  expect_error(plot(draws, true_values = c(1.8, 0.5)), "names")
})

test_that("plot.epidist_delay_draws colours the strata", {
  skip_if_not_installed("ggplot2")
  draws <- fake_delay_draws(strata = TRUE)
  p <- plot(draws)
  expect_no_error(ggplot2::ggplot_build(p))
  expect_identical(levels(p$data$.stratum), c("0", "1"))
  expect_true("sex" %in% names(p$data))
  expect_identical(p$labels$fill, "sex")
  # Draws with several rows but no recorded variables use .row
  attr(draws, "epidist_vars") <- NULL
  expect_identical(plot(draws)$labels$fill, ".row")
  # by overrides the recorded variables
  p_by <- plot(draws, by = c("sex", ".row"))
  expect_identical(levels(p_by$data$.stratum), c("0, 1", "1, 2"))
  expect_identical(p_by$labels$fill, "sex, .row")
  expect_error(plot(draws, by = "missing"), "missing")
  # A single stratum has no legend, as nothing is mapped to the fill
  expect_null(plot(fake_delay_draws())$layers[[1]]$mapping$fill)
})

test_that("plot.epidist_delay_draws plots the delay distribution", {
  skip_if_not_installed("ggplot2")
  draws <- fake_delay_draws()
  p <- plot(draws, type = "delay")
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
  expect_length(p$layers, 2)
  expect_s3_class(p$layers[[1]]$geom, "GeomRibbon")
  expect_s3_class(p$layers[[2]]$geom, "GeomLine")
  expect_identical(p$labels$x, "Delay")
  expect_identical(nrow(p$data), 101L)
  expect_identical(min(p$data$delay), 0)
  expect_true(all(p$data$lower <= p$data$density))
  expect_true(all(p$data$density <= p$data$upper))
  # The median density is that of a lognormal and integrates to about one
  step <- diff(p$data$delay[1:2])
  expect_equal(sum(p$data$density) * step, 1, tolerance = 0.02)
  expect_equal(
    max(p$data$delay),
    stats::median(stats::qlnorm(0.99, draws$mu, draws$sigma)),
    tolerance = 1e-8
  )
  p_max <- plot(draws, type = "delay", max_delay = 10)
  expect_identical(max(p_max$data$delay), 10)
})

test_that("plot.epidist_delay_draws plots the delay distribution of a gengamma", { # nolint: line_length_linter.
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("flexsurv")
  set.seed(1)
  n <- 100
  draws <- tibble::tibble(
    .row = 1L,
    .draw = seq_len(n),
    mu = rnorm(n, 1.8, 0.05),
    sigma = exp(rnorm(n, log(0.6), 0.05)),
    Q = exp(rnorm(n, log(0.9), 0.05))
  )
  draws <- dplyr::group_by(draws, .row)
  delays <- .single_delay(.delay_family(gengamma()))
  draws <- .new_delay_draws(draws, delays, NULL)
  p <- plot(draws, type = "delay")
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
  expect_identical(nrow(p$data), 101L)
  expect_true(all(is.finite(p$data$density)))
  # The closed form density is used rather than the simulated fallback
  step <- diff(p$data$delay[1:2])
  expect_equal(sum(p$data$density) * step, 1, tolerance = 0.02)
  expect_equal(
    max(p$data$delay),
    stats::median(flexsurv::qgengamma(
      0.99,
      mu = draws$mu, sigma = draws$sigma, Q = draws$Q
    )),
    tolerance = 1e-8
  )
})

test_that("plot.epidist_delay_draws draws the delay distribution per draw", {
  skip_if_not_installed("ggplot2")
  draws <- fake_delay_draws(strata = TRUE)
  p <- plot(draws, type = "delay", ndraws = 10)
  expect_no_error(ggplot2::ggplot_build(p))
  expect_length(p$layers, 1)
  expect_s3_class(p$layers[[1]]$geom, "GeomLine")
  expect_identical(nrow(p$data), as.integer(2 * 10 * 101))
  expect_length(unique(p$data$.draw[p$data$.stratum == "0"]), 10)
  expect_length(unique(p$data$.draw[p$data$.stratum == "1"]), 10)
  expect_identical(levels(p$data$.stratum), c("0", "1"))
  expect_identical(p$labels$colour, "sex")
  # Asking for more draws than there are plots them all
  p_all <- plot(draws, type = "delay", ndraws = 500)
  expect_length(unique(p_all$data$.draw), 100)
})

test_that("plot.epidist_delay_draws draws one line per row of the draws", {
  skip_if_not_installed("ggplot2")
  # Two rows of newdata share the draw numbers, so lines are grouped by row
  draws <- fake_delay_draws(strata = TRUE)
  attr(draws, "epidist_vars") <- NULL
  p <- plot(draws, type = "delay", by = "sex", ndraws = 10)
  expect_no_error(ggplot2::ggplot_build(p))
  expect_length(unique(p$data$.line), 20L)
  expect_identical(as.vector(table(p$data$.line)), rep(101L, 20L))
  # Each line covers the delay grid once, so it is drawn left to right
  line <- p$data[p$data$.line == p$data$.line[1], ]
  expect_false(is.unsorted(line$delay))
})

test_that("plot.epidist_delay_draws simulates for a family with no density", {
  skip_if_not_installed("ggplot2")
  withr::local_seed(1)
  draws <- .new_delay_draws(
    data.frame(mu = rnorm(20, 5, 0.1)),
    .single_delay(.delay_family(brms::brmsfamily("exponential")))
  )
  p <- plot(draws, type = "delay")
  expect_s3_class(p, "ggplot")
  expect_identical(nrow(p$data), 101L)
  expect_true(all(p$data$density >= 0))
  # The exponential density is largest at short delays
  expect_gt(p$data$density[2], p$data$density[101])
  # The default max_delay is the posterior median of the per-draw 99%
  # quantile, as documented, not the pooled 99% quantile across all draws
  expect_equal(
    max(p$data$delay),
    stats::median(stats::qexp(0.99, rate = 1 / draws$mu)),
    tolerance = 0.05
  )
})

test_that("plot.epidist_delay_draws takes the family from its argument", {
  skip_if_not_installed("ggplot2")
  draws <- fake_delay_draws()
  attr(draws, "epidist_delays") <- NULL
  expect_error(plot(draws), "Could not work out")
  expect_s3_class(plot(draws, family = "lognormal"), "ggplot")
  expect_error(
    plot(draws, type = "delay", family = "gamma"),
    "missing distributional parameters"
  )
})

test_that("plot.epidist_delay_draws errors on bad arguments", {
  skip_if_not_installed("ggplot2")
  draws <- fake_delay_draws()
  expect_error(plot(draws, type = "bogus"), "parameters.*delay")
  expect_error(plot(draws, pars = "missing"), "missing")
  expect_error(plot(draws, type = "delay", probs = 0.5), "length 2")
  expect_error(plot(draws, type = "delay", probs = c(0.9, 0.1)), "sorted")
  expect_error(plot(draws, type = "delay", ndraws = 0), ">= 1")
  expect_error(plot(draws, type = "delay", max_delay = -1), "not >= 0")
})

test_that("plot.epidist_delay_draws colours the delay density by stratum", {
  skip_if_not_installed("ggplot2")
  draws <- fake_delay_draws(strata = TRUE)
  p <- plot(draws, type = "delay")
  expect_no_error(ggplot2::ggplot_build(p))
  expect_length(p$layers, 2)
  expect_s3_class(p$layers[[1]]$geom, "GeomRibbon")
  expect_s3_class(p$layers[[2]]$geom, "GeomLine")
  expect_identical(nrow(p$data), 202L)
  expect_identical(levels(p$data$.stratum), c("0", "1"))
  expect_identical(p$labels$colour, "sex")
  expect_identical(p$labels$fill, "sex")
  expect_true(all(p$data$lower <= p$data$density))
  expect_true(all(p$data$density <= p$data$upper))
  # Both strata share the delay grid and the second has longer delays
  expect_identical(p$data$delay[p$data$sex == 0], p$data$delay[p$data$sex == 1])
  peak <- function(sex) {
    stratum <- p$data[p$data$sex == sex, ]
    return(stratum$delay[which.max(stratum$density)])
  }
  expect_lt(peak(0), peak(1))
})

test_that("plot.epidist_delay_draws draws one line per draw of one stratum", {
  skip_if_not_installed("ggplot2")
  draws <- fake_delay_draws()
  p <- plot(draws, type = "delay", ndraws = 10)
  expect_no_error(ggplot2::ggplot_build(p))
  expect_length(p$layers, 1)
  expect_s3_class(p$layers[[1]]$geom, "GeomLine")
  expect_identical(nrow(p$data), 1010L)
  expect_length(unique(p$data$.draw), 10)
  expect_true(all(p$data$.draw %in% draws$.draw))
  expect_identical(levels(p$data$.stratum), "all")
  expect_null(p$labels$colour)
  expect_false("lower" %in% names(p$data))
})

test_that("plot.epidist_delay_draws uses the gamma and Weibull densities", {
  skip_if_not_installed("ggplot2")
  # Identical draws make the median density the density of the family
  draws <- data.frame(mu = rep(6, 5), shape = rep(2, 5))
  gamma_draws <- .new_delay_draws(
    draws,
    .single_delay(.delay_family(brms::brmsfamily("gamma")))
  )
  p <- plot(gamma_draws, type = "delay")
  expect_s3_class(p, "ggplot")
  expect_identical(nrow(p$data), 101L)
  expect_identical(
    p$data$density,
    stats::dgamma(p$data$delay, shape = 2, rate = 2 / 6)
  )
  expect_equal(
    max(p$data$delay),
    stats::qgamma(0.99, shape = 2, rate = 2 / 6),
    tolerance = 1e-8
  )
  weibull_draws <- .new_delay_draws(
    draws,
    .single_delay(.delay_family(brms::weibull()))
  )
  p <- plot(weibull_draws, type = "delay")
  expect_s3_class(p, "ggplot")
  scale <- 6 / gamma(1 + 1 / 2)
  expect_identical(
    p$data$density,
    stats::dweibull(p$data$delay, shape = 2, scale = scale)
  )
  expect_equal(
    max(p$data$delay),
    stats::qweibull(0.99, shape = 2, scale = scale),
    tolerance = 1e-8
  )
})

test_that("plot.epidist_delay_draws errors when no parameter can be plotted", {
  skip_if_not_installed("ggplot2")
  draws <- .new_delay_draws(
    data.frame(.draw = 1:10, x = rnorm(10)),
    .single_delay(.delay_family(brms::lognormal()))
  )
  expect_error(plot(draws), "none of the parameters")
  expect_error(plot(draws), "lognormal")
  expect_error(plot(draws), "mu")
  expect_s3_class(plot(draws, pars = "x"), "ggplot")
})

test_that("plot.epidist_delay_draws uses the package theme and palette", {
  skip_if_not_installed("ggplot2")
  draws <- fake_delay_draws(strata = TRUE)
  for (p in list(plot(draws), plot(draws, type = "delay"))) {
    expect_identical(p$theme$legend.position, "bottom")
    expect_identical(
      unname(p$scales$get_scales("colour")$palette(2))[1:2],
      epidist_palette()[1:2]
    )
  }
  expect_identical(plot(fake_delay_draws())$theme$legend.position, "bottom")
})

test_that("the package theme, palette and colour scale are exported", {
  skip_if_not_installed("ggplot2")
  expect_length(epidist_palette(), 8)
  expect_identical(epidist_palette()[1:2], c("#56B4E9", "#009E73"))
  expect_identical(theme_epidist()$legend.position, "bottom")
  scale <- scale_colour_epidist()
  expect_identical(scale$aesthetics, c("colour", "fill"))
  expect_identical(unname(scale$palette(3)), epidist_palette()[1:3])
  # More levels than the palette holds fall back to viridis
  expect_length(unique(scale$palette(10)), 10)
  expect_identical(
    scale_colour_epidist(aesthetics = "colour")$aesthetics,
    "colour"
  )
  expect_identical(scale_color_epidist, scale_colour_epidist)
})

test_that("plot.epidist_delay_draws draws each named delay in its own panel", {
  skip_if_not_installed("ggplot2")
  withr::local_seed(1)
  delays <- .new_delays(
    c("onset to report", "onset to death"),
    list(
      .delay_family(brms::lognormal()),
      .delay_family(brms::brmsfamily("gamma"))
    ),
    list(c("mu", "sigma"), c("mu2", "shape2"))
  )
  draws <- tibble::tibble(
    .row = 1L,
    .chain = 1L,
    .iteration = 1:50,
    .draw = 1:50,
    mu = rnorm(50, 1.8, 0.05),
    sigma = exp(rnorm(50, log(0.5), 0.05)),
    mu2 = rnorm(50, 10, 0.5),
    shape2 = exp(rnorm(50, log(3), 0.05))
  )
  draws <- .new_delay_draws(.split_delays(draws, delays), delays) |>
    add_summaries()
  p <- plot(draws)
  built <- ggplot2::ggplot_build(p)
  panels <- unique(built$layout$layout[c("delay_name", "parameter")])
  expect_identical(nrow(panels), 8L)
  expect_false(any(
    panels$delay_name == "onset to report" & panels$parameter == "shape"
  ))
  d <- plot(draws, type = "delay")
  expect_setequal(
    as.character(unique(d$data$delay_name)),
    c("onset to report", "onset to death")
  )
  expect_no_error(ggplot2::ggplot_build(d))
  lines <- plot(draws, type = "delay", ndraws = 5)
  expect_no_error(ggplot2::ggplot_build(lines))
})
