# Frequently asked questions and tips

Here we provide tips for working with the `epidist` package, and answers
to frequently asked questions. If you have a question about using the
package, please create an
[issue](https://github.com/epinowcast/epidist/issues). We will endeavour
to respond promptly!

Click to expand for code to reproduce the examples in this vignette

Code

``` r

library(epidist)
library(brms)
library(dplyr)
library(ggplot2)
library(scales)

set.seed(1)

# Define different parameters for each location
meanlog_0 <- 1.6
sdlog_0 <- 0.4
meanlog_1 <- 2.1
sdlog_1 <- 0.6

obs_time <- 25
sample_size <- 200

# Create base data with location assignments
base_data <- simulate_gillespie(seed = 101)
base_data$location <- rbinom(n = nrow(base_data), size = 1, prob = 0.5)

# Simulate a delay from each primary event, with different parameters in
# each location
obs <- bind_rows(
  base_data |>
    filter(location == 0) |>
    simulate_secondary(meanlog = meanlog_0, sdlog = sdlog_0),
  base_data |>
    filter(location == 1) |>
    simulate_secondary(meanlog = meanlog_1, sdlog = sdlog_1)
)

# Floor the event times to daily reporting windows, drop the cases not yet
# observed at obs_time, and take a sample
obs_cens_trunc_samp <- obs |>
  simulate_dates(obs_time = obs_time) |>
  filter(.data$sdate_upr <= .data$obs_date) |>
  slice_sample(n = sample_size, replace = FALSE)

linelist_data <- as_epidist_linelist_data(obs_cens_trunc_samp)
data <- as_epidist_marginal_model(linelist_data)

fit <- epidist(
  data,
  formula = mu ~ 1,
  seed = 1,
  chains = 2,
  cores = 2,
  refresh = ifelse(interactive(), 250, 0),
  iter = 1000,
  backend = "cmdstanr"
)

fit_location <- epidist(
  data,
  formula = bf(mu ~ location, sigma ~ location),
  seed = 1,
  chains = 2,
  cores = 2,
  refresh = ifelse(interactive(), 250, 0),
  iter = 1000,
  backend = "cmdstanr"
)
```

### Working with posterior samples

The output of a call to `epidist` is compatible with typical Stan
workflows. We recommend use of the
[`posterior`](https://mc-stan.org/posterior/) package for working with
samples.

#### Getting a `data.frame` of posterior samples

The function
[`posterior::as_draws_df()`](https://mc-stan.org/posterior/reference/draws_df.html)
may be used to obtain a dataframe of MCMC draws for specified
parameters.

Code

``` r

library(posterior)
draws <- as_draws_df(fit, variable = c("Intercept", "Intercept_sigma"))
head(draws)
```

    ## # A draws_df: 6 iterations, 1 chains, and 2 variables
    ##   Intercept Intercept_sigma
    ## 1       1.8           -0.54
    ## 2       1.8           -0.60
    ## 3       1.8           -0.61
    ## 4       1.7           -0.65
    ## 5       1.8           -0.45
    ## 6       1.9           -0.52
    ## # ... hidden reserved variables {'.chain', '.iteration', '.draw'}

#### Using random variables (`rvars`) for uncertainty propagation

The `posterior` package also provides the `rvar` class for working with
posterior samples as random variables. This approach allows you to
perform mathematical operations directly with posterior distributions
while propagating uncertainty.

Code

``` r

library(posterior)
# Convert model parameters to rvars
rv <- as_draws_rvars(fit_location)

# Look at the intercept in rvar form
rv$b_Intercept
```

    ## rvar<500,2>[1] mean ± sd:
    ## [1] 1.6 ± 0.063

Code

``` r

# Calculate the mean delay (on natural scale) for each location
mean_delay_loc0 <- exp(rv$b_Intercept + 0.5 * exp(rv$b_sigma_Intercept)^2)
mean_delay_loc1 <- exp(rv$b_Intercept +
  rv$b_location + 0.5 * (exp(rv$b_sigma_Intercept + rv$b_sigma_location))^2)

# Summarize the distributions
summary(mean_delay_loc0)
```

    ## # A tibble: 1 × 10
    ##   variable         mean median    sd   mad    q5   q95  rhat ess_bulk ess_tail
    ##   <chr>           <dbl>  <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>    <dbl>    <dbl>
    ## 1 mean_delay_loc0  5.56   5.49 0.452 0.414  4.96  6.42 0.999     947.     595.

Code

``` r

summary(mean_delay_loc1)
```

    ## # A tibble: 1 × 10
    ##   variable         mean median    sd   mad    q5   q95  rhat ess_bulk ess_tail
    ##   <chr>           <dbl>  <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>    <dbl>    <dbl>
    ## 1 mean_delay_loc1  12.3   11.2  4.00  2.84  8.21  19.5  1.00     203.     388.

Code

``` r

# Calculate the difference between locations
delay_diff <- mean_delay_loc1 - mean_delay_loc0
delay_diff
```

    ## rvar<500,2>[1] mean ± sd:
    ## [1] 6.7 ± 4

For more details, see the [`posterior` package
documentation](https://mc-stan.org/posterior/articles/rvar.html).

### How can I assess whether sampling has converged?

The output of a call to `epidist` is compatible with typical Stan
workflows. We recommend use of the
[`bayesplot`](https://mc-stan.org/bayesplot/) package for sampling
diagnostic plots. For example, the function
[`bayesplot::mcmc_trace()`](https://mc-stan.org/bayesplot/reference/MCMC-traces.html)
can be used to produce traceplots for specified parameters.

Code

``` r

library(bayesplot)
mcmc_trace(fit, pars = c("Intercept", "Intercept_sigma"))
```

![plot of chunk unnamed-chunk-4](figures/faq-unnamed-chunk-4-1.png)

Figure 1: plot of chunk unnamed-chunk-4

We also provide a function
[`epidist_diagnostics()`](https://epidist.epinowcast.org/dev/reference/epidist_diagnostics.md)
which can be used to obtain common diagnostics used to assess the
quality of a fitted model.

Code

``` r

epidist_diagnostics(fit)
```

    ## # A tibble: 1 × 8
    ##    time samples max_rhat divergent_transitions per_divergent_transitions
    ##   <dbl>   <dbl>    <dbl>                 <dbl>                     <dbl>
    ## 1  1.57    1000     1.01                     0                         0
    ## # ℹ 3 more variables: max_treedepth <dbl>, no_at_max_treedepth <int>,
    ## #   per_at_max_treedepth <dbl>

### How can I perform posterior predictive checks?

Posterior predictive checks are a useful tool for assessing model fit by
comparing observed data to simulated data from the posterior predictive
distribution.
[`brms::pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html)
is a convenient function for this, but it does not automatically handle
the aggregated/weighted data structure used by `epidist` models. Because
[`brms::pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html)
ignores the `weights` argument when plotting observed data, passing
aggregated data directly will result in an incorrect comparison between
observed and predicted distributions.

To use
[`pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html)
correctly with aggregated data, you must first expand the data to an
individual-level format (one row per observation) using
[`tidyr::uncount()`](https://tidyr.tidyverse.org/reference/uncount.html).
Then, pass this expanded data to the `newdata` argument of
[`pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html).

Code

``` r

# Expand the aggregated data to individual-level data
# Note: We must ensure the weight column 'n' is present but set to 1
data_expanded <- data |>
  tidyr::uncount(weights = n) |>
  mutate(n = 1)
```

    ## Warning: ! Dropping the <epidist_marginal_model> class because the object no longer
    ##   meets its requirements:
    ## ✖ Assertion on 'names(data)' failed: Names must include the elements
    ##   {'delay_lwr','delay_upr','delay_min','relative_obs_time','pwindow','swindow','n'},
    ##   but is missing elements {'n'}.
    ## ℹ Use the matching `as_epidist_*()` function to recreate the object.

Code

``` r

# Run pp_check with the expanded data
pp_check(fit, newdata = data_expanded, ndraws = 100)
```

![plot of chunk unnamed-chunk-6](figures/faq-unnamed-chunk-6-1.png)

Figure 2: plot of chunk unnamed-chunk-6

For more advanced custom visualizations, you can also use
[`tidybayes::add_predicted_draws()`](https://mjskay.github.io/tidybayes/reference/add_predicted_draws.html)
as demonstrated in the [“Advanced features with Ebola
data”](https://epidist.epinowcast.org/articles/ebola.html) vignette.

### What is an observation in the meta model?

[`as_epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/as_epidist_meta_model.md)
fits the summaries a study computed from the same delays jointly, so one
row of the model data is a group of summaries rather than a single
reported value. This is the same situation as aggregated data, where one
row stands for many individual delays.
[`brms::log_lik()`](https://mc-stan.org/rstantools/reference/log_lik.html)
and [`loo::loo()`](https://mc-stan.org/loo/reference/loo.html) work at
the row level, so their values are per group, and
[`pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html)
needs the same care as described above. Predictions for summary rows are
the reported summary itself rather than a delay, so restrict
[`pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html) to
the individual level rows of a mixed fit.

### Can I compare fits of the marginal model with `loo()`?

Only when both fits group the data in the same way. The marginal and
naive models put identical delays in one row with their number, and
which delays are identical depends on the formula.
[`brms::log_lik()`](https://mc-stan.org/rstantools/reference/log_lik.html)
and [`loo::loo()`](https://mc-stan.org/loo/reference/loo.html) have one
value for each row, so a fit with `mu ~ 1` can have fewer values than a
fit to the same people with `mu ~ sex`.
[`loo::loo_compare()`](https://mc-stan.org/loo/reference/loo_compare.html)
then stops with an error. Fits with the same covariates have the same
rows, for example two fits that differ only in their delay family. Each
value then leaves out a whole row of people, so the estimates and
standard errors are about rows and not people. The latent model has one
row for each person.

### I’d like to run a simulation study

We recommend use of the [`purrr`](https://purrr.tidyverse.org/) package
for running many `epidist` models, for example as a part of a simulation
study. We particularly highlight two functions which might be useful:

1.  [`purrr::map()`](https://purrr.tidyverse.org/reference/map.html)
    (and other similar functions) for iterating over a list of inputs.
2.  [`purrr::safely()`](https://purrr.tidyverse.org/reference/safely.html)
    which ensures that the function called “always succeeds”. In other
    words, if there is an error it will be captured and output, rather
    than ending computation (and potentially disrupting a call to
    [`purrr::map()`](https://purrr.tidyverse.org/reference/map.html)).

For an example use of these functions, have a look at the
[`epidist-paper`](https://github.com/parksw3/epidist-paper) repository
containing the code for Park et al. ([2024](#ref-park2024estimating)).
(Note that in that codebase, we use `map` as a part of a
[`targets`](https://books.ropensci.org/targets/) pipeline.)

### How are the default priors for `epidist` chosen?

[`brms`](https://paulbuerkner.com/brms/) provides default priors for all
parameters. However, some of those priors do not make sense in the
context of our application. Instead, we used [prior predictive
checking](https://mc-stan.org/docs/stan-users-guide/posterior-predictive-checks.html)
to set `epidist`-specific default priors which produce epidemiological
delay distribution mean and standard deviation parameters in a
reasonable range.

For example, for the
[`brms::lognormal()`](https://paulbuerkner.com/brms/reference/brmsfamily.html)
latent individual model, we suggest the following prior distributions
for the `brms` `mu` and `sigma` intercept parameters:

Code

``` r

# Note that we export lognormal() as part of epidist hence no need for brms::
family <- lognormal()

epidist_family <- epidist_family(data, family)
epidist_formula <- epidist_formula(
  data,
  family = epidist_family,
  formula = mu ~ 1
)

# NULL here means no replacing priors from the user!
epidist_prior <- epidist_prior(
  data = data,
  family = family,
  formula = epidist_formula,
  prior = NULL
)

epidist_prior
```

    ##                 prior     class coef group resp  dpar nlpar lb ub tag  source
    ##    student_t(3, 5, 3) Intercept                                       default
    ##  student_t(3, 0, 2.5) Intercept                 sigma                 default

(Note that the functions
[`epidist_family()`](https://epidist.epinowcast.org/dev/reference/epidist_family.md)
and
[`epidist_prior()`](https://epidist.epinowcast.org/dev/reference/epidist_prior.md)
are mostly for internal use!)

Here are the distributions on the delay distribution mean and standard
deviation parameters that these prior distributions imply:

Code

``` r

set.seed(1)
fit_ppc <- epidist(
  data = data,
  formula = mu ~ 1,
  family = lognormal(),
  sample_prior = "only",
  seed = 1,
  backend = "cmdstanr"
)
```

Code

``` r

pred <- fit_ppc |>
  epidist_strata() |>
  add_delay_parameter_draws(fit_ppc) |>
  add_summaries()

plot(pred, pars = c("mean", "sd")) +
  scale_x_log10(labels = comma)
```

![plot of chunk unnamed-chunk-9](figures/faq-unnamed-chunk-9-1.png)

Figure 3: plot of chunk unnamed-chunk-9

Code

``` r

quantile(pred$mean, c(0.01, 0.1, 0.25, 0.5, 0.75, 0.9, 0.99))
```

    ##         1%        10%        25%        50%        75%        90%        99%
    ##  0.3400483  0.9114031  1.6538519  3.2141341  6.2451964 11.9516017 32.4257475

Code

``` r

quantile(pred$sd, c(0.01, 0.1, 0.25, 0.5, 0.75, 0.9, 0.99))
```

    ##         1%        10%        25%        50%        75%        90%        99%
    ##  0.1344237  0.3982016  0.8058521  1.6977989  3.7244817  7.9282268 34.9766735

### How can I assess how sensitive the fitted posterior distribution is to the prior distribution used?

We recommend use of the
[`priorsense`](https://github.com/stan-dev/priorsense) package
([Kallioinen et al. 2024](#ref-kallioinen2024detecting)) to check how
sensitive the posterior distribution is to perturbations of the prior
distribution and likelihood using power-scaling analysis:

Code

``` r

library(priorsense)
powerscale_plot_dens(fit, variable = c("Intercept", "Intercept_sigma")) +
  theme_minimal()
```

    ##

    ## ── Power-scaling sensitivity density plot: ──

    ##

    ## The plot shows posterior density depending on the degree of power-scaling
    ## (alpha). Overlapping lines indicate low sensitivity. Wider gaps between lines
    ## indicate greater sensitivity. Estimates with high Pareto k (dashed lines) may
    ## be inaccurate.

    ## Disable this help text with `help_text = FALSE` or
    ## `options(priorsense.plot_help_text = FALSE)`

![plot of chunk unnamed-chunk-10](figures/faq-unnamed-chunk-10-1.png)

Figure 4: plot of chunk unnamed-chunk-10

## What do the parameters in my model output correspond to?

The `epidist` package uses [`brms`](https://paulbuerkner.com/brms/) to
fit models. This means that the model output will include `brms`-style
names for parameters. Here, we provide a table giving the correspondence
between the distributional parameter names used in `brms` and those used
in standard R functions for some common likelihood families.

| Family | `brms` parameter | R parameter |
|----|----|----|
| [`lognormal()`](https://paulbuerkner.com/brms/reference/brmsfamily.html) | `mu` | `meanlog` |
| [`lognormal()`](https://paulbuerkner.com/brms/reference/brmsfamily.html) | `sigma` | `sdlog` |
| [`Gamma()`](https://rdrr.io/r/stats/family.html) | `mu` | `shape / scale` |
| [`Gamma()`](https://rdrr.io/r/stats/family.html) | `shape` | `shape` |
| [`weibull()`](https://paulbuerkner.com/brms/reference/brmsfamily.html) | `mu` | `scale * gamma(1 + 1 / shape)` |
| [`weibull()`](https://paulbuerkner.com/brms/reference/brmsfamily.html) | `shape` | `shape` |
| [`gengamma()`](https://epidist.epinowcast.org/dev/reference/gengamma.md) | `mu` | `mu` of [`flexsurv::dgengamma()`](https://chjackson.github.io/flexsurv/reference/GenGamma.html) |
| [`gengamma()`](https://epidist.epinowcast.org/dev/reference/gengamma.md) | `sigma` | `sigma` |
| [`gengamma()`](https://epidist.epinowcast.org/dev/reference/gengamma.md) | `Q` | `Q` |

Note that all families in `brms` are parameterised with some measure of
centrality `mu` as their first parameter. This parameter does not
necessarily correspond to the mean, hence the provision of a function
[`add_summaries()`](https://epidist.epinowcast.org/dev/reference/add_summaries.md)
within `epidist` to add columns containing the natural scale mean,
standard deviation and quantiles to a `data.frame` of draws.

## How can I generate predictions with my fitted `epidist` model?

It is possible to generate predictions manually by working with [samples
from the model
output](https://epidist.epinowcast.org/articles/faq.html#i-would-like-to-work-with-the-samples-output).
However this is tricky to do, and so where possible we recommend using
the [`tidybayes`](https://mjskay.github.io/tidybayes/) package. In
particular, following functions may be useful:

1.  [`tidybayes::add_epred_draws()`](https://mjskay.github.io/tidybayes/reference/add_predicted_draws.html)
    for predictions of the expected value of a delay.
2.  [`tidybayes::add_linpred_draws()`](https://mjskay.github.io/tidybayes/reference/add_predicted_draws.html)
    for predictions of the delay distributional parameter linear
    predictors.
3.  [`tidybayes::add_predicted_draws()`](https://mjskay.github.io/tidybayes/reference/add_predicted_draws.html)
    for predictions of the observed delay.

To see these functions demonstrated in a vignette, see [“Advanced
features with Ebola
data”](https://epidist.epinowcast.org/articles/ebola.html). As a short
example, to generate 4000 predictions (equal to the number of draws) of
the delay that would be observed with a double censored observation
process (in which the primary and secondary censoring windows are both
one) then:

Code

``` r

library(tidybayes)
draws_pmf <- tibble::tibble(
  relative_obs_time = Inf, pwindow = 1, swindow = 1, delay_upr = NA,
  delay_min = 0
) |>
  add_predicted_draws(fit)
```

    ## Warning: Found infinite values in the data, which may cause issues for Stan.

Code

``` r

ggplot(draws_pmf, aes(x = .prediction)) +
  geom_bar(aes(y = after_stat(count / sum(count)))) +
  labs(x = "Delay", y = "PMF") +
  scale_x_continuous(limits = c(0, 30)) +
  theme_minimal()
```

    ## Warning: Removed 2 rows containing non-finite outside the scale range
    ## (`stat_count()`).

![plot of chunk unnamed-chunk-11](figures/faq-unnamed-chunk-11-1.png)

Figure 5: plot of chunk unnamed-chunk-11

Importantly, this functionality is only available for `epidist` models
using `brms` families that have a `log_lik_censor` method implemented
internally in `brms`. If you are using another family, consider
[submitting a pull request](https://github.com/epinowcast/epidist/pulls)
to implement these methods!

### How can I use the `marginaleffects` package with my fitted `epidist` model?

The [`marginaleffects`](https://marginaleffects.com/) package provides
tools for computing and visualising marginal effects, contrasts, and
predictions from regression models. It works with `epidist` models
because they are built on top of `brms`.

For `epidist` models with covariates, you can use `marginaleffects` to:

- Compute average marginal effects
- Make comparisons between different covariate values
- Visualise model predictions across the range of covariates

Here’s a simple example using a model that includes location as a
covariate:

Code

``` r

library(marginaleffects)

# Compare outcomes between location categories (0 and 1)
avg_comparisons(
  fit_location,
  variables = list(location = c(0, 1))
)
```

    ## Warning: The training data could not be extracted reliably from the model object. Column types, factor levels, or values may have been coerced or altered. It is safer to use `set_modeldata(model, data)` to attach the training data explicitly. Original warning from `insight::get_data()`: Could not recover model data from environment. Please make sure your
    ##   data is available in your workspace.
    ##   Trying to retrieve data from the model frame now. Original warning from `insight::get_data()`: Following potential variables could not be found in the data: n) +
    ##   vreal(relative_obs_time, pwindow, swindow, delay_upr, delay_min This warning appears once per session.

    ##
    ##  Estimate 2.5 % 97.5 %
    ##      5.63  1.97   16.9
    ##
    ## Term: location
    ## Type: response
    ## Comparison: 1 - 0

For more details on the available functions and their use, see the
[`marginaleffects` documentation](https://marginaleffects.com/).

### How can I use the `cmdstanr` backend?

The `cmdstanr` backend is typically more performant than the default
`rstan` backend. To use the `cmdstanr` backend, we first need to install
CmdStan (see the README for more details). We can check we have
everything we need as follows:

Code

``` r

cmdstanr::cmdstan_version()
```

    ## [1] "2.40.0"

### References

Kallioinen, Noa, Topi Paananen, Paul-Christian Bürkner, and Aki Vehtari.
2024. “Detecting and Diagnosing Prior and Likelihood Sensitivity with
Power-Scaling.” *Statistics and Computing* 34 (1): 57.

Park, Sang Woo, Andrei R. Akhmetzhanov, Kelly Charniga, et al. 2024.
“Estimating Epidemiological Delay Distributions for Infectious
Diseases.” *medRxiv*, ahead of print.
<https://doi.org/10.1101/2024.01.12.24301247>.
