# Using epidist to estimate delay between symptom onset and positive test for an Ebola outbreak in Sierra Leone

In this vignette, we use the `epidist` package to analyse line list data
from the 2014-2016 outbreak of Ebola in Sierra Leone ([World Health
Organization 2016](#ref-who_ebola_2014_2016)). These data were collated
by Fang et al. ([2016](#ref-fang2016transmission)). We provide the data
in the `epidist` package via
[`?sierra_leone_ebola_data`](https://epidist.epinowcast.org/dev/reference/sierra_leone_ebola_data.md).
In analysing this data, we demonstrate the following features of
`epidist`:

1.  Fitting district-sex stratified partially pooled delay distribution
    estimates with a lognormal delay distribution.
2.  Post-processing and plotting functionality using the integration of
    `brms` functionality with the
    [`tidybayes`](https://mjskay.github.io/tidybayes/) package.

The packages used in this article are:

Code

``` r

set.seed(123)

library(epidist)
library(brms)
library(dplyr)
library(ggplot2)
library(tidybayes) # nolint
library(patchwork) # nolint
library(cmdstanr) # nolint
```

For users new to `epidist`, before reading this article we recommend
beginning with the “[Getting started with
`epidist`](https://epidist.epinowcast.org/articles/epidist.html)”
vignette.

## 1 Using the cmdstanr backend

As the models explored in this vignette are relatively complex, we
recommend using the `cmdstanr` backend for fitting models as it is
typically more performant than the default `rstan` backend. To use the
`cmdstanr` backend, we first need to install CmdStan (see the README for
more details). We can check we have everything we need as follows:

Code

``` r

cmdstanr::cmdstan_version()
#> [1] "2.40.0"
```

## 2 Data preparation

We begin by loading the Ebola line list data:

Code

``` r

data("sierra_leone_ebola_data")
```

The data has 8358 rows, each corresponding to a unique case report ID
(`id`). The columns of the data are the, age, sex, the dates of Ebola
symptom onset and positive sample, and their district and chiefdom.

Code

``` r

head(sierra_leone_ebola_data)
#> # A tibble: 6 × 7
#>      id   age sex    date_of_symptom_onset date_of_sample_tested district
#>   <int> <dbl> <chr>  <date>                <date>                <chr>
#> 1     1    20 Female 2014-05-18            2014-05-23            Kailahun
#> 2     2    42 Female 2014-05-20            2014-05-25            Kailahun
#> 3     3    45 Female 2014-05-20            2014-05-25            Kailahun
#> 4     4    15 Female 2014-05-21            2014-05-26            Kailahun
#> 5     5    19 Female 2014-05-21            2014-05-26            Kailahun
#> 6     6    55 Female 2014-05-21            2014-05-26            Kailahun
#> # ℹ 1 more variable: chiefdom <chr>

fraction <- 5
ndistrict <- length(unique(sierra_leone_ebola_data$district))
```

Figure [2.1](#fig:ebola-outbreak) shows the symptom onset and sample
testing windows of each case in each district, drawn with
[`plot_events()`](https://epidist.epinowcast.org/dev/reference/plot_events.md).
(In this figure, we draw one in every 5 cases in order to avoid
overplotting.) We can see that the start time and course of the epidemic
varies across districts.

Click to expand for code to prepare outbreak plot

Code

``` r

ebola_linelist <- sierra_leone_ebola_data |>
  filter(!is.na(date_of_symptom_onset), !is.na(date_of_sample_tested)) |>
  as_epidist_linelist_data(
    pdate_lwr = "date_of_symptom_onset",
    sdate_lwr = "date_of_sample_tested"
  )

p_outbreak <- ebola_linelist |>
  plot_events(by = "district", n = nrow(ebola_linelist) / fraction) +
  facet_wrap(district ~ ., ncol = 2) +
  labs(x = "") +
  theme(legend.position = "none")
```

Code

``` r

p_outbreak
```

![Primary and secondary event windows for one in every 5 cases, over the
14 districts of Sierra Leone.](figures/ebola-ebola-outbreak-1.png)

Figure 2.1: Primary and secondary event windows for one in every 5
cases, over the 14 districts of Sierra Leone.

## 3 Fitting sex-district stratified delay distributions

To understand the delay between time of symptom onset and time of sample
testing, we fit a range of statistical models using the `epidist`
package. In some models, we vary the parameters of the delay
distribution by sex or by district. For the lognormal delay distribution
these parameters are the mean and standard deviation of the underlying
normal distribution. That is, \\\mu\\ and \\\sigma\\ such that when \\x
\sim \mathcal{N}(\mu, \sigma)\\ then \\\exp(x)\\ has a lognormal
distribution.

### 3.1 Data preparation

To prepare the data, we begin by selecting the relevant columns:

Code

``` r

obs_cens <- select(
  sierra_leone_ebola_data,
  id, date_of_symptom_onset, date_of_sample_tested, age, sex, district
)

head(obs_cens)
#> # A tibble: 6 × 6
#>      id date_of_symptom_onset date_of_sample_tested   age sex    district
#>   <int> <date>                <date>                <dbl> <chr>  <chr>
#> 1     1 2014-05-18            2014-05-23               20 Female Kailahun
#> 2     2 2014-05-20            2014-05-25               42 Female Kailahun
#> 3     3 2014-05-20            2014-05-25               45 Female Kailahun
#> 4     4 2014-05-21            2014-05-26               15 Female Kailahun
#> 5     5 2014-05-21            2014-05-26               19 Female Kailahun
#> 6     6 2014-05-21            2014-05-26               55 Female Kailahun
```

For the time being, we filter the data to only complete cases (i.e. rows
of the data which have no missing values[^1]).

Code

``` r

n <- nrow(obs_cens)
obs_cens <- obs_cens[complete.cases(obs_cens), ]
n_complete <- nrow(obs_cens)
```

To simulate being in the middle of an outbreak we will filter the data
to only include cases up to the 31st of January 2015. **The marginal
model used in this is adjusting for truncation. To check it is working
try filtering instead for the `date_of_symptom_onset` and rerunning.**

Code

``` r

obs_cens_trunc <- filter(
  obs_cens,
  date_of_sample_tested <= as.Date("2015-01-31")
)
```

We prepare the data for use with the `epidist` package by converting the
data to an `epidist_linelist_data` object:

Code

``` r

linelist_data <- as_epidist_linelist_data(
  obs_cens_trunc,
  pdate_lwr = "date_of_symptom_onset",
  sdate_lwr = "date_of_sample_tested"
)
```

In this call to
[`as_epidist_linelist_data()`](https://epidist.epinowcast.org/dev/reference/as_epidist_linelist_data.md)
it has made some assumptions about the data. First, because we did not
supply upper bounds for the primary and secondary events (`pdate_upr`
and `sdate_upr`), it has assumed that the upper bounds are one day after
the lower bounds. Second, because we also did not supply an observation
time column (`obs_date`), it has assumed that the observation time is
the maximum of the secondary event upper bounds.

### 3.2 Model fitting

To prepare the data for use with the marginal model, we define the data
as being a `epidist_marginal_model` model object:

Code

``` r

obs_prep <- as_epidist_marginal_model(linelist_data, obs_time_threshold = 1)
head(obs_prep)
#> # A tibble: 6 × 22
#>   ptime_lwr ptime_upr stime_lwr stime_upr obs_time    id pdate_lwr  sdate_lwr
#>       <dbl>     <dbl>     <dbl>     <dbl>    <dbl> <int> <date>     <date>
#> 1         0         1         5         6      259     1 2014-05-18 2014-05-23
#> 2         2         3         7         8      259     2 2014-05-20 2014-05-25
#> 3         2         3         7         8      259     3 2014-05-20 2014-05-25
#> 4         3         4         8         9      259     4 2014-05-21 2014-05-26
#> 5         3         4         8         9      259     5 2014-05-21 2014-05-26
#> 6         3         4         8         9      259     6 2014-05-21 2014-05-26
#> # ℹ 14 more variables: age <dbl>, sex <chr>, district <chr>, pdate_upr <date>,
#> #   sdate_upr <date>, obs_date <date>, pwindow <dbl>, swindow <dbl>,
#> #   relative_obs_time <dbl>, orig_relative_obs_time <dbl>, delay_lwr <dbl>,
#> #   delay_upr <dbl>, n <dbl>, delay_min <dbl>
```

Now we are ready to fit the marginal model. Note that here we set
`obs_time_threshold` to 1 rather than the default of 2 because we are
confident that our data contains the maximum observable delay. If we
were not then the default or higher values would be sensible. **Try out
other models using
[`as_epidist_latent_model()`](https://epidist.epinowcast.org/dev/reference/as_epidist_latent_model.md)
for the latent model (another approach to adjusting for truncation and
censoring) and
[`as_epidist_naive_model()`](https://epidist.epinowcast.org/dev/reference/as_epidist_naive_model.md)
for a naive model that doesn’t account for truncation or censoring.**

#### 3.2.1 Intercept-only model

We start by fitting a single lognormal distribution to the data. This
model assumes that a single distribution describes all delays in the
data, regardless of the case’s location, sex, or any other covariates.
To do this, we set `formula = mu ~ 1` to place an model with only an
intercept parameter (i.e. `~ 1` in R formula syntax) on the `mu`
parameter of the lognormal distribution specified using
`family = lognormal()`. (Note that the lognormal distribution has two
distributional parameters `mu` and `sigma`. As a model is not explicitly
placed on `sigma`, a constant model `sigma ~ 1` is assumed.)

Code

``` r

fit <- epidist(
  data = obs_prep,
  formula = mu ~ 1,
  family = lognormal(),
  algorithm = "sampling",
  chains = 2,
  cores = 2,
  refresh = ifelse(interactive(), 250, 0),
  seed = 1,
  backend = "cmdstanr"
)
#> Running MCMC with 2 parallel chains...
#> Chain 1 finished in 10.1 seconds.
#> Chain 2 finished in 10.8 seconds.
#>
#> Both chains finished successfully.
#> Mean chain execution time: 10.4 seconds.
#> Total execution time: 10.9 seconds.
```

The `fit` object is a
[`brmsfit`](https://paulbuerkner.com/brms/reference/brmsfit-class.html)
object, and has the associated range of methods. See
`methods(class = "brmsfit")` for more details. For example, we may use
[`summary()`](https://rdrr.io/r/base/summary.html) to view information
about the fitted model, including posterior estimates for the regression
coefficients:

Code

``` r

summary(fit)
#>  Family: marginal_lognormal
#>   Links: mu = identity; sigma = log
#> Formula: delay_lwr | weights(n) + vreal(relative_obs_time, pwindow, swindow, delay_upr, delay_min) ~ 1
#>          sigma ~ 1
#>    Data: transformed_data (Number of observations: 380)
#>   Draws: 2 chains, each with iter = 2000; warmup = 1000; thin = 1;
#>          total post-warmup draws = 2000
#>
#> Regression Coefficients:
#>                 Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
#> Intercept           1.65      0.01     1.64     1.67 1.00     2039      994
#> sigma_Intercept    -0.56      0.01    -0.58    -0.54 1.00     1755     1216
#>
#> Draws were sampled using sample(hmc). For each parameter, Bulk_ESS
#> and Tail_ESS are effective sample size measures, and Rhat is the potential
#> scale reduction factor on split chains (at convergence, Rhat = 1).
```

#### 3.2.2 Sex-stratified model

To fit a model which varies the parameters of the fitted lognormal
distribution, `mu` and `sigma`, by sex we alter the `formula`
specification to include fixed effects for sex `~ 1 + sex` as follows:

Code

``` r

fit_sex <- epidist(
  data = obs_prep,
  formula = bf(mu ~ 1 + sex, sigma ~ 1 + sex),
  family = lognormal(),
  algorithm = "sampling",
  chains = 2,
  cores = 2,
  refresh = ifelse(interactive(), 250, 0),
  seed = 1,
  backend = "cmdstanr"
)
#> Running MCMC with 2 parallel chains...
#> Chain 1 finished in 20.7 seconds.
#> Chain 2 finished in 21.3 seconds.
#>
#> Both chains finished successfully.
#> Mean chain execution time: 21.0 seconds.
#> Total execution time: 21.4 seconds.
```

A summary of the model shows that males tend to have longer delays (the
posterior mean of `sexMale` is 0.04) and greater delay variation (the
posterior mean of `sigma_sexMale` is 0.02). For the `sexMale` effect,
the 95% credible interval is greater than zero, whereas for the
`sigma_sexMale` effect the 95% credible interval includes zero. It is
important to note that the estimates represent an average of the
observed data, and individual delays between men and women vary
significantly.

Code

``` r

summary(fit_sex)
#>  Family: marginal_lognormal
#>   Links: mu = identity; sigma = log
#> Formula: delay_lwr | weights(n) + vreal(relative_obs_time, pwindow, swindow, delay_upr, delay_min) ~ sex
#>          sigma ~ 1 + sex
#>    Data: transformed_data (Number of observations: 584)
#>   Draws: 2 chains, each with iter = 2000; warmup = 1000; thin = 1;
#>          total post-warmup draws = 2000
#>
#> Regression Coefficients:
#>                 Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
#> Intercept           1.63      0.01     1.61     1.65 1.00     1854     1306
#> sigma_Intercept    -0.57      0.01    -0.60    -0.55 1.00     2412     1600
#> sexMale             0.04      0.01     0.01     0.07 1.00     1932     1492
#> sigma_sexMale       0.02      0.02    -0.02     0.06 1.00     2162     1381
#>
#> Draws were sampled using sample(hmc). For each parameter, Bulk_ESS
#> and Tail_ESS are effective sample size measures, and Rhat is the potential
#> scale reduction factor on split chains (at convergence, Rhat = 1).
```

#### 3.2.3 Sex-district stratified model

Finally, we will fit a model which also varies by district. To do this,
we will use district level random effects, assumed to be drawn from a
shared normal distribution, within the model for both the `mu` and
`sigma` parameters. These random effects are specified by including
`(1 | district)` in the formulas:

Code

``` r

fit_sex_district <- epidist(
  data = obs_prep,
  formula = bf(
    mu ~ 1 + sex + (1 | district),
    sigma ~ 1 + sex + (1 | district)
  ),
  family = lognormal(),
  algorithm = "sampling",
  chains = 2,
  cores = 2,
  iter = 1000,
  refresh = ifelse(interactive(), 250, 0),
  seed = 1,
  backend = "cmdstanr"
)
#> Running MCMC with 2 parallel chains...
#> Chain 2 finished in 277.5 seconds.
#> Chain 1 finished in 290.3 seconds.
#>
#> Both chains finished successfully.
#> Mean chain execution time: 283.9 seconds.
#> Total execution time: 290.4 seconds.
```

**As this is a longer running model (~ 2 minutes) we have reduced the
number of iterations but for real world use cases this may not be
sufficient.**

For this model, along with looking at the
[`summary()`](https://rdrr.io/r/base/summary.html), we may also use the
[`brms::ranef()`](https://rdrr.io/pkg/nlme/man/random.effects.html)
function to look at the estimates of the random effects:

Code

``` r

summary(fit_sex_district)
#>  Family: marginal_lognormal
#>   Links: mu = identity; sigma = log
#> Formula: delay_lwr | weights(n) + vreal(relative_obs_time, pwindow, swindow, delay_upr, delay_min) ~ sex + (1 | district)
#>          sigma ~ 1 + sex + (1 | district)
#>    Data: transformed_data (Number of observations: 1296)
#>   Draws: 2 chains, each with iter = 1000; warmup = 500; thin = 1;
#>          total post-warmup draws = 1000
#>
#> Multilevel Hyperparameters:
#> ~district (Number of levels: 14)
#>                     Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
#> sd(Intercept)           0.16      0.04     0.10     0.26 1.00      287      334
#> sd(sigma_Intercept)     0.20      0.06     0.13     0.33 1.01      240      272
#>
#> Regression Coefficients:
#>                 Estimate Est.Error l-95% CI u-95% CI Rhat Bulk_ESS Tail_ESS
#> Intercept           1.62      0.05     1.52     1.73 1.01      208      252
#> sigma_Intercept    -0.67      0.06    -0.79    -0.57 1.00      276      422
#> sexMale             0.04      0.01     0.02     0.07 1.00     1137      815
#> sigma_sexMale       0.02      0.02    -0.02     0.06 1.00     1263      740
#>
#> Draws were sampled using sample(hmc). For each parameter, Bulk_ESS
#> and Tail_ESS are effective sample size measures, and Rhat is the potential
#> scale reduction factor on split chains (at convergence, Rhat = 1).
ranef(fit_sex_district)
#> $district
#> , , Intercept
#>
#>                   Estimate  Est.Error        Q2.5       Q97.5
#> Bo             0.000435444 0.06088348 -0.12109725  0.12635936
#> Bombali        0.262122333 0.04915757  0.16805341  0.36590605
#> Bonthe        -0.013865147 0.12806424 -0.26301306  0.23648732
#> Kailahun       0.002682374 0.05018158 -0.10031848  0.10947034
#> Kambia        -0.054130240 0.06372515 -0.17344768  0.07256130
#> Kenema        -0.245227482 0.05472105 -0.35593124 -0.13998063
#> Koinadugu      0.187057348 0.07632733  0.04417153  0.34253770
#> Kono          -0.074462344 0.05739603 -0.19233176  0.03456067
#> Moyamba       -0.003316082 0.06370969 -0.12734753  0.12231912
#> Port Loko      0.150994597 0.05053845  0.05218008  0.25942854
#> Pujehun       -0.055873026 0.10047000 -0.27009790  0.13345330
#> Tonkolili      0.086589128 0.05174677 -0.01528469  0.19444957
#> Western Rural -0.016885602 0.05120606 -0.12052515  0.08448223
#> Western Urban -0.147029751 0.05010690 -0.24866998 -0.04389046
#>
#> , , sigma_Intercept
#>
#>                  Estimate  Est.Error        Q2.5       Q97.5
#> Bo             0.19412086 0.06990837  0.06386706  0.33324983
#> Bombali       -0.22214341 0.06022252 -0.33515052 -0.09472961
#> Bonthe        -0.13405741 0.22985842 -0.64071694  0.26990765
#> Kailahun      -0.33102714 0.06576007 -0.46486520 -0.20290811
#> Kambia         0.06324221 0.08003570 -0.08845973  0.22560241
#> Kenema         0.11758957 0.06771467 -0.01445888  0.25304239
#> Koinadugu      0.07518738 0.09710327 -0.11411968  0.27680653
#> Kono           0.03815476 0.07323576 -0.10218529  0.18312958
#> Moyamba        0.10316130 0.07612212 -0.03859924  0.25632108
#> Port Loko     -0.01927734 0.06139071 -0.14042812  0.10660412
#> Pujehun       -0.08194636 0.13992196 -0.34211119  0.21606928
#> Tonkolili     -0.14760382 0.06368617 -0.26851921 -0.02566868
#> Western Rural  0.07667745 0.06055470 -0.03324185  0.19790787
#> Western Urban  0.27500923 0.05989511  0.16312849  0.39995647
```

### 3.3 Posterior expectations

To go further than summaries of the fitted model, we recommend using the
`tidybayes` package. For example, to obtain the posterior expectation of
the delay distribution, under no censoring or truncation, we may use
[`epidist_newdata()`](https://epidist.epinowcast.org/dev/reference/epidist_newdata.md)
in combination with the
[`tidybayes::add_epred_draws()`](https://mjskay.github.io/tidybayes/reference/add_predicted_draws.html)
function.
[`epidist_newdata()`](https://epidist.epinowcast.org/dev/reference/epidist_newdata.md)
expands the variables we give it into a grid and adds the response and
observation process variables the model uses, which saves us knowing the
column names the marginal model expects. Its defaults are no censoring
and no truncation. The
[`tidybayes::add_epred_draws()`](https://mjskay.github.io/tidybayes/reference/add_predicted_draws.html)
function uses the
[`epidist_gen_posterior_predict()`](https://epidist.epinowcast.org/dev/reference/epidist_gen_posterior_predict.md)
function to generate a posterior prediction function for the
[`lognormal()`](https://paulbuerkner.com/brms/reference/brmsfamily.html)
distribution.

In Figure [3.1](#fig:epred) we show the posterior expectation of the
delay distribution for each of the three fitted models. Figure
[3.1](#fig:epred)B illustrates the higher mean of men as compared with
women.

Click to expand for code to the posterior expectation plots

Code

``` r

expectation_draws <- obs_prep |>
  epidist_newdata() |>
  add_epred_draws(fit, dpar = TRUE)

epred_base_figure <- expectation_draws |>
  ggplot(aes(x = .epred)) +
  stat_halfeye() +
  labs(x = "", y = "", title = "Intercept-only", tag = "A") +
  theme_minimal()

expectation_draws_sex <- obs_prep |>
  epidist_newdata(sex) |>
  add_epred_draws(fit_sex, dpar = TRUE)

epred_sex_figure <- expectation_draws_sex |>
  ggplot(aes(x = .epred, y = sex)) +
  stat_halfeye() +
  labs(x = "", y = "", title = "Sex-stratified", tag = "B") +
  theme_minimal()

expectation_draws_sex_district <- obs_prep |>
  epidist_newdata(sex, district) |>
  add_epred_draws(fit_sex_district, dpar = TRUE)

epred_sex_district_figure <- expectation_draws_sex_district |>
  ggplot(aes(x = .epred, y = district)) +
  stat_pointinterval() +
  facet_grid(. ~ sex) +
  labs(
    x = "Posterior expectation of the delay", y = "",
    title = "Sex-district-stratified", tag = "C"
  ) +
  scale_y_discrete(limits = rev) +
  theme_minimal()
```

Code

``` r

epred_base_figure / epred_sex_figure / epred_sex_district_figure +
  plot_layout(heights = c(1, 1.5, 2.5))
```

![The fitted posterior expectations of the delay distribution for each
model.](figures/ebola-epred-1.png)

Figure 3.1: The fitted posterior expectations of the delay distribution
for each model.

### 3.4 Linear predictor posteriors

The `tidybayes` package also allows users to generate draws of the
linear predictors for all distributional parameters using
[`tidybayes::add_linpred_draws()`](https://mjskay.github.io/tidybayes/reference/add_predicted_draws.html).
For example, for the `mu` parameter in the sex-district stratified model
(Figure [3.2](#fig:linpred-sex-district)):

Click to expand for code to prepare linear predictor plot

Code

``` r

linpred_draws_sex_district <- obs_prep |>
  epidist_newdata(sex, district) |>
  add_linpred_draws(fit_sex_district, dpar = TRUE)

p_linpred_sex_district <- linpred_draws_sex_district |>
  ggplot(aes(x = mu, y = district)) +
  stat_pointinterval() +
  facet_grid(. ~ sex) +
  labs(x = "Posterior of the mu linear predictor", y = "") +
  scale_y_discrete(limits = rev) +
  theme_minimal()
```

Code

``` r

p_linpred_sex_district
```

![The posterior distribution of the linear predictor of mu parameter
within the sex-district stratified model. The posterior expectations in
Section 3.3 are a function of both the mu linear predictor posterior
distribution and sigma linear predictor posterior
distribution.](figures/ebola-linpred-sex-district-1.png)

Figure 3.2: The posterior distribution of the linear predictor of `mu`
parameter within the sex-district stratified model. The posterior
expectations in Section [3.3](#posterior-expectation) are a function of
both the `mu` linear predictor posterior distribution and `sigma` linear
predictor posterior distribution.

### 3.5 Delay posterior distributions

Posterior predictions of the delay distribution are an important output
of an analysis with the `epidist` package. In this section, we
demonstrate how to produce either a discrete probability mass function
representation, or continuous probability density function
representation of the delay distribution.

#### 3.5.1 Discrete probability mass function

To generate a discrete probability mass function (PMF) we predict the
delay distribution that would be observed with daily censoring and no
right truncation. To do this, we set each of `pwindow` and `swindow` to
1 for daily censoring, and leave `relative_obs_time` at its default of
`Inf` for no right truncation. Figure [3.3](#fig:pmf) shows the result,
where the few delays greater than 30 are omitted from the figure.

Click to expand for code to prepare PMF plots

Code

``` r

draws_pmf <- obs_prep |>
  epidist_newdata(pwindow = 1, swindow = 1) |>
  add_predicted_draws(fit, ndraws = 1000)

pmf_base_figure <- ggplot(draws_pmf, aes(x = .prediction)) +
  geom_bar(aes(y = after_stat(count / sum(count)))) +
  labs(x = "", y = "", title = "Intercept-only", tag = "A") +
  scale_x_continuous(limits = c(0, 30)) +
  theme_minimal()

draws_sex_pmf <- obs_prep |>
  epidist_newdata(sex, pwindow = 1, swindow = 1) |>
  add_predicted_draws(fit_sex, ndraws = 1000)

pmf_sex_figure <- draws_sex_pmf |>
  ggplot(aes(x = .prediction)) +
  geom_bar(aes(y = after_stat(
    count / ave(count, PANEL, FUN = sum)
  ))) +
  labs(x = "", y = "", title = "Sex-stratified", tag = "B") +
  facet_grid(. ~ sex) +
  scale_x_continuous(limits = c(0, 30)) +
  theme_minimal()

draws_sex_district_pmf <- obs_prep |>
  epidist_newdata(sex, district, pwindow = 1, swindow = 1) |>
  add_predicted_draws(fit_sex_district, ndraws = 1000)

pmf_sex_district_figure <- draws_sex_district_pmf |>
  mutate(
    district = case_when(
      district == "Port Loko" ~ "Port\nLoko",
      district == "Western Rural" ~ "Western\nRural",
      district == "Western Urban" ~ "Western\nUrban",
      .default = district
    )
  ) |>
  ggplot(aes(x = .prediction)) +
  geom_bar(aes(y = after_stat(count / ave(count, PANEL, FUN = sum)))) +
  labs(
    x = "PMF with daily censoring and no truncation", y = "",
    title = "Sex-district-stratified", tag = "C"
  ) +
  facet_grid(district ~ sex) +
  scale_x_continuous(limits = c(0, 30)) +
  theme_minimal()
```

Code

``` r

pmf_base_figure / pmf_sex_figure / pmf_sex_district_figure +
  plot_layout(heights = c(1, 1.5, 5.5))
```

![Posterior predictions of the discrete probability mass function for
each of the fitted models.](figures/ebola-pmf-1.png)

Figure 3.3: Posterior predictions of the discrete probability mass
function for each of the fitted models.

#### 3.5.2 Continuous probability density function

The posterior predictive distribution under no truncation and no
censoring. That is to produce continuous delay times (Figure
[3.4](#fig:pdf)):

Click to expand for code to prepare PDF plots

Code

``` r

draws_pdf <- obs_prep |>
  epidist_newdata() |>
  add_predicted_draws(fit, ndraws = 1000)

pdf_base_figure <- ggplot(draws_pdf, aes(x = .prediction)) +
  geom_density() +
  labs(x = "", y = "", title = "Intercept-only", tag = "A") +
  scale_x_continuous(limits = c(0, 30)) +
  theme_minimal()

draws_sex_pdf <- obs_prep |>
  epidist_newdata(sex) |>
  add_predicted_draws(fit_sex, ndraws = 1000)

pdf_sex_figure <- draws_sex_pdf |>
  ggplot(aes(x = .prediction)) +
  geom_density() +
  labs(x = "", y = "", title = "Sex-stratified", tag = "B") +
  facet_grid(. ~ sex) +
  scale_x_continuous(limits = c(0, 30)) +
  theme_minimal()

draws_sex_district_pdf <- obs_prep |>
  epidist_newdata(sex, district) |>
  add_predicted_draws(fit_sex_district, ndraws = 1000)

pdf_sex_district_figure <- draws_sex_district_pdf |>
  mutate(
    district = case_when(
      district == "Port Loko" ~ "Port\nLoko",
      district == "Western Rural" ~ "Western\nRural",
      district == "Western Urban" ~ "Western\nUrban",
      .default = district
    )
  ) |>
  ggplot(aes(x = .prediction)) +
  geom_density() +
  labs(
    x = "PDF with no censoring and no truncation", y = "",
    title = "Sex-district-stratified", tag = "C"
  ) +
  facet_grid(district ~ sex) +
  scale_x_continuous(limits = c(0, 30)) +
  theme_minimal()
```

Code

``` r

pdf_base_figure / pdf_sex_figure / pdf_sex_district_figure +
  plot_layout(heights = c(1, 1.5, 5.5))
```

![Posterior predictions of the continuous probability density function
for each of the fitted models.](figures/ebola-pdf-1.png)

Figure 3.4: Posterior predictions of the continuous probability density
function for each of the fitted models.

## 4 Conclusion

In this vignette, we demonstrate how the `epidist` package can be used
to fit delay distribution models. These models can be stratified by
covariates such as sex and district using fixed and random effects.
Post-processing and prediction with fitted models is possible using the
`tidybayes` package. We illustrate generating posterior expectations,
the posteriors of linear predictors, as well as discrete and continuous
representations of the delay distribution.

### References

Fang, Li-Qun, Yang Yang, Jia-Fu Jiang, et al. 2016. “Transmission
Dynamics of Ebola Virus Disease and Intervention Effectiveness in Sierra
Leone.” *Proceedings of the National Academy of Sciences* 113 (16):
4488–93.

World Health Organization. 2016. *Ebola Outbreak 2014-2016 - West
Africa*.
<https://www.who.int/emergencies/situations/ebola-outbreak-2014-2016-West-Africa>.

[^1]: An extension is needed to allow for missing data in the model -
    please open issue if this would be useful for you.
