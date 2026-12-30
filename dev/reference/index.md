# Package index

## Data preparation

### Linelist data

Functions for preparing linelist data

- [`as_epidist_linelist_data()`](https://epidist.epinowcast.org/dev/reference/as_epidist_linelist_data.md)
  : Create an epidist_linelist_data object

- [`as_epidist_linelist_data(`*`<data.frame>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_linelist_data.data.frame.md)
  : Create an epidist_linelist_data object from a data frame with event
  dates

- [`as_epidist_linelist_data(`*`<default>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_linelist_data.default.md)
  : Create an epidist_linelist_data object from vectors of event times

- [`as_epidist_linelist_data(`*`<epidist_aggregate_data>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_linelist_data.epidist_aggregate_data.md)
  : Convert aggregate data to linelist format

- [`assert_epidist(`*`<epidist_linelist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/assert_epidist.epidist_linelist_data.md)
  :

  Assert validity of `epidist_linelist_data` objects

- [`is_epidist_linelist_data()`](https://epidist.epinowcast.org/dev/reference/is_epidist_linelist_data.md)
  :

  Check if data has the `epidist_linelist_data` class

- [`new_epidist_linelist_data()`](https://epidist.epinowcast.org/dev/reference/new_epidist_linelist_data.md)
  :

  Class constructor for `epidist_linelist_data` objects

### Aggregate data

Functions for preparing aggregate data

- [`as_epidist_aggregate_data()`](https://epidist.epinowcast.org/dev/reference/as_epidist_aggregate_data.md)
  : Create an epidist_aggregate_data object

- [`as_epidist_aggregate_data(`*`<data.frame>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_aggregate_data.data.frame.md)
  : Create an epidist_aggregate_data object from a data.frame

- [`as_epidist_aggregate_data(`*`<default>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_aggregate_data.default.md)
  : Create an epidist_aggregate_data object from vectors of event times

- [`as_epidist_aggregate_data(`*`<epidist_linelist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_aggregate_data.epidist_linelist_data.md)
  : Convert linelist data to aggregate format

- [`assert_epidist(`*`<epidist_aggregate_data>`*`)`](https://epidist.epinowcast.org/dev/reference/assert_epidist.epidist_aggregate_data.md)
  :

  Assert validity of `epidist_aggregate_data` objects

- [`is_epidist_aggregate_data()`](https://epidist.epinowcast.org/dev/reference/is_epidist_aggregate_data.md)
  :

  Check if data has the `epidist_aggregate_data` class

- [`new_epidist_aggregate_data()`](https://epidist.epinowcast.org/dev/reference/new_epidist_aggregate_data.md)
  :

  Class constructor for `epidist_aggregate_data` objects

### Class methods

Methods that keep modified objects in their `epidist` class

- [`` `[`( ``*`<epidist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_data.md)
  [`` `[<-`( ``*`<epidist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_data.md)
  [`` `[[<-`( ``*`<epidist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_data.md)
  [`` `$<-`( ``*`<epidist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_data.md)
  [`` `names<-`( ``*`<epidist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_data.md)
  [`rbind(`*`<epidist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_data.md)
  [`dplyr_reconstruct(`*`<epidist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_data.md)
  [`dplyr_row_slice(`*`<epidist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_data.md)
  [`dplyr_col_modify(`*`<epidist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_data.md)
  [`group_by(`*`<epidist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_data.md)
  [`ungroup(`*`<epidist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_data.md)
  :

  Keep `epidist` objects in their class

- [`is_epidist_data()`](https://epidist.epinowcast.org/dev/reference/is_epidist_data.md)
  :

  Check if data has the `epidist_data` class

### Estimates data

Functions for preparing published summary estimates

- [`as_epidist_estimates_data()`](https://epidist.epinowcast.org/dev/reference/as_epidist_estimates_data.md)
  :

  Create an `epidist_estimates_data` object

- [`as_epidist_estimates_data(`*`<data.frame>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_estimates_data.data.frame.md)
  :

  Create an `epidist_estimates_data` object from a data frame

- [`as_epidist_estimates_data(`*`<epidist_estimates_data>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_estimates_data.epidist_estimates_data.md)
  :

  Return an `epidist_estimates_data` object unchanged

- [`as_epidist_estimates_data(`*`<epidist_multivariate>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_estimates_data.epidist_multivariate.md)
  :

  Create an `epidist_estimates_data` object from a multivariate
  representation

- [`as_epidist_estimates_data(`*`<list>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_estimates_data.list.md)
  :

  Combine `epidist_estimates_data` objects from several studies

- [`assert_epidist(`*`<epidist_estimates_data>`*`)`](https://epidist.epinowcast.org/dev/reference/assert_epidist.epidist_estimates_data.md)
  :

  Assert validity of `epidist_estimates_data` objects

- [`epidist_estimates_epireview()`](https://epidist.epinowcast.org/dev/reference/epidist_estimates_epireview.md)
  :

  Report studies from an `epireview` parameter table

- [`epidist_estimates_parameters()`](https://epidist.epinowcast.org/dev/reference/epidist_estimates_parameters.md)
  : Report a study that published the parameters of a distribution it
  fitted

- [`epidist_estimates_summaries()`](https://epidist.epinowcast.org/dev/reference/epidist_estimates_summaries.md)
  : Report a study that published summaries of its delays

- [`is_epidist_estimates_data()`](https://epidist.epinowcast.org/dev/reference/is_epidist_estimates_data.md)
  :

  Check if data has the `epidist_estimates_data` class

- [`new_epidist_estimates_data()`](https://epidist.epinowcast.org/dev/reference/new_epidist_estimates_data.md)
  :

  Class constructor for `epidist_estimates_data` objects

### Multivariate representation

Functions for representing draws of a set of parameters

- [`as_epidist_multivariate()`](https://epidist.epinowcast.org/dev/reference/as_epidist_multivariate.md)
  :

  Create an `epidist_multivariate` object

- [`as_epidist_multivariate(`*`<data.frame>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_multivariate.data.frame.md)
  :

  Create an `epidist_multivariate` object from a data frame of draws

- [`as_epidist_multivariate(`*`<matrix>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_multivariate.matrix.md)
  :

  Create an `epidist_multivariate` object from a matrix of draws

- [`assert_epidist(`*`<epidist_multivariate>`*`)`](https://epidist.epinowcast.org/dev/reference/assert_epidist.epidist_multivariate.md)
  :

  Assert validity of `epidist_multivariate` objects

- [`is_epidist_multivariate()`](https://epidist.epinowcast.org/dev/reference/is_epidist_multivariate.md)
  :

  Check if an object has the `epidist_multivariate` class

- [`new_epidist_multivariate()`](https://epidist.epinowcast.org/dev/reference/new_epidist_multivariate.md)
  :

  Class constructor for `epidist_multivariate` objects

- [`print(`*`<epidist_multivariate>`*`)`](https://epidist.epinowcast.org/dev/reference/print.epidist_multivariate.md)
  :

  Print an `epidist_multivariate` object

- [`vcov(`*`<epidist_multivariate>`*`)`](https://epidist.epinowcast.org/dev/reference/vcov.epidist_multivariate.md)
  :

  The covariance matrix of an `epidist_multivariate` object

## Models

### Naive model

Specific methods for the naive model

- [`as_epidist_naive_model()`](https://epidist.epinowcast.org/dev/reference/as_epidist_naive_model.md)
  :

  Convert an object to an `epidist_naive_model` object

- [`as_epidist_naive_model(`*`<epidist_aggregate_data>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_naive_model.epidist_aggregate_data.md)
  :

  The naive model method for `epidist_aggregate_data` objects

- [`as_epidist_naive_model(`*`<epidist_linelist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_naive_model.epidist_linelist_data.md)
  :

  The naive model method for `epidist_linelist_data` objects

- [`epidist_formula_model(`*`<epidist_naive_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_formula_model.epidist_naive_model.md)
  :

  Define the model-specific component of an `epidist` custom formula for
  the naive model

- [`epidist_newdata(`*`<epidist_naive_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_newdata.epidist_naive_model.md)
  :

  Build `newdata` for the naive model

- [`epidist_stancode(`*`<epidist_naive_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_stancode.epidist_naive_model.md)
  : Define the Stan code of the naive model

- [`epidist_transform_data_model(`*`<epidist_naive_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_transform_data_model.epidist_naive_model.md)
  : Transform data for the naive model

- [`is_epidist_naive_model()`](https://epidist.epinowcast.org/dev/reference/is_epidist_naive_model.md)
  :

  Check if data has the `epidist_naive_model` class

- [`new_epidist_naive_model()`](https://epidist.epinowcast.org/dev/reference/new_epidist_naive_model.md)
  :

  Class constructor for `epidist_naive_model` objects

### Latent model

Specific methods for the latent model

- [`as_epidist_latent_model()`](https://epidist.epinowcast.org/dev/reference/as_epidist_latent_model.md)
  :

  Convert an object to an `epidist_latent_model` object

- [`as_epidist_latent_model(`*`<epidist_aggregate_data>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_latent_model.epidist_aggregate_data.md)
  :

  The latent model method for `epidist_aggregate_data` objects

- [`as_epidist_latent_model(`*`<epidist_linelist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_latent_model.epidist_linelist_data.md)
  :

  The latent model method for `epidist_linelist_data` objects

- [`epidist_family_model(`*`<epidist_latent_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_family_model.epidist_latent_model.md)
  :

  Create the model-specific component of an `epidist` custom family

- [`epidist_formula_model(`*`<epidist_latent_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_formula_model.epidist_latent_model.md)
  :

  Define the model-specific component of an `epidist` custom formula for
  the latent model

- [`epidist_model_prior(`*`<epidist_latent_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_model_prior.epidist_latent_model.md)
  : Model specific prior distributions for latent models

- [`epidist_newdata(`*`<epidist_latent_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_newdata.epidist_latent_model.md)
  :

  Build `newdata` for the latent model

- [`is_epidist_latent_model()`](https://epidist.epinowcast.org/dev/reference/is_epidist_latent_model.md)
  :

  Check if data has the `epidist_latent_model` class

- [`new_epidist_latent_model()`](https://epidist.epinowcast.org/dev/reference/new_epidist_latent_model.md)
  :

  Class constructor for `epidist_latent_model` objects

### Marginal model

Specific methods for the marginal model

- [`as_epidist_marginal_model()`](https://epidist.epinowcast.org/dev/reference/as_epidist_marginal_model.md)
  :

  Convert an object to an `epidist_marginal_model` object

- [`as_epidist_marginal_model(`*`<epidist_aggregate_data>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_marginal_model.epidist_aggregate_data.md)
  :

  The marginal model method for `epidist_aggregate_data` objects

- [`as_epidist_marginal_model(`*`<epidist_linelist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_marginal_model.epidist_linelist_data.md)
  :

  The marginal model method for `epidist_linelist_data` objects

- [`epidist_family_model(`*`<epidist_marginal_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_family_model.epidist_marginal_model.md)
  :

  Create the model-specific component of an `epidist` custom family

- [`epidist_formula_model(`*`<epidist_marginal_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_formula_model.epidist_marginal_model.md)
  :

  Define the model-specific component of an `epidist` custom formula for
  the marginal model

- [`epidist_model_prior(`*`<epidist_marginal_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_model_prior.epidist_marginal_model.md)
  : Model specific prior distributions for the marginal model

- [`epidist_newdata(`*`<epidist_marginal_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_newdata.epidist_marginal_model.md)
  :

  Build `newdata` for the marginal model

- [`epidist_transform_data_model(`*`<epidist_marginal_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_transform_data_model.epidist_marginal_model.md)
  : Transform data for the marginal model

- [`is_epidist_marginal_model()`](https://epidist.epinowcast.org/dev/reference/is_epidist_marginal_model.md)
  :

  Check if data has the `epidist_marginal_model` class

- [`new_epidist_marginal_model()`](https://epidist.epinowcast.org/dev/reference/new_epidist_marginal_model.md)
  :

  Class constructor for `epidist_marginal_model` objects

### Meta model

Specific methods for the meta model

- [`as_epidist_meta_model(`*`<NULL>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_meta_model.NULL.md)
  : The meta model method for summary estimates only

- [`as_epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/as_epidist_meta_model.md)
  :

  Convert an object to an `epidist_meta_model` object

- [`as_epidist_meta_model(`*`<epidist_aggregate_data>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_meta_model.epidist_aggregate_data.md)
  :

  The meta model method for `epidist_aggregate_data` objects

- [`as_epidist_meta_model(`*`<epidist_estimates_data>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_meta_model.epidist_estimates_data.md)
  :

  The meta model method for `epidist_estimates_data` objects

- [`as_epidist_meta_model(`*`<epidist_linelist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/as_epidist_meta_model.epidist_linelist_data.md)
  :

  The meta model method for `epidist_linelist_data` objects

- [`assert_epidist(`*`<epidist_meta_model>`*`)`](https://epidist.epinowcast.org/dev/reference/assert_epidist.epidist_meta_model.md)
  :

  Assert validity of `epidist_meta_model` objects

- [`epidist_family_model(`*`<epidist_meta_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_family_model.epidist_meta_model.md)
  :

  Create the model-specific component of an `epidist` custom family

- [`epidist_formula_model(`*`<epidist_meta_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_formula_model.epidist_meta_model.md)
  :

  Define the model-specific component of an `epidist` custom formula for
  the meta model

- [`epidist_meta_leave_one_out()`](https://epidist.epinowcast.org/dev/reference/epidist_meta_leave_one_out.md)
  : Refit a meta model leaving each study out in turn

- [`epidist_model_prior(`*`<epidist_meta_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_model_prior.epidist_meta_model.md)
  : Model specific prior distributions for the meta model

- [`epidist_newdata(`*`<epidist_meta_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_newdata.epidist_meta_model.md)
  :

  Build `newdata` for the meta model

- [`epidist_transform_data_model(`*`<epidist_meta_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_transform_data_model.epidist_meta_model.md)
  : Transform data for the meta model

- [`is_epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/is_epidist_meta_model.md)
  :

  Check if data has the `epidist_meta_model` class

- [`new_epidist_meta_model()`](https://epidist.epinowcast.org/dev/reference/new_epidist_meta_model.md)
  :

  Class constructor for `epidist_meta_model` objects

## Model fitting

### Model fitting

Functions for fitting delay distribution models using `brms`

- [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)
  :

  Fit epidemiological delay distributions using a `brms` interface

- [`epidist_excluded_rows()`](https://epidist.epinowcast.org/dev/reference/epidist_excluded_rows.md)
  : Rows a model type leaves out of its pointwise summaries

- [`epidist_excluded_rows(`*`<default>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_excluded_rows.default.md)
  : Default method for the rows a model type leaves out

- [`epidist_fit_args()`](https://epidist.epinowcast.org/dev/reference/epidist_fit_args.md)
  : Adjust the arguments a model is fitted with

- [`epidist_fit_args(`*`<default>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_fit_args.default.md)
  : Default method for adjusting the arguments a model is fitted with

- [`log_lik(`*`<epidist_fit>`*`)`](https://epidist.epinowcast.org/dev/reference/log_lik.epidist_fit.md)
  :

  Pointwise log-likelihood of a fit from
  [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)

- [`posterior_epred(`*`<epidist_fit>`*`)`](https://epidist.epinowcast.org/dev/reference/posterior_epred.epidist_fit.md)
  [`fitted(`*`<epidist_fit>`*`)`](https://epidist.epinowcast.org/dev/reference/posterior_epred.epidist_fit.md)
  :

  Expected values of a fit from
  [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)

- [`posterior_predict(`*`<epidist_fit>`*`)`](https://epidist.epinowcast.org/dev/reference/posterior_predict.epidist_fit.md)
  :

  Posterior predictions of a fit from
  [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)

- [`pp_check(`*`<epidist_fit>`*`)`](https://epidist.epinowcast.org/dev/reference/pp_check.epidist_fit.md)
  :

  Posterior predictive checks of a fit from
  [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)

- [`predictive_error(`*`<epidist_fit>`*`)`](https://epidist.epinowcast.org/dev/reference/predictive_error.epidist_fit.md)
  [`residuals(`*`<epidist_fit>`*`)`](https://epidist.epinowcast.org/dev/reference/predictive_error.epidist_fit.md)
  :

  Errors of the predictions of a fit from
  [`epidist()`](https://epidist.epinowcast.org/dev/reference/epidist.md)

- [`update(`*`<epidist_fit>`*`)`](https://epidist.epinowcast.org/dev/reference/update.epidist_fit.md)
  :

  Update a fitted `epidist` model

### Prediction data

Functions for building `newdata` to predict from

- [`epidist_newdata()`](https://epidist.epinowcast.org/dev/reference/epidist_newdata.md)
  :

  Build `newdata` for prediction from an `epidist` data object

- [`epidist_newdata(`*`<default>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_newdata.default.md)
  :

  Default method for building `newdata`

- [`epidist_newdata(`*`<epidist_latent_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_newdata.epidist_latent_model.md)
  :

  Build `newdata` for the latent model

- [`epidist_newdata(`*`<epidist_marginal_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_newdata.epidist_marginal_model.md)
  :

  Build `newdata` for the marginal model

- [`epidist_newdata(`*`<epidist_meta_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_newdata.epidist_meta_model.md)
  :

  Build `newdata` for the meta model

- [`epidist_newdata(`*`<epidist_naive_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_newdata.epidist_naive_model.md)
  :

  Build `newdata` for the naive model

### Postprocess

Functions for postprocessing model output

- [`add_summaries()`](https://epidist.epinowcast.org/dev/reference/add_summaries.md)
  : Add natural scale summaries of the delay distribution

- [`as_dist_spec(`*`<epidist_fit>`*`)`](https://epidist.epinowcast.org/dev/reference/as_dist_spec.epidist_fit.md)
  :

  Export a fitted delay distribution as a `distspec` distribution

- [`delay_parameter_draws()`](https://epidist.epinowcast.org/dev/reference/delay_parameter_draws.md)
  [`add_delay_parameter_draws()`](https://epidist.epinowcast.org/dev/reference/delay_parameter_draws.md)
  : Posterior draws of the delay distribution parameters

- [`delay_summary_draws()`](https://epidist.epinowcast.org/dev/reference/delay_summary_draws.md)
  : Posterior draws of the delay distribution, summarised

- [`` `[`( ``*`<epidist_delay_draws>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_delay_draws.md)
  [`` `names<-`( ``*`<epidist_delay_draws>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_delay_draws.md)
  [`dplyr_reconstruct(`*`<epidist_delay_draws>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_delay_draws.md)
  [`dplyr_row_slice(`*`<epidist_delay_draws>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_delay_draws.md)
  [`dplyr_col_modify(`*`<epidist_delay_draws>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_delay_draws.md)
  [`group_by(`*`<epidist_delay_draws>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_delay_draws.md)
  [`ungroup(`*`<epidist_delay_draws>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_delay_draws.md)
  :

  Keep the `epidist_delay_draws` class through `dplyr` verbs

- [`epidist_delay_family()`](https://epidist.epinowcast.org/dev/reference/epidist_delay_family.md)
  : The delay distribution family of a model's family

- [`epidist_draw_index()`](https://epidist.epinowcast.org/dev/reference/epidist_draw_index.md)
  : Chain, iteration and draw of each posterior draw

- [`epidist_family_dist()`](https://epidist.epinowcast.org/dev/reference/epidist_family_dist.md)
  : The R distribution functions of a delay family

- [`epidist_family_dpars()`](https://epidist.epinowcast.org/dev/reference/epidist_family_dpars.md)
  : The parameters of a delay family from its mean and standard
  deviation

- [`epidist_strata()`](https://epidist.epinowcast.org/dev/reference/epidist_strata.md)
  : Unique combinations of the predictors in a model

- [`epidist_meta_leave_one_out()`](https://epidist.epinowcast.org/dev/reference/epidist_meta_leave_one_out.md)
  : Refit a meta model leaving each study out in turn

### Diagnostic functions

- [`epidist_diagnostics()`](https://epidist.epinowcast.org/dev/reference/epidist_diagnostics.md)
  :

  Diagnostics for `epidist_fit` models

## Plotting

### Plotting

Functions for plotting data and posterior draws

- [`epidist_palette()`](https://epidist.epinowcast.org/dev/reference/epidist_plot_style.md)
  [`scale_colour_epidist()`](https://epidist.epinowcast.org/dev/reference/epidist_plot_style.md)
  [`scale_color_epidist()`](https://epidist.epinowcast.org/dev/reference/epidist_plot_style.md)
  [`theme_epidist()`](https://epidist.epinowcast.org/dev/reference/epidist_plot_style.md)
  : The colour palette, colour scale and theme of the package plots
- [`plot(`*`<epidist_delay_draws>`*`)`](https://epidist.epinowcast.org/dev/reference/plot.epidist_delay_draws.md)
  [`autoplot(`*`<epidist_delay_draws>`*`)`](https://epidist.epinowcast.org/dev/reference/plot.epidist_delay_draws.md)
  : Plot posterior draws of the delay distribution
- [`plot_delays()`](https://epidist.epinowcast.org/dev/reference/plot_delays.md)
  : Plot the observed delay distribution
- [`plot_delays(`*`<default>`*`)`](https://epidist.epinowcast.org/dev/reference/plot_delays.default.md)
  : Default method for plotting observed delays
- [`plot_delays(`*`<epidist_fit>`*`)`](https://epidist.epinowcast.org/dev/reference/plot_delays.epidist_fit.md)
  : Plot the delays a fitted model predicts over the delays it was
  fitted to
- [`plot_delays(`*`<epidist_linelist_data>`*`)`](https://epidist.epinowcast.org/dev/reference/plot_delays.epidist_linelist_data.md)
  : Plot the observed delays of a dataset
- [`plot_delays(`*`<list>`*`)`](https://epidist.epinowcast.org/dev/reference/plot_delays.list.md)
  : Compare the observed delays of several datasets
- [`plot_events()`](https://epidist.epinowcast.org/dev/reference/plot_events.md)
  : Plot the primary and secondary event windows of each case

## Model specification

### Family

Functions related to specifying custom `brms` families

- [`epidist_brmsfamily()`](https://epidist.epinowcast.org/dev/reference/epidist_brmsfamily.md)
  :

  Convert a family to a `brms` family

- [`epidist_family()`](https://epidist.epinowcast.org/dev/reference/epidist_family.md)
  :

  Define `epidist` family

- [`epidist_family_model()`](https://epidist.epinowcast.org/dev/reference/epidist_family_model.md)
  :

  The model-specific parts of an
  [`epidist_family()`](https://epidist.epinowcast.org/dev/reference/epidist_family.md)
  call

- [`epidist_family_model(`*`<default>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_family_model.default.md)
  : Default method for defining a model specific family

- [`epidist_family_param(`*`<default>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_family_param.default.md)
  : Default method for families which do not require a
  reparameterisation

- [`epidist_family_param(`*`<gengamma>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_family_param.gengamma.md)
  :

  Method for the
  [`gengamma()`](https://epidist.epinowcast.org/dev/reference/gengamma.md)
  family

- [`gengamma()`](https://epidist.epinowcast.org/dev/reference/gengamma.md)
  : Generalised gamma delay distribution family

### Formula

Functions related to specifying custom `brms` formula

- [`epidist_formula()`](https://epidist.epinowcast.org/dev/reference/epidist_formula.md)
  : Define a model specific formula

- [`epidist_formula_model()`](https://epidist.epinowcast.org/dev/reference/epidist_formula_model.md)
  :

  The model-specific parts of an
  [`epidist_formula()`](https://epidist.epinowcast.org/dev/reference/epidist_formula.md)
  call

- [`epidist_formula_model(`*`<default>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_formula_model.default.md)
  : Default method for defining a model specific formula

### Primary event distributions

Functions describing the supported primary event distributions

- [`epidist_primary()`](https://epidist.epinowcast.org/dev/reference/epidist_primary.md)
  : Describe a primary event distribution
- [`epidist_primary_stancode()`](https://epidist.epinowcast.org/dev/reference/epidist_primary_stancode.md)
  : Stan arguments of a primary event distribution

### Prior distributions

Functions for specifying prior distributions

- [`epidist_family_prior()`](https://epidist.epinowcast.org/dev/reference/epidist_family_prior.md)
  : Family specific prior distributions
- [`epidist_family_prior(`*`<default>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_family_prior.default.md)
  : Default family specific prior distributions
- [`epidist_family_prior(`*`<gengamma>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_family_prior.gengamma.md)
  : Family specific prior distributions for the generalised gamma family
- [`epidist_family_prior(`*`<lognormal>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_family_prior.lognormal.md)
  : Family specific prior distributions for the lognormal family
- [`epidist_model_prior()`](https://epidist.epinowcast.org/dev/reference/epidist_model_prior.md)
  : Model specific prior distributions
- [`epidist_model_prior(`*`<default>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_model_prior.default.md)
  : Default model specific prior distributions
- [`epidist_model_prior(`*`<epidist_marginal_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_model_prior.epidist_marginal_model.md)
  : Model specific prior distributions for the marginal model
- [`epidist_model_prior(`*`<epidist_meta_model>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_model_prior.epidist_meta_model.md)
  : Model specific prior distributions for the meta model
- [`epidist_prior()`](https://epidist.epinowcast.org/dev/reference/epidist_prior.md)
  : Define custom prior distributions for epidist models

### Stan code

Functions for specifying custom Stan code to put into `brms`

- [`epidist_stancode()`](https://epidist.epinowcast.org/dev/reference/epidist_stancode.md)
  : Define model specific Stan code
- [`epidist_stancode(`*`<default>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_stancode.default.md)
  : Default method for defining model specific Stan code

## Package internals

### Transform data

Transform data using the formula and family information

- [`epidist_transform_data_model()`](https://epidist.epinowcast.org/dev/reference/epidist_transform_data_model.md)
  :

  The model-specific parts of an
  [`epidist_transform_data()`](https://epidist.epinowcast.org/dev/reference/epidist_transform_data.md)
  call

- [`epidist_transform_data_model(`*`<default>`*`)`](https://epidist.epinowcast.org/dev/reference/epidist_transform_data_model.default.md)
  : Default method for transforming data for a model

### Generator model functions

Generator functions for creating family specific model utilities.

- [`epidist_gen_log_lik()`](https://epidist.epinowcast.org/dev/reference/epidist_gen_log_lik.md)
  : Create a function to calculate the marginalised log likelihood for
  double censored and truncated delay distributions
- [`epidist_gen_meta_log_lik()`](https://epidist.epinowcast.org/dev/reference/epidist_gen_meta_log_lik.md)
  : Create a function to calculate the meta model log likelihood
- [`epidist_gen_meta_predict()`](https://epidist.epinowcast.org/dev/reference/epidist_gen_meta_predict.md)
  : Create a function to draw from the meta model posterior predictive
  distribution
- [`epidist_gen_posterior_epred()`](https://epidist.epinowcast.org/dev/reference/epidist_gen_posterior_epred.md)
  : Create a function to draw from the expected value of the posterior
  predictive distribution for a model
- [`epidist_gen_posterior_predict()`](https://epidist.epinowcast.org/dev/reference/epidist_gen_posterior_predict.md)
  : Create a function to draw from the posterior predictive distribution
  for a double censored and truncated delay distribution

### Assert validity of objects

Functions used to assert the validity of package objects

- [`assert_epidist()`](https://epidist.epinowcast.org/dev/reference/assert_epidist.md)
  : Validation for epidist objects

## Simulation and Data

### Simulation

Tools for simulating datasets

- [`simulate_dates()`](https://epidist.epinowcast.org/dev/reference/simulate_dates.md)
  : Convert simulated event times to dates
- [`simulate_exponential_cases()`](https://epidist.epinowcast.org/dev/reference/simulate_exponential_cases.md)
  : Simulate exponential cases
- [`simulate_gillespie()`](https://epidist.epinowcast.org/dev/reference/simulate_gillespie.md)
  : Simulate cases from a stochastic SIR model
- [`simulate_secondary()`](https://epidist.epinowcast.org/dev/reference/simulate_secondary.md)
  : Simulate secondary events based on a delay distribution
- [`simulate_study()`](https://epidist.epinowcast.org/dev/reference/simulate_study.md)
  : Simulate the summaries a published study would have reported
- [`simulate_uniform_cases()`](https://epidist.epinowcast.org/dev/reference/simulate_uniform_cases.md)
  : Simulate cases from a uniform distribution

### Data

Data included with the package

- [`sierra_leone_ebola_data`](https://epidist.epinowcast.org/dev/reference/sierra_leone_ebola_data.md)
  : Ebola linelist data from Fang et al. (2016)

## Reexported functions

- [`reexports`](https://epidist.epinowcast.org/dev/reference/reexports.md)
  [`lognormal`](https://epidist.epinowcast.org/dev/reference/reexports.md)
  [`weibull`](https://epidist.epinowcast.org/dev/reference/reexports.md)
  [`Gamma`](https://epidist.epinowcast.org/dev/reference/reexports.md)
  [`bf`](https://epidist.epinowcast.org/dev/reference/reexports.md) :
  Objects exported from other packages
