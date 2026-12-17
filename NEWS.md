# BayesERtools (development version)

## Bug fixes

* `sim_er()`, `eval_ermod()` and k-fold cross-validation now give correct
  results when the data is a grouped data frame. Previously, rows were
  numbered within each group, so predictions could be matched to the wrong
  observations (@ZiyanZhuang, #22).

# BayesERtools 0.2.8

## Tests

* Updated expected values in tests for MCMC results from rstanarm compiled
  against StanHeaders 2.39. Tests of exact MCMC values are now skipped on
  CRAN, since they depend on the StanHeaders version rstanarm was built
  with, and are run in GitHub Actions instead.

# BayesERtools 0.2.7

## Bug fixes

* Fixed `plot_er_exp_sel()` (and `plot()` for `ermod_exp_sel` objects) failing
  with `loo` (>= 2.10.0), which returns `loo_compare()` output as a data frame
  with model names in a `model` column rather than in the matrix row names.

# BayesERtools 0.2.6

## Major changes

* Replaced `tidybayes` dependency with `ggdist` and `rstantools` to avoid
  CRAN archival risk from `tidybayes`'s dependency on `arrayhelpers`.
  `tidybayes::add_*_draws()` calls replaced with direct `posterior_epred()` /
  `posterior_linpred()` / `posterior_predict()` via `rstantools` generics.
  `tidybayes::median_qi()` replaced with `ggdist::median_qi()`.

# BayesERtools 0.2.5

## Major changes

* Updated compatibility with upcoming changes to `loo_compare()` output
  structure in the `loo` package (> 2.9.0), which now returns a data frame
  instead of a matrix and includes additional diagnostic columns.

## Minor changes

* Allow manual breaks in `plot_er()` to control the position of the probability
  summary breaks for binary models
* Added `return_components` option to `plot_er()` and `plot_er_gof()` that 
  returns individual plot components (main plot, boxplot, caption) for 
  customization before recombining with `combine_er_components()`

# BayesERtools 0.2.4

## Major changes

* Extended covariate effects functionality to support linear regression models 
  (`ermod_lin`) in addition to binary logistic regression models (`ermod_bin`)
  (@djnavarro)
  
## Minor changes

* Fix test for rstanarm update

# BayesERtools 0.2.3

## Major changes
  
## Minor changes

* Prepare for the upcoming ggplot2 release

# BayesERtools 0.2.2

## Major changes

* Implemented `kfold()` function to allow the estimation of ELPD to work with
  loo ecosystem
* Added simulated dataset for Emax model
  https://github.com/Genentech/BayesERtools/pull/7 (@djnavarro)
  
## Minor changes

* Enable setting the prior distribution for linear models
* Added `exp_candidates` argument to `extract_coef_exp_ci()` function to allow
  for the extraction of coefficients from all candidate models
* Update package dependencies

# BayesERtools 0.2.1

* Update package dependency

# BayesERtools 0.2.0

* Initial public release
