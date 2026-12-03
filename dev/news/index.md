# Changelog

## lorax (development version)

- [`active_predictors()`](https://lorax.tidymodels.org/dev/reference/active_predictors.md)
  for C5.0 models now finds the predictors in every boosting trial;
  previously, trials after the first had none. Predictors that are only
  used in categorical splits are also included.

- [`as.party()`](https://rdrr.io/pkg/partykit/man/party-coercion.html)
  for C5.0 models now uses the conversion in the C50 package, which
  reads the tree from the saved model; the development version of C50
  (1.0.1.9000 or later) is required. The previous conversion in lorax
  could return trees with missing branches. The `data` argument is now
  optional and is only needed when the training set cannot be found from
  the model call. The `tree` argument still counts from one; the new
  `trial` argument is C50’s zero-based equivalent, so that
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) for C5.0
  models works when lorax is loaded. For bagged C5.0 trees, the outcome
  is taken from `data`.

- [`extract_rules()`](https://lorax.tidymodels.org/dev/reference/extract_rules.md)
  and
  [`active_predictors()`](https://lorax.tidymodels.org/dev/reference/active_predictors.md)
  for C5.0 models are much faster, especially for large boosted models.
  The model text is now parsed once, for all lines at the same time,
  instead of once per line and per trial.

- [`extract_rules()`](https://lorax.tidymodels.org/dev/reference/extract_rules.md)
  for tree-based C5.0 models now returns the rules for each requested
  boosting trial; previously, the rules for the first trial were
  returned for every trial. Categorical splits now use the factor levels
  for each branch, and levels that contain commas are kept intact (also
  for rule-based models).

- [`extract_rules()`](https://lorax.tidymodels.org/dev/reference/extract_rules.md)
  for tree-based C5.0 models no longer returns rules with
  [`is.na()`](https://rdrr.io/r/base/NA.html). These were for C5.0’s
  “not applicable” branches, which C5.0 does not use for missing values:
  a sample with a missing value is sent down the other branches of the
  split and the results are combined, so these rules assigned such
  samples to a terminal node that the model does not use for them. Also,
  models fit without a formula now have the factor levels in their rules
  (and not placeholders such as `"branch2"`) when they were fit with C50
  1.0.0 or later, and predictor names and factor levels that contain
  quotes or backslashes are now read correctly (also for rule-based
  models and
  [`active_predictors()`](https://lorax.tidymodels.org/dev/reference/active_predictors.md)).

## lorax 0.3.0

CRAN release: 2026-11-24

- [`active_predictors()`](https://lorax.tidymodels.org/dev/reference/active_predictors.md),
  [`as.party()`](https://rdrr.io/pkg/partykit/man/party-coercion.html),
  [`extract_rules()`](https://lorax.tidymodels.org/dev/reference/extract_rules.md),
  [`num_ensemble_members()`](https://lorax.tidymodels.org/dev/reference/num_ensemble_members.md),
  and [`var_imp()`](https://generics.r-lib.org/reference/var_imp.html)
  now work with xgboost models that use factor predictors as categorical
  features (xgboost 3.0.0 and later), such as those from parsnip’s
  `"xgboost3"` engine. Previously these failed with an error from
  xgboost. Models fit with indicator variables are processed as before.

- [`extract_rules()`](https://lorax.tidymodels.org/dev/reference/extract_rules.md)
  for xgboost models gains an optional `data` argument. For models with
  categorical predictors, the levels of its factor columns are used to
  convert category codes to factor levels, assuming the codes are
  `as.integer(factor) - 1L`; without it, rules use the integer codes.
  For parsnip `model_fit` and workflows `workflow` objects, the factor
  levels saved by parsnip are used automatically.

## lorax 0.2.0

CRAN release: 2026-11-05

- [`active_predictors()`](https://lorax.tidymodels.org/dev/reference/active_predictors.md),
  [`as.party()`](https://rdrr.io/pkg/partykit/man/party-coercion.html),
  [`extract_rules()`](https://lorax.tidymodels.org/dev/reference/extract_rules.md),
  [`num_ensemble_members()`](https://lorax.tidymodels.org/dev/reference/num_ensemble_members.md),
  and [`var_imp()`](https://generics.r-lib.org/reference/var_imp.html)
  now have methods for fitted parsnip `model_fit` and workflows
  `workflow` objects. These extract the engine model with
  [`extract_fit_engine()`](https://hardhat.tidymodels.org/reference/hardhat-extract.html)
  and pass other arguments to the engine’s method.

- [`num_ensemble_members()`](https://lorax.tidymodels.org/dev/reference/num_ensemble_members.md)
  is a new generic that returns the number of trees (or boosting trials
  or committees) in an ensemble model.

- [`active_predictors()`](https://lorax.tidymodels.org/dev/reference/active_predictors.md),
  [`as.party()`](https://rdrr.io/pkg/partykit/man/party-coercion.html),
  [`extract_rules()`](https://lorax.tidymodels.org/dev/reference/extract_rules.md),
  and [`var_imp()`](https://generics.r-lib.org/reference/var_imp.html)
  now have methods for catboost models (`catboost.Model`). Symmetric and
  non-symmetric trees are supported. Categorical splits, both one-hot
  and those based on target statistics (CTRs), are converted to sets of
  factor levels, including CTRs on combinations of features.

- [`as.party()`](https://rdrr.io/pkg/partykit/man/party-coercion.html)
  and
  [`extract_rules()`](https://lorax.tidymodels.org/dev/reference/extract_rules.md)
  now support lightgbm models with categorical predictors. Category
  codes are mapped to factor levels using the training data, assuming
  the codes are `as.integer(factor) - 1L`.
  [`extract_rules()`](https://lorax.tidymodels.org/dev/reference/extract_rules.md)
  for lightgbm models gains an optional `data` argument for this;
  without it, rules use the integer codes.

- [`extract_rules()`](https://lorax.tidymodels.org/dev/reference/extract_rules.md)
  for lightgbm models now assigns left and right child nodes correctly
  and compares numeric thresholds as numbers rather than strings.

- [`extract_rules()`](https://lorax.tidymodels.org/dev/reference/extract_rules.md)
  methods now error when given an argument they don’t use, such as a
  misspelled `trees = 2`, instead of silently ignoring it. This includes
  `data` for C5.0 models, which was accepted but never used.

- [`extract_rules()`](https://lorax.tidymodels.org/dev/reference/extract_rules.md)
  for aorsf (`ObliqueForest`), BART (`bart`), catboost, lightgbm, and
  xgboost models now accepts a vector of tree numbers, as the other
  ensemble methods do, and reads the model once instead of once per
  tree. Rules for each tree are also built in a single pass, which makes
  these methods and
  [`extract_rules()`](https://lorax.tidymodels.org/dev/reference/extract_rules.md)
  for rpart and grf models much faster.

- [`extract_rules()`](https://lorax.tidymodels.org/dev/reference/extract_rules.md)
  is much faster for ranger, randomForest, C5.0, grf, cforest, and
  partykit models. Rules are now collected in a single pass over the
  tree instead of searching for each node’s parent, and the ranger and
  randomForest methods no longer compute fitted node ids for the
  training data.

- [`extract_rules()`](https://lorax.tidymodels.org/dev/reference/extract_rules.md)
  methods gain an `add_statistics` argument that appends the columns
  `num_rule_terms` and `num_rule_predictors`.

- [`active_predictors()`](https://lorax.tidymodels.org/dev/reference/active_predictors.md),
  [`as.party()`](https://rdrr.io/pkg/partykit/man/party-coercion.html),
  [`extract_rules()`](https://lorax.tidymodels.org/dev/reference/extract_rules.md),
  and
  [`num_ensemble_members()`](https://lorax.tidymodels.org/dev/reference/num_ensemble_members.md)
  now have methods for bagged trees from the baguette package (`bagger`,
  from
  [`parsnip::bag_tree()`](https://parsnip.tidymodels.org/reference/bag_tree.html)
  with the “rpart” or “C5.0” engine). The `tree` argument selects
  ensemble members, and
  [`as.party()`](https://rdrr.io/pkg/partykit/man/party-coercion.html)
  needs the training data because the bootstrap samples are not saved.

- [`extract_rules()`](https://lorax.tidymodels.org/dev/reference/extract_rules.md)
  for rpart models now uses the `xlevels` attribute to label categorical
  splits with factor levels, so it works for models that no longer have
  access to their training data.

- [`rect_split_to_expr()`](https://lorax.tidymodels.org/dev/reference/rect_split_to_expr.md)
  now accepts numeric vectors for the `%in%` operator.

## lorax 0.1.0

CRAN release: 2026-07-16

- Initial version.
