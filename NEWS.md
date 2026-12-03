# lorax (development version)

* `active_predictors()` for C5.0 models now finds the predictors in every boosting trial; previously, trials after the first had none. Predictors that are only used in categorical splits are also included.

* `as.party()` for C5.0 models now uses the conversion in the C50 package, which reads the tree from the saved model; the development version of C50 (1.0.1.9000 or later) is required. The previous conversion in lorax could return trees with missing branches. The `data` argument is now optional and is only needed when the training set cannot be found from the model call. The `tree` argument still counts from one; the new `trial` argument is C50's zero-based equivalent, so that `plot()` for C5.0 models works when lorax is loaded. For bagged C5.0 trees, the outcome is taken from `data`.

* `as.party()` and `extract_rules()` now match each engine's numeric split boundary semantics (`<=`/`>` vs `<`/`>=`) so that observations falling on a split point are routed to the same terminal node by `predict()`, fitted node assignments, and extracted rules. Previously, `partykit::partysplit()`'s `right` argument and internal tree traversal were inverted, causing boundary mismatches in `as.party()` for xgboost, lightgbm, catboost, ranger, grf, randomForest, and bart models, and in `extract_rules()` for randomForest and bart models (#34).

* `extract_rules()` and `active_predictors()` for C5.0 models are much faster, especially for large boosted models. The model text is now parsed once, for all lines at the same time, instead of once per line and per trial.

* `extract_rules()` for tree-based C5.0 models now returns the rules for each requested boosting trial; previously, the rules for the first trial were returned for every trial. Categorical splits now use the factor levels for each branch, and levels that contain commas are kept intact (also for rule-based models).

* `extract_rules()` for tree-based C5.0 models no longer returns rules with `is.na()`. These were for C5.0's "not applicable" branches, which C5.0 does not use for missing values: a sample with a missing value is sent down the other branches of the split and the results are combined, so these rules assigned such samples to a terminal node that the model does not use for them. Also, models fit without a formula now have the factor levels in their rules (and not placeholders such as `"branch2"`) when they were fit with C50 1.0.0 or later, and predictor names and factor levels that contain quotes or backslashes are now read correctly (also for rule-based models and `active_predictors()`).

# lorax 0.3.0

* `active_predictors()`, `as.party()`, `extract_rules()`, `num_ensemble_members()`, and `var_imp()` now work with xgboost models that use factor predictors as categorical features (xgboost 3.0.0 and later), such as those from parsnip's `"xgboost3"` engine. Previously these failed with an error from xgboost. Models fit with indicator variables are processed as before.

* `extract_rules()` for xgboost models gains an optional `data` argument. For models with categorical predictors, the levels of its factor columns are used to convert category codes to factor levels, assuming the codes are `as.integer(factor) - 1L`; without it, rules use the integer codes. For parsnip `model_fit` and workflows `workflow` objects, the factor levels saved by parsnip are used automatically.

# lorax 0.2.0

* `active_predictors()`, `as.party()`, `extract_rules()`, `num_ensemble_members()`, and `var_imp()` now have methods for fitted parsnip `model_fit` and workflows `workflow` objects. These extract the engine model with `extract_fit_engine()` and pass other arguments to the engine's method.

* `num_ensemble_members()` is a new generic that returns the number of trees (or boosting trials or committees) in an ensemble model.

* `active_predictors()`, `as.party()`, `extract_rules()`, and `var_imp()` now have methods for catboost models (`catboost.Model`). Symmetric and non-symmetric trees are supported. Categorical splits, both one-hot and those based on target statistics (CTRs), are converted to sets of factor levels, including CTRs on combinations of features.

* `as.party()` and `extract_rules()` now support lightgbm models with categorical predictors. Category codes are mapped to factor levels using the training data, assuming the codes are `as.integer(factor) - 1L`. `extract_rules()` for lightgbm models gains an optional `data` argument for this; without it, rules use the integer codes.

* `extract_rules()` for lightgbm models now assigns left and right child nodes correctly and compares numeric thresholds as numbers rather than strings.

* `extract_rules()` methods now error when given an argument they don't use, such as a misspelled `trees = 2`, instead of silently ignoring it. This includes `data` for C5.0 models, which was accepted but never used.

* `extract_rules()` for aorsf (`ObliqueForest`), BART (`bart`), catboost, lightgbm, and xgboost models now accepts a vector of tree numbers, as the other ensemble methods do, and reads the model once instead of once per tree. Rules for each tree are also built in a single pass, which makes these methods and `extract_rules()` for rpart and grf models much faster.

* `extract_rules()` is much faster for ranger, randomForest, C5.0, grf, cforest, and partykit models. Rules are now collected in a single pass over the tree instead of searching for each node's parent, and the ranger and randomForest methods no longer compute fitted node ids for the training data.

* `extract_rules()` methods gain an `add_statistics` argument that appends the columns `num_rule_terms` and `num_rule_predictors`.

* `active_predictors()`, `as.party()`, `extract_rules()`, and `num_ensemble_members()` now have methods for bagged trees from the baguette package (`bagger`, from `parsnip::bag_tree()` with the "rpart" or "C5.0" engine). The `tree` argument selects ensemble members, and `as.party()` needs the training data because the bootstrap samples are not saved.

* `extract_rules()` for rpart models now uses the `xlevels` attribute to label categorical splits with factor levels, so it works for models that no longer have access to their training data.

* `rect_split_to_expr()` now accepts numeric vectors for the `%in%` operator.

# lorax 0.1.0

* Initial version.
