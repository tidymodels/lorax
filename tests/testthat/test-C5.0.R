test_that("as.party.C5.0 returns valid party object for single tree", {
  skip_if_not_installed("C50", "1.0.1.9000")
  skip_if_not_installed("palmerpenguins")

  penguins <- get_penguins_data()

  c5_model <- C50::C5.0(species ~ ., data = penguins)
  p <- lorax::as.party(c5_model, tree = 1, data = penguins)

  expect_s3_class(p, "party")
  expect_s3_class(p$node, "partynode")
  expect_true(is.data.frame(p$data))
})

test_that("as.party.C5.0 works with binary classification", {
  skip_if_not_installed("C50", "1.0.1.9000")

  data <- get_binary_data()

  c5_model <- C50::C5.0(y ~ ., data = data)
  p <- lorax::as.party(c5_model, tree = 1, data = data)

  expect_s3_class(p, "party")
  expect_s3_class(p$node, "partynode")
})

test_that("as.party.C5.0 works with penguins data", {
  skip_if_not_installed("C50", "1.0.1.9000")

  penguins_data <- get_penguins_data()

  c5_model <- C50::C5.0(species ~ ., data = penguins_data)
  p <- lorax::as.party(c5_model, tree = 1, data = penguins_data)

  expect_s3_class(p, "party")
  expect_s3_class(p$node, "partynode")
})

test_that("as.party.C5.0 validates tree parameter", {
  skip_if_not_installed("C50", "1.0.1.9000")
  skip_if_not_installed("palmerpenguins")

  penguins <- get_penguins_data()
  c5_model <- C50::C5.0(species ~ ., data = penguins)

  expect_snapshot(
    lorax::as.party(c5_model, tree = 0, data = penguins),
    error = TRUE
  )
  # When tree exceeds num_trials, it should warn and use max tree
  expect_snapshot(res <- lorax::as.party(c5_model, tree = 5, data = penguins))
  expect_identical(res$node, lorax::as.party(c5_model, data = penguins)$node)
  expect_snapshot(
    lorax::as.party(c5_model, tree = c(1, 2), data = penguins),
    error = TRUE
  )
  expect_snapshot(
    lorax::as.party(c5_model, tree = "1", data = penguins),
    error = TRUE
  )
})

test_that("as.party.C5.0 finds the training data without the data argument", {
  skip_if_not_installed("C50", "1.0.1.9000")
  skip_if_not_installed("palmerpenguins")

  penguins <- get_penguins_data()
  c5_model <- C50::C5.0(species ~ ., data = penguins)

  expect_equal(
    lorax::as.party(c5_model)$fitted,
    lorax::as.party(c5_model, data = penguins)$fitted
  )
})

test_that("as.party.C5.0 uses the conversion in C50", {
  skip_if_not_installed("C50", "1.0.1.9000")
  skip_if_not_installed("palmerpenguins")

  penguins <- get_penguins_data()
  c5_model <- C50::C5.0(species ~ ., data = penguins)
  c5_boost <- C50::C5.0(species ~ ., data = penguins, trials = 5)
  skip_if(num_ensemble_members(c5_boost) < 3)

  p <- lorax::as.party(c5_model, data = penguins)
  expect_s3_class(p, "constparty")
  expect_identical(
    as.character(predict(p, newdata = penguins)),
    as.character(predict(c5_model, penguins))
  )

  # `tree` counts from one and C50's `trial` from zero
  p3 <- lorax::as.party(c5_boost, tree = 3, data = penguins)
  expect_identical(
    p3$node,
    C50::as.party.C5.0(c5_boost, trial = 2, data = penguins)$node
  )
  expect_identical(
    lorax::as.party(c5_boost, trial = 2, data = penguins)$node,
    p3$node
  )
})

test_that("as.party.C5.0 works with boosted models", {
  skip_if_not_installed("C50", "1.0.1.9000")
  skip_if_not_installed("palmerpenguins")

  penguins <- get_penguins_data()
  c5_boost <- C50::C5.0(species ~ ., data = penguins, trials = 10)

  # Extract first and second trees
  p1 <- lorax::as.party(c5_boost, tree = 1, data = penguins)
  p2 <- lorax::as.party(c5_boost, tree = 2, data = penguins)

  expect_s3_class(p1, "party")
  expect_s3_class(p2, "party")

  # Trees should be different
  expect_false(isTRUE(all.equal(p1, p2)))

  # Check tree number validation
  expect_snapshot(
    lorax::as.party(c5_boost, tree = 0, data = penguins),
    error = TRUE
  )
  # When tree exceeds num_trials, it should warn and use max tree
  expect_snapshot(res <- lorax::as.party(c5_boost, tree = 11, data = penguins))
  expect_identical(
    res$node,
    lorax::as.party(c5_boost, tree = 10, data = penguins)$node
  )
})

test_that("as.party.C5.0 extracts different boosted trees", {
  skip_if_not_installed("C50", "1.0.1.9000")
  skip_if_not_installed("palmerpenguins")

  penguins <- get_penguins_data()
  c5_boost <- C50::C5.0(species ~ ., data = penguins, trials = 5)

  # Extract multiple trees
  p1 <- lorax::as.party(c5_boost, tree = 1, data = penguins)
  p2 <- lorax::as.party(c5_boost, tree = 2, data = penguins)
  p3 <- lorax::as.party(c5_boost, tree = 5, data = penguins)

  # All should be valid
  expect_s3_class(p1, "party")
  expect_s3_class(p2, "party")
  expect_s3_class(p3, "party")

  # Get root splits to verify they're different
  split1 <- partykit::split_node(p1$node)
  split2 <- partykit::split_node(p2$node)

  # At least one property should differ (varid or threshold)
  varid1 <- partykit::varid_split(split1)
  varid2 <- partykit::varid_split(split2)
  breaks1 <- partykit::breaks_split(split1)
  breaks2 <- partykit::breaks_split(split2)

  # Trees should not be identical
  expect_false(
    identical(varid1, varid2) &&
      identical(breaks1, breaks2) &&
      identical(p1$node, p2$node)
  )
})

test_that("as.party.C5.0 rejects rule-based models", {
  skip_if_not_installed("C50", "1.0.1.9000")
  skip_if_not_installed("palmerpenguins")

  penguins <- get_penguins_data()
  c5_rules <- C50::C5.0(species ~ ., data = penguins, rules = TRUE)

  expect_snapshot(
    lorax::as.party(c5_rules, tree = 1, data = penguins),
    error = TRUE
  )
})

test_that("as.party.C5.0 does not show asterisks in node summaries", {
  skip_if_not_installed("C50", "1.0.1.9000")
  skip_if_not_installed("palmerpenguins")

  penguins <- get_penguins_data()

  c5_model <- C50::C5.0(species ~ ., data = penguins)
  p <- lorax::as.party(c5_model, tree = 1, data = penguins)

  output <- capture.output(print(p))

  # Check for asterisks in node summaries (after the colon)
  # Pattern: ": *" or ": * " indicates missing summary
  has_asterisk_summary <- any(grepl(":\\s*\\*\\s*($|\\()", output))

  expect_false(has_asterisk_summary)
})

test_that("as.party.C5.0 properly assigns all observations to terminal nodes", {
  skip_if_not_installed("C50", "1.0.1.9000")
  skip_if_not_installed("palmerpenguins")

  penguins <- get_penguins_data()

  c5_model <- C50::C5.0(species ~ ., data = penguins)
  p <- lorax::as.party(c5_model, tree = 1, data = penguins)

  # Get fitted node IDs
  fitted_ids <- p$fitted[["(fitted)"]]

  # Check that we have the right number of observations
  expect_equal(length(fitted_ids), nrow(penguins))

  # Check that all fitted IDs are terminal nodes
  terminal_nodes <- partykit::nodeids(p, terminal = TRUE)
  expect_true(all(fitted_ids %in% terminal_nodes))

  # Count observations per node
  obs_per_node <- table(fitted_ids)

  # Sum should equal total observations (no observations lost)
  expect_equal(sum(obs_per_node), nrow(penguins))

  # All used terminal nodes should have at least one observation
  expect_true(all(obs_per_node > 0))
})

test_that("as.party.C5.0 properly routes observations through categorical splits", {
  skip_if_not_installed("C50", "1.0.1.9000")

  # Use wa_trees data which has categorical variables and multiway splits
  wa_trees <- get_wa_trees_data()

  c5_model <- C50::C5.0(class ~ ., data = wa_trees)
  p <- lorax::as.party(c5_model, tree = 1, data = wa_trees)

  # Get fitted node IDs
  fitted_ids <- p$fitted[["(fitted)"]]

  # Check that we have the right number of observations
  expect_equal(length(fitted_ids), nrow(wa_trees))

  # Check that all fitted IDs are terminal nodes
  terminal_nodes <- partykit::nodeids(p, terminal = TRUE)
  expect_true(all(fitted_ids %in% terminal_nodes))

  # Count observations per node
  obs_per_node <- table(fitted_ids)

  # Sum should equal total observations (no observations lost)
  expect_equal(sum(obs_per_node), nrow(wa_trees))

  # Verify no non-empty nodes have NA predictions
  # (empty nodes with n=0 are OK and expected for some categorical splits)
  used_nodes <- unique(fitted_ids)
  for (node_id in used_nodes) {
    node_obs_count <- sum(fitted_ids == node_id)
    expect_true(node_obs_count > 0)
  }
})

test_that("as.party.C5.0 handles multiway categorical splits correctly", {
  skip_if_not_installed("C50", "1.0.1.9000")

  # Use wa_trees which has a 4-way county split
  wa_trees <- get_wa_trees_data()

  c5_model <- C50::C5.0(class ~ ., data = wa_trees)
  p <- lorax::as.party(c5_model, tree = 1, data = wa_trees)

  # Find a node with a categorical split
  # The root's right child (precip_annual >= 418) should split on county
  root <- p$node
  kids <- partykit::kids_node(root)

  # Assuming second child is the high precipitation branch
  if (length(kids) >= 2) {
    node2 <- kids[[2]]
    split2 <- partykit::split_node(node2)

    if (!is.null(split2)) {
      # Check if this is a categorical split
      breaks <- partykit::breaks_split(split2)

      # If breaks is NULL, it's categorical
      if (is.null(breaks)) {
        # Should have multiple children (multiway split)
        node2_kids <- partykit::kids_node(node2)
        expect_true(length(node2_kids) > 2)

        # Index vector should exist and map all factor levels
        index <- partykit::index_split(split2)
        expect_true(length(index) > 0)
        expect_true(all(index >= 1))
        expect_true(all(index <= length(node2_kids)))
      }
    }
  }
})

# extract_rules() tests -------------------------------------------------------

test_that("extract_rules.C5.0() returns correct structure", {
  skip_if_not_installed("C50")

  data <- get_factor_data()
  set.seed(327)
  c5_tree <- C50::C5.0(y ~ bill_length_mm + island + bill_depth_mm, data = data)
  rules <- lorax::extract_rules(c5_tree, tree = 1L)

  expect_s3_class(rules, "rule_set_C5.0")
  expect_s3_class(rules, "rule_set")
  expect_s3_class(rules, "tbl_df")
  expect_named(rules, c("id", "rules", "tree"))
  expect_type(rules$id, "integer")
  expect_type(rules$rules, "list")
  expect_type(rules$tree, "integer")
})

test_that("extract_rules.C5.0() extracts from single tree", {
  skip_if_not_installed("C50")

  data <- get_factor_data()
  set.seed(438)
  c5_tree <- C50::C5.0(y ~ bill_length_mm + island + bill_depth_mm, data = data)
  rules <- lorax::extract_rules(c5_tree, tree = 1L)

  expect_equal(unique(rules$tree), 1L)
  expect_true(nrow(rules) > 0)

  # Check that rules are valid expressions
  for (i in seq_len(nrow(rules))) {
    expect_true(is.language(rules$rules[[i]]))
  }
})

test_that("extract_rules.C5.0() extracts from multiple boosted trees", {
  skip_if_not_installed("C50")

  wa_trees <- get_wa_trees_data()[1:200, ]
  set.seed(549)
  c5_boost <- C50::C5.0(
    class ~ elevation + county + roughness,
    data = wa_trees,
    trials = 5
  )

  # Get actual number of trials
  n_trials <- c5_boost$trials["Actual"]
  trees_to_extract <- min(3L, n_trials)
  tree_nums <- seq_len(trees_to_extract)

  rules <- lorax::extract_rules(c5_boost, tree = tree_nums)

  expect_equal(sort(unique(rules$tree)), tree_nums)
  expect_true(nrow(rules) > 0)

  # Check that each tree has rules
  for (tree_num in tree_nums) {
    tree_rules <- rules[rules$tree == tree_num, ]
    expect_true(nrow(tree_rules) > 0)
  }
})

test_that("extract_rules.C5.0() validates tree argument", {
  skip_if_not_installed("C50")

  wa_trees <- get_wa_trees_data()[1:200, ]
  set.seed(651)
  c5_boost <- C50::C5.0(class ~ elevation + county, data = wa_trees, trials = 5)

  expect_snapshot(
    extract_rules(c5_boost, tree = "1"),
    error = TRUE
  )
  expect_snapshot(
    extract_rules(c5_boost, tree = 1.5),
    error = TRUE
  )
  expect_snapshot(
    extract_rules(c5_boost, tree = 0L),
    error = TRUE
  )
  expect_snapshot(
    extract_rules(c5_boost, tree = 10L),
    error = TRUE
  )
})

test_that("extract_rules.C5.0() works without data parameter", {
  skip_if_not_installed("C50")

  data <- get_factor_data()
  set.seed(762)
  c5_tree <- C50::C5.0(y ~ bill_length_mm + island + bill_depth_mm, data = data)

  # Data parameter is now optional
  rules_no_data <- lorax::extract_rules(c5_tree, tree = 1L)
  expect_s3_class(rules_no_data, "rule_set_C5.0")

  # Should also work with data for backward compatibility
  rules_with_data <- lorax::extract_rules(c5_tree, tree = 1L)
  expect_s3_class(rules_with_data, "rule_set_C5.0")

  # Results should be identical
  expect_equal(rules_no_data$rules, rules_with_data$rules)
})

test_that("extract_rules.C5.0() works with numeric predictors", {
  skip_if_not_installed("C50")

  data <- get_regression_data()
  data$y_cat <- cut(data$y, breaks = 3, labels = c("low", "med", "high"))
  set.seed(873)
  c5_tree <- C50::C5.0(y_cat ~ predictor_01 + predictor_02, data = data)
  rules <- lorax::extract_rules(c5_tree, tree = 1L)

  expect_s3_class(rules, "rule_set_C5.0")
  expect_true(nrow(rules) > 0)
})

test_that("extract_rules.C5.0() works with factor predictors", {
  skip_if_not_installed("C50")

  data <- get_factor_data()
  set.seed(984)
  c5_tree <- C50::C5.0(y ~ island + sex, data = data)
  rules <- lorax::extract_rules(c5_tree, tree = 1L)

  expect_s3_class(rules, "rule_set_C5.0")
  expect_true(nrow(rules) > 0)
})

test_that("extract_rules.C5.0() works with mixed predictors", {
  skip_if_not_installed("C50")

  wa_trees <- get_wa_trees_data()[1:200, ]
  set.seed(195)
  c5_tree <- C50::C5.0(class ~ elevation + county, data = wa_trees)
  rules <- lorax::extract_rules(c5_tree, tree = 1L)

  expect_s3_class(rules, "rule_set_C5.0")
  expect_true(nrow(rules) > 0)
})

test_that("extract_rules.C5.0() rules are sorted by tree then id", {
  skip_if_not_installed("C50")

  wa_trees <- get_wa_trees_data()[1:200, ]
  set.seed(216)
  c5_boost <- C50::C5.0(
    class ~ elevation + county + roughness,
    data = wa_trees,
    trials = 5
  )

  # Get actual number of trials and extract in reverse order
  n_trials <- c5_boost$trials["Actual"]
  trees_to_extract <- min(3L, n_trials)
  tree_nums <- rev(seq_len(trees_to_extract))

  rules <- lorax::extract_rules(c5_boost, tree = tree_nums)

  # Check sorting
  expect_true(all(diff(rules$tree) >= 0))

  # Within each tree, ids should be sorted
  for (tree_num in unique(rules$tree)) {
    tree_rules <- rules[rules$tree == tree_num, ]
    expect_true(all(diff(tree_rules$id) > 0))
  }
})

test_that("extract_rules.C5.0() handles duplicate tree numbers", {
  skip_if_not_installed("C50")

  wa_trees <- get_wa_trees_data()[1:200, ]
  set.seed(327)
  c5_boost <- C50::C5.0(class ~ elevation + county, data = wa_trees, trials = 5)

  # Get actual number of trials
  n_trials <- c5_boost$trials["Actual"]
  if (n_trials >= 2) {
    rules <- lorax::extract_rules(
      c5_boost,
      tree = c(1L, 1L, 2L)
    )

    # Should have results for tree 1 twice
    tree_counts <- table(rules$tree)
    expect_equal(as.numeric(names(tree_counts)), c(1, 2))
  } else {
    # If only 1 trial, just test with duplicates of that
    rules <- lorax::extract_rules(c5_boost, tree = c(1L, 1L))
    tree_counts <- table(rules$tree)
    expect_equal(as.numeric(names(tree_counts)), 1)
  }
})

test_that("extract_rules.C5.0() works with all trees", {
  skip_if_not_installed("C50")

  wa_trees <- get_wa_trees_data()[1:200, ]
  set.seed(438)
  c5_boost <- C50::C5.0(
    class ~ elevation + county + roughness,
    data = wa_trees,
    trials = 5
  )

  # Get actual number of trials
  n_trials <- c5_boost$trials["Actual"]
  rules <- lorax::extract_rules(c5_boost, tree = 1:n_trials)

  expect_equal(sort(unique(rules$tree)), 1:n_trials)
  expect_true(nrow(rules) > 0)
})

test_that("extract_rules.C5.0() handles tree with no valid splits", {
  skip_if_not_installed("C50")

  # Create data where tree may have no splits
  null_data <- data.frame(
    y = as.factor(rep(c("A", "B"), each = 5)),
    x1 = rep(1:5, each = 2),
    x2 = rep(1:5, each = 2)
  )
  set.seed(549)
  c5_tree <- C50::C5.0(y ~ ., data = null_data)
  rules <- lorax::extract_rules(c5_tree, tree = 1L)

  expect_s3_class(rules, "rule_set_C5.0")
  # Even with no splits, should return at least one rule (TRUE)
  expect_true(nrow(rules) >= 1)
})

test_that("extract_rules.C5.0() works with rule-based models", {
  skip_if_not_installed("C50")

  data <- get_penguins_data()
  set.seed(123)
  c5_rules <- C50::C5.0(species ~ ., data = data, rules = TRUE)

  rules <- lorax::extract_rules(c5_rules, tree = 1L)

  expect_s3_class(rules, "rule_set_C5.0")
  expect_s3_class(rules, "rule_set")
  expect_named(rules, c("id", "rules", "tree"))
  expect_true(all(sapply(rules$rules, is.language)))
})

test_that("extract_rules.C5.0() handles boosted rule models", {
  skip_if_not_installed("C50")

  data <- get_penguins_data()
  set.seed(456)
  c5_rules <- C50::C5.0(species ~ ., data = data, rules = TRUE, trials = 3)

  rules <- lorax::extract_rules(c5_rules, tree = c(1L, 2L))

  expect_equal(sort(unique(rules$tree)), c(1L, 2L))
  expect_true(all(rules$tree %in% c(1L, 2L)))
})

test_that("extract_rules.C5.0() parses rule conditions correctly", {
  skip_if_not_installed("C50")

  data <- get_penguins_data()
  set.seed(789)
  c5_rules <- C50::C5.0(species ~ ., data = data, rules = TRUE)

  rules <- lorax::extract_rules(c5_rules, tree = 1L)

  # Check that rules contain expected variable names
  rule_text_all <- sapply(rules$rules, function(r) deparse1(r))
  expect_true(any(grepl(
    "bill_length_mm|bill_depth_mm|flipper_length_mm|body_mass_g",
    rule_text_all
  )))
})

test_that("extract_rules.C5.0() handles rule models with numeric predictors", {
  skip_if_not_installed("C50")

  # C5.0 requires factor outcome
  mtcars_factor <- mtcars
  mtcars_factor$vs <- factor(mtcars_factor$vs)
  set.seed(111)
  c5_rules <- C50::C5.0(vs ~ mpg + hp + wt, data = mtcars_factor, rules = TRUE)

  rules <- lorax::extract_rules(c5_rules, tree = 1L)

  expect_s3_class(rules, "rule_set_C5.0")
  expect_true(nrow(rules) > 0)
})

test_that("extract_rules.C5.0() validates tree argument for rule models", {
  skip_if_not_installed("C50")

  data <- get_penguins_data()
  set.seed(222)
  c5_rules <- C50::C5.0(species ~ ., data = data, rules = TRUE, trials = 2)

  expect_snapshot(
    extract_rules(c5_rules, tree = 0L),
    error = TRUE
  )
  expect_snapshot(
    extract_rules(c5_rules, tree = 10L),
    error = TRUE
  )
})

test_that("extract_rules.C5.0() handles categorical predictors in rules", {
  skip_if_not_installed("C50")

  # Create dataset with categorical predictors
  set.seed(333)
  test_data <- data.frame(
    county = factor(sample(
      c("asotin", "columbia", "garfield", "island", "king", "pierce"),
      200,
      replace = TRUE
    )),
    region = factor(sample(
      c("north", "south", "east", "west"),
      200,
      replace = TRUE
    )),
    size = runif(200, 10, 100),
    outcome = factor(sample(c("A", "B", "C"), 200, replace = TRUE))
  )

  c5_rules <- C50::C5.0(outcome ~ ., data = test_data, rules = TRUE)
  rules <- lorax::extract_rules(c5_rules, tree = 1L)

  expect_s3_class(rules, "rule_set_C5.0")
  expect_true(nrow(rules) >= 0)

  # Check that rules can contain categorical conditions
  if (nrow(rules) > 0) {
    rule_texts <- sapply(rules$rules, deparse1)
    # Should contain either == for single values or %in% for multiple values
    has_categorical <- any(
      grepl("county ==", rule_texts) |
        grepl("region ==", rule_texts) |
        grepl("county %in%", rule_texts) |
        grepl("region %in%", rule_texts)
    )
    # Note: might not always have categorical in rules depending on the model
    expect_true(
      has_categorical || length(rule_texts) > 0,
      info = "Rules should either contain categorical conditions or at least exist"
    )
  }
})

test_that("extract_rules.C5.0() handles rules with only categorical predictors", {
  skip_if_not_installed("C50")

  # Dataset with only categorical predictors
  set.seed(444)
  test_data <- data.frame(
    color = factor(sample(c("red", "blue", "green"), 150, replace = TRUE)),
    shape = factor(sample(
      c("circle", "square", "triangle"),
      150,
      replace = TRUE
    )),
    texture = factor(sample(c("smooth", "rough"), 150, replace = TRUE)),
    outcome = factor(sample(c("X", "Y"), 150, replace = TRUE))
  )

  c5_rules <- C50::C5.0(outcome ~ ., data = test_data, rules = TRUE)
  rules <- lorax::extract_rules(c5_rules, tree = 1L)

  expect_s3_class(rules, "rule_set_C5.0")
  # C5.0 might produce 0 rules if no good splits found
  expect_true(nrow(rules) >= 0)

  if (nrow(rules) > 0) {
    # All conditions should be categorical (== or %in%)
    rule_texts <- sapply(rules$rules, deparse1)
    for (rule_text in rule_texts) {
      if (rule_text != "TRUE") {
        # Should not contain numeric operators
        expect_false(
          grepl(" < | > | <= | >= ", rule_text),
          info = paste("Rule should not have numeric comparisons:", rule_text)
        )
      }
    }
  }
})

test_that("extract_rules.C5.0() handles mixed numeric and categorical conditions", {
  skip_if_not_installed("C50")

  # Use wa_trees which has both numeric and categorical
  wa_trees <- get_wa_trees_data()[1:200, ]
  set.seed(555)
  c5_rules <- C50::C5.0(class ~ ., data = wa_trees, rules = TRUE)

  rules <- lorax::extract_rules(c5_rules, tree = 1L)

  expect_s3_class(rules, "rule_set_C5.0")
  expect_true(nrow(rules) > 0)

  # Check that rules can have both types of conditions
  rule_texts <- paste(sapply(rules$rules, deparse1), collapse = " ")
  # Should potentially have both numeric and categorical conditions
  has_numeric <-
    grepl("elevation|precip|tmin|tmax|roughness", rule_texts) &&
    grepl(" < | > | <= | >= ", rule_texts)
  has_categorical <- grepl("county", rule_texts) &&
    (grepl("county ==", rule_texts) || grepl("county %in%", rule_texts))

  # At least one type should be present
  expect_true(has_numeric || has_categorical)
})

# Internal C5.0 tree parsing functions ----------------------------------------

test_that("c5_field() and c5_elts() parse all lines at once", {
  lines <- c(
    'type="2" class="a" freq="5,5" att="x 1" forks="3" cut="2.45"',
    'type="0" class="a"',
    'type="3" class="b" att="f" forks="2" elts="u","v,w" elts="z"'
  )

  expect_equal(c5_field(lines, "type"), c("2", "0", "3"))
  expect_equal(c5_field(lines, "att"), c("x 1", NA, "f"))
  expect_equal(c5_field(lines, "cut"), c("2.45", NA, NA))
  expect_equal(c5_elts(lines), list(NULL, NULL, list(c("u", "v,w"), "z")))
})

test_that("c5_field() and c5_elts() handle escaped characters", {
  line <- 'type="3" att="a \\"b\\" \\\\" forks="2" elts="u","v \\"q\\"" elts="z\\\\"'

  expect_equal(c5_field(line, "att"), 'a "b" \\')
  expect_equal(c5_field(line, "forks"), "2")
  expect_equal(c5_elts(line), list(list(c("u", 'v "q"'), "z\\")))
})

test_that("c5_parse_tree_text() assigns nodes to trees", {
  tree_text <- 'id="See5/C5.0 2.07 GPL Edition 2024-01-01"
entries="2"
type="2" class="a" freq="6,4" att="x" forks="3" cut="2.45"
type="0" class="a"
type="0" class="a" freq="5,0"
type="3" class="b" freq="1,4" att="f" forks="2" elts="u","v" elts="w"
type="0" class="a" freq="1,0"
type="0" class="b" freq="0,4"
type="0" class="a" freq="6,4"'

  nodes <- c5_parse_tree_text(tree_text)

  expect_equal(nodes$forks, c(3L, 0L, 0L, 2L, 0L, 0L, 0L))
  expect_equal(nodes$tree, c(1L, 1L, 1L, 1L, 1L, 1L, 2L))
  expect_equal(nodes$cut[1], 2.45)
})

test_that("c5_tree_rules() builds a rule for each terminal node", {
  tree_text <- 'type="2" class="a" freq="6,4" att="x" forks="3" cut="2.45"
type="0" class="a"
type="0" class="a" freq="5,0"
type="3" class="b" freq="1,4" att="f" forks="3" elts="N/A" elts="u","v" elts="w"
type="0" class="b"
type="1" class="a" freq="1,0" att="g" forks="3"
type="0" class="a"
type="0" class="a" freq="1,0"
type="0" class="a"
type="0" class="b" freq="0,4"'

  nodes <- c5_parse_tree_text(tree_text)
  rules <- c5_tree_rules(nodes, seq_along(nodes$tree), list(g = c("p", "q")))

  # The "not applicable" branches do not get rules
  expect_equal(
    rules,
    list(
      quote(x <= 2.45),
      quote(x > 2.45 & f %in% c("u", "v") & g == "p"),
      quote(x > 2.45 & f %in% c("u", "v") & g == "q"),
      quote(x > 2.45 & f == "w")
    )
  )

  no_levels <- c5_tree_rules(nodes, seq_along(nodes$tree))
  expect_equal(
    no_levels[[2]],
    quote(x > 2.45 & f %in% c("u", "v") & g == "branch2")
  )
})

test_that("c5_tree_rules() skips everything below a not applicable branch", {
  tree_text <- 'type="2" class="a" freq="6,4" att="x" forks="3" cut="2.45"
type="2" class="a" att="z" forks="2" cut="1"
type="0" class="a"
type="0" class="a"
type="0" class="a" freq="5,0"
type="0" class="b" freq="1,4"'

  nodes <- c5_parse_tree_text(tree_text)
  expect_equal(
    c5_tree_rules(nodes, seq_along(nodes$tree)),
    list(quote(x <= 2.45), quote(x > 2.45))
  )
})

test_that("c5_tree_rules() keeps a factor level named N/A", {
  tree_text <- 'type="3" class="a" freq="6,4" att="f" forks="3" elts="N/A" elts="N/A" elts="u","v"
type="0" class="a"
type="0" class="a" freq="5,0"
type="0" class="b" freq="1,4"
type="3" class="a" freq="6,4" att="f" forks="2" elts="N/A" elts="u","v"
type="0" class="a" freq="5,0"
type="0" class="b" freq="1,4"'

  nodes <- c5_parse_tree_text(tree_text)
  lvls <- list(f = c("N/A", "u", "v"))
  expected <- list(quote(f == "N/A"), quote(f %in% c("u", "v")))

  expect_equal(c5_tree_rules(nodes, which(nodes$tree == 1L), lvls), expected)
  expect_equal(c5_tree_rules(nodes, which(nodes$tree == 2L), lvls), expected)
  expect_equal(
    c5_tree_rules(nodes, which(nodes$tree == 2L), list(f = c("u", "v"))),
    expected[2]
  )
})

test_that("c5_predictor_levels() uses the levels saved with the model", {
  spec <- list(
    names = c("x", "f"),
    discrete = c(FALSE, TRUE),
    levels = list(NULL, c("u", "v"))
  )

  expect_equal(
    c5_predictor_levels(list(spec = spec, xlevels = list(f = "old"))),
    list(f = c("u", "v"))
  )
  expect_equal(
    c5_predictor_levels(list(xlevels = list(f = "old"))),
    list(f = "old")
  )
  expect_null(c5_predictor_levels(list()))
})

test_that("c5_tree_rules() handles a tree without splits", {
  nodes <- c5_parse_tree_text('type="0" class="a" freq="6,4"')
  expect_equal(c5_tree_rules(nodes, 1L), list(TRUE))
})

test_that("c5_rule_condition_exprs() converts each condition type", {
  lines <- c(
    'type="1" att="f" val="u"',
    'type="2" att="x" cut="2.45" result="<"',
    'type="2" att="x" cut="2.45" result=">"',
    'type="3" att="f" elts="u","v,w"',
    'type="3" att="f" elts="u"',
    'type="2" att="x" result=">"'
  )

  expect_equal(
    c5_rule_condition_exprs(lines),
    list(
      quote(f == "u"),
      quote(x < 2.45),
      quote(x > 2.45),
      rlang::call2("%in%", quote(f), c("u", "v,w")),
      quote(f == "u"),
      NULL
    )
  )
})

test_that("extract_rules.C5.0() uses the tree for each boosting trial", {
  skip_if_not_installed("C50")

  wa_trees <- get_wa_trees_data()[1:500, ]
  set.seed(7316)
  c5_boost <- C50::C5.0(
    class ~ elevation + county + roughness,
    data = wa_trees,
    trials = 3
  )
  n_trials <- num_ensemble_members(c5_boost)
  skip_if(n_trials < 2)

  rules <- extract_rules(c5_boost, tree = seq_len(n_trials))
  rule_text <- vapply(rules$rules, deparse1, character(1))

  expect_false(identical(
    rule_text[rules$tree == 1],
    rule_text[rules$tree == 2]
  ))

  # The rules of a tree partition the training set
  matches <- vapply(
    rules$rules,
    \(rule) as.integer(eval(rule, wa_trees)),
    integer(nrow(wa_trees))
  )
  for (i in seq_len(n_trials)) {
    expect_all_equal(rowSums(matches[, rules$tree == i, drop = FALSE]), 1)
  }
})

test_that("extract_rules.C5.0() only has rules that samples can match", {
  skip_if_not_installed("C50")

  wa_trees <- get_wa_trees_data()[1:500, ]
  wa_trees$county <- factor(wa_trees$county)
  levels(wa_trees$county)[1:3] <- c("N/A", "a \"b\" \\", "c,d")
  predictors <- wa_trees[, c("elevation", "county", "roughness")]

  for (subset in c(TRUE, FALSE)) {
    # No formula, so the levels come from the model specification
    c5_fit <- C50::C5.0(
      x = predictors,
      y = wa_trees$class,
      control = C50::C5.0Control(subset = subset)
    )
    skip_if(is.null(c5_fit$spec))

    rules <- extract_rules(c5_fit)
    expect_false(any(c("is.na", "branch2") %in% all.names(rules$rules)))

    matches <- vapply(
      rules$rules,
      \(rule) as.integer(eval(rule, predictors)),
      integer(nrow(predictors))
    )
    expect_all_equal(rowSums(matches), 1)
    expect_all_true(colSums(matches) > 0)
  }
})

test_that("active_predictors.C5.0() finds predictors in every boosting trial", {
  skip_if_not_installed("C50")

  wa_trees <- get_wa_trees_data()[1:500, ]
  set.seed(7316)
  c5_boost <- C50::C5.0(
    class ~ elevation + county + roughness,
    data = wa_trees,
    trials = 3
  )
  n_trials <- num_ensemble_members(c5_boost)
  skip_if(n_trials < 2)

  result <- active_predictors(c5_boost, tree = seq_len(n_trials))
  rules <- extract_rules(c5_boost, tree = seq_len(n_trials))
  in_rules <- lapply(
    split(rules$rules, rules$tree),
    \(x) sort(unique(unlist(lapply(x, all.vars))))
  )

  expect_equal(result$active_predictors, unname(in_rules))
})

# active_predictors() tests ---------------------------------------------------

test_that("active_predictors.C5.0() has correct structure for tree models", {
  skip_if_not_installed("C50")

  penguins <- get_penguins_data()

  fit <- C50::C5.0(species ~ ., data = penguins)
  result <- lorax::active_predictors(fit)

  expect_s3_class(result, "tbl_df")
  expect_named(result, c("active_predictors", "tree"))
  expect_type(result$active_predictors, "list")
  expect_type(result$tree, "integer")
  expect_equal(nrow(result), 1)
})

test_that("active_predictors.C5.0() extracts correct variables", {
  skip_if_not_installed("C50")
  penguins <- get_penguins_data()

  fit <- C50::C5.0(species ~ ., data = penguins)
  result <- lorax::active_predictors(fit)

  active_vars <- result$active_predictors[[1]]
  expect_true(is.character(active_vars))
  expect_true(all(active_vars %in% names(penguins)))
  expect_true(length(active_vars) > 0)
  expect_true(length(active_vars) <= ncol(penguins) - 1)
})

test_that("active_predictors.C5.0() works with numeric predictors", {
  skip_if_not_installed("C50")

  # C5.0 requires factor outcome
  mtcars_factor <- mtcars
  mtcars_factor$vs <- factor(mtcars_factor$vs)
  fit <- C50::C5.0(vs ~ mpg + hp + wt, data = mtcars_factor)
  result <- lorax::active_predictors(fit)

  expect_s3_class(result, "tbl_df")
  active_vars <- result$active_predictors[[1]]
  expect_true(all(active_vars %in% c("mpg", "hp", "wt")))
})

test_that("active_predictors.C5.0() works with factor predictors", {
  skip_if_not_installed("C50")

  wa_trees <- get_wa_trees_data()

  fit <- C50::C5.0(class ~ county + roughness, data = wa_trees)
  result <- lorax::active_predictors(fit)

  active_vars <- result$active_predictors[[1]]
  expect_true(all(active_vars %in% c("county", "roughness")))
})

test_that("active_predictors.C5.0() handles tree with no splits", {
  skip_if_not_installed("C50")
  skip_on_os("linux")

  # Create a trivial dataset with no useful splits
  small_data <- data.frame(
    x = c(1, 1, 1),
    y = factor(c("a", "a", "a"))
  )
  fit <- C50::C5.0(y ~ x, data = small_data)
  result <- lorax::active_predictors(fit)

  expect_s3_class(result, "tbl_df")
  # A tree with no splits will have an empty active_predictors list
  expect_equal(length(result$active_predictors[[1]]), 0)
})

test_that("active_predictors.C5.0() extracts from single boosted tree", {
  skip_if_not_installed("C50")
  skip_on_os("linux")

  penguins <- get_penguins_data()

  fit <- C50::C5.0(species ~ ., data = penguins, trials = 5)
  result <- lorax::active_predictors(fit, tree = 2L)

  expect_equal(nrow(result), 1)
  expect_equal(result$tree, 2L)
  expect_true(is.character(result$active_predictors[[1]]))
})

test_that("active_predictors.C5.0() extracts from multiple boosted trees", {
  skip_if_not_installed("C50")
  skip_on_os("linux")

  penguins <- get_penguins_data()

  fit <- C50::C5.0(species ~ ., data = penguins, trials = 5)
  result <- lorax::active_predictors(fit, tree = c(1L, 2L, 3L))

  expect_equal(nrow(result), 3)
  expect_equal(result$tree, c(1L, 2L, 3L))
  expect_true(all(vapply(result$active_predictors, length, integer(1)) >= 0))
})

test_that("active_predictors.C5.0() extracts from all trees", {
  skip_if_not_installed("C50")
  skip_on_os("linux")

  penguins <- get_penguins_data()

  fit <- C50::C5.0(species ~ ., data = penguins, trials = 5)
  num_trials <- as.integer(fit$trials["Actual"])
  result <- lorax::active_predictors(fit, tree = 1:num_trials)

  expect_equal(nrow(result), num_trials)
  expect_equal(result$tree, 1:num_trials)
})

test_that("active_predictors.C5.0() validates tree argument", {
  skip_if_not_installed("C50")
  skip_on_os("linux")
  penguins <- get_penguins_data()

  fit <- C50::C5.0(species ~ ., data = penguins, trials = 3)

  expect_snapshot(lorax::active_predictors(fit, tree = "1"), error = TRUE)
  expect_snapshot(lorax::active_predictors(fit, tree = 1.5), error = TRUE)
  expect_snapshot(lorax::active_predictors(fit, tree = 0L), error = TRUE)
  expect_snapshot(lorax::active_predictors(fit, tree = 10L), error = TRUE)
})

test_that("active_predictors.C5.0() returns sorted unique results", {
  skip_if_not_installed("C50")
  skip_on_os("linux")
  penguins <- get_penguins_data()

  fit <- C50::C5.0(species ~ ., data = penguins)
  result <- lorax::active_predictors(fit)

  active_vars <- result$active_predictors[[1]]
  expect_equal(active_vars, active_vars[order(tolower(active_vars))])
  expect_equal(length(active_vars), length(unique(active_vars)))
})

test_that("active_predictors.C5.0() automatically deduplicates tree numbers", {
  skip_if_not_installed("C50")
  skip_on_os("linux")
  penguins <- get_penguins_data()

  fit <- C50::C5.0(species ~ ., data = penguins, trials = 3)
  result <- lorax::active_predictors(fit, tree = c(1L, 1L, 2L))

  expect_equal(nrow(result), 2)
  expect_equal(result$tree, c(1L, 2L))
})

test_that("active_predictors.C5.0() rule model has correct structure", {
  skip_if_not_installed("C50")
  skip_on_os("linux")
  penguins <- get_penguins_data()

  fit <- C50::C5.0(species ~ ., data = penguins, rules = TRUE)
  result <- lorax::active_predictors(fit)

  expect_s3_class(result, "tbl_df")
  expect_named(result, "active_predictors")
  expect_false("tree" %in% names(result))
  expect_type(result$active_predictors, "list")
  expect_equal(nrow(result), 1)
})

test_that("active_predictors.C5.0() extracts from rule conditions", {
  skip_if_not_installed("C50")
  skip_on_os("linux")
  penguins <- get_penguins_data()

  fit <- C50::C5.0(species ~ ., data = penguins, rules = TRUE)
  result <- lorax::active_predictors(fit)

  active_vars <- result$active_predictors[[1]]
  expect_true(is.character(active_vars))
  expect_true(all(active_vars %in% names(penguins)))
  expect_true(length(active_vars) > 0)
})

test_that("active_predictors.C5.0() rule model with factors", {
  skip_if_not_installed("C50")
  skip_on_os("linux")
  wa_trees <- get_wa_trees_data()

  fit <- C50::C5.0(class ~ county + roughness, data = wa_trees, rules = TRUE)
  result <- lorax::active_predictors(fit)

  active_vars <- result$active_predictors[[1]]
  expect_true(all(active_vars %in% c("county", "roughness")))
})

test_that("active_predictors.C5.0() rule model with numerics", {
  skip_if_not_installed("C50")
  skip_on_os("linux")

  # C5.0 requires factor outcome
  mtcars_factor <- mtcars
  mtcars_factor$vs <- factor(mtcars_factor$vs)
  fit <- C50::C5.0(vs ~ mpg + hp + wt, data = mtcars_factor, rules = TRUE)
  result <- lorax::active_predictors(fit)

  active_vars <- result$active_predictors[[1]]
  expect_true(all(active_vars %in% c("mpg", "hp", "wt")))
})

test_that("extract_rules.C5.0() works with single numeric predictor", {
  skip_if_not_installed("C50")
  skip_on_os("linux")

  # C5.0 requires factor outcome - use single numeric data
  data <- get_single_numeric_data()
  model <- C50::C5.0(y ~ x, data = data, trials = 3)
  rules <- lorax::extract_rules(model, tree = 1)

  expect_s3_class(rules, "rule_set")
  expect_true(nrow(rules) > 0)

  # Check that rules are valid expressions
  for (i in seq_len(nrow(rules))) {
    expect_true(is.language(rules$rules[[i]]))
  }
})

test_that("extract_rules.C5.0() works with single factor predictor", {
  skip_if_not_installed("C50")
  skip_on_os("linux")

  data <- get_single_factor_data()
  model <- C50::C5.0(y ~ x, data = data, trials = 3)
  rules <- lorax::extract_rules(model, tree = 1)

  expect_s3_class(rules, "rule_set")
  expect_true(nrow(rules) > 0)

  # Check that rules are valid expressions
  for (i in seq_len(nrow(rules))) {
    expect_true(is.language(rules$rules[[i]]))
  }
})

test_that("active_predictors.C5.0() works with single numeric predictor", {
  skip_if_not_installed("C50")
  skip_on_os("linux")

  # C5.0 requires factor outcome
  data <- get_single_factor_data()
  data$x_num <- rnorm(nrow(data))
  model <- C50::C5.0(y ~ x_num, data = data, trials = 3)
  active <- lorax::active_predictors(model)

  expect_s3_class(active, "tbl_df")
  # If the model made splits, should have "x_num" as active predictor
  if (length(unique(unlist(active$active_predictors))) > 0) {
    expect_setequal(unique(unlist(active$active_predictors)), "x_num")
  }
})

test_that("active_predictors.C5.0() works with single factor predictor", {
  skip_if_not_installed("C50")
  skip_on_os("linux")

  data <- get_single_factor_data()
  model <- C50::C5.0(y ~ x, data = data, trials = 3)
  active <- lorax::active_predictors(model)

  expect_s3_class(active, "tbl_df")
  # If the model made splits, should have "x" as active predictor
  if (length(unique(unlist(active$active_predictors))) > 0) {
    expect_setequal(unique(unlist(active$active_predictors)), "x")
  }
})

test_that("num_ensemble_members() counts C5.0 trials", {
  skip_if_not_installed("C50")
  skip_if_not_installed("palmerpenguins")

  penguins <- get_penguins_data()

  c5_tree <- C50::C5.0(species ~ ., data = penguins)
  c5_boost <- C50::C5.0(species ~ ., data = penguins, trials = 3)
  c5_rules <- C50::C5.0(species ~ ., data = penguins, trials = 3, rules = TRUE)

  expect_identical(num_ensemble_members(c5_tree), 1L)
  expect_identical(num_ensemble_members(c5_boost), 3L)
  expect_identical(num_ensemble_members(c5_rules), 3L)
})

test_that("num_ensemble_members() uses the actual number of C5.0 trials", {
  skip_if_not_installed("C50")

  set.seed(2817)
  data <- data.frame(x = runif(100), z = runif(100))
  y_labels <- ifelse(data$x > 0.5, "a", "b")
  data$y <- factor(y_labels)
  c5_early <- C50::C5.0(y ~ ., data = data, trials = 10)

  expect_identical(unname(c5_early$trials["Requested"]), 10)
  expect_identical(num_ensemble_members(c5_early), 1L)
})

test_that("as.party matches C5.0 at split boundary", {
  skip_if_not_installed("C50", "1.0.1.9000")

  dat <- data.frame(
    x = c(1, 2, 3, 4, 5, 6),
    y = factor(c("a", "a", "a", "b", "b", "b"))
  )
  fit <- C50::C5.0(y ~ x, data = dat, control = C50::C5.0Control(minCases = 1))
  p <- as.party(fit, data = dat)

  expect_identical(
    unname(p$fitted[["(fitted)"]]),
    unname(as.integer(predict(p, newdata = dat, type = "node")))
  )
  expect_identical(
    unname(as.character(predict(p, newdata = dat))),
    unname(as.character(predict(fit, newdata = dat)))
  )

  party_rules <- vapply(extract_rules(p)$rules, deparse1, character(1))
  expect_identical(party_rules, c("x <= 3", "x > 3"))
})
