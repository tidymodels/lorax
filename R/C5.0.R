#' Convert C5.0 model to party object
#'
#' Convert a single tree from a C5.0 decision tree or boosted model to a party
#' object for use with partykit visualization and analysis tools.
#'
#' @param obj A `C5.0` object from the \pkg{C50} package.
#' @param tree Integer specifying which tree to convert (1-based indexing,
#'   default is 1). For single tree models, use `tree = 1`. For boosted models
#'   with `trials > 1`, this selects which boosting iteration to extract.
#' @param data An optional data frame with the predictors and, for models fit
#'   with a formula, the outcome. It is needed when the training set can no
#'   longer be found from the model call, such as for models that were fit
#'   inside of a function. Without the outcome, the party object only has the
#'   node assignments.
#' @param ... Not currently used.
#' @param trial The zero-based equivalent of `tree`, as used by \pkg{C50}. It
#'   is here so that [C50::plot.C5.0()] works when \pkg{lorax} is loaded; use
#'   `tree` otherwise.
#'
#' @return A `party` object from the \pkg{partykit} package.
#'
#' @details
#' The conversion is done by the `as.party()` method in the \pkg{C50} package
#' (version 1.0.1.9000 or later), which reads the tree from the saved model. This
#' method only changes the interface so that it matches the other `as.party()`
#' methods in \pkg{lorax}: trees are selected with the one-based `tree`
#' argument, and a value that is larger than the number of boosting trials
#' gives a warning.
#'
#' C5.0 trees have branches for "not applicable" values, which data from R
#' never have. These are not in the party object. Rule-based models cannot be
#' converted.
#'
#' @examples
#' if (rlang::is_installed(c("C50 (>= 1.0.1.9000)", "palmerpenguins"))) {
#'   data(penguins, package = "palmerpenguins")
#'   penguins <- na.omit(penguins)
#'
#'   # Single tree model
#'   set.seed(2847)
#'   c5_tree <- C50::C5.0(species ~ ., data = penguins)
#'   party_tree <- as.party(c5_tree, tree = 1L, data = penguins)
#'   print(party_tree)
#'   plot(party_tree)
#'
#'   # Boosted model with multiple trials
#'   set.seed(5193)
#'   c5_boost <- C50::C5.0(species ~ ., data = penguins, trials = 3)
#'   # Extract first boosting iteration
#'   party_tree1 <- as.party(c5_boost, tree = 1L, data = penguins)
#'   # Extract third boosting iteration
#'   party_tree3 <- as.party(c5_boost, tree = 3L, data = penguins)
#' }
#'
#' @export
as.party.C5.0 <- function(obj, tree = 1L, data = NULL, ..., trial = NULL) {
  rlang::check_installed("C50 (>= 1.0.1.9000)")

  if (!is.null(trial)) {
    return(C50::as.party.C5.0(obj, trial = trial, data = data))
  }

  # Validate tree parameter
  if (!is.numeric(tree) || length(tree) != 1 || tree != as.integer(tree)) {
    cli::cli_abort(
      "{.arg tree} must be a single integer, not {.obj_type_friendly {tree}}."
    )
  }
  tree <- as.integer(tree)

  if (tree < 1) {
    cli::cli_abort(
      "{.arg tree} must be >= 1, not {tree}."
    )
  }

  # Check if model uses rules (not supported)
  if (!is.null(obj$rules) && nchar(obj$rules) > 0) {
    cli::cli_abort(
      "{.pkg C50} rule-based models are not supported. Use tree-based models only."
    )
  }

  # Validate tree against trials
  num_trials <- num_ensemble_members(obj)
  if (tree > num_trials) {
    cli::cli_warn(
      "{.arg tree} = {tree} exceeds number of trials ({num_trials}). Using {.arg tree} = {num_trials} instead."
    )
    tree <- as.integer(num_trials)
  }

  # C50 counts the trials from zero
  C50::as.party.C5.0(obj, trial = tree - 1L, data = data)
}

# ------------------------------------------------------------------------------
# Vectorized parsing of C5.0 model text
#
# The tree and rule text can have tens of thousands of lines, so each field is
# pulled from all of the lines with one regular expression instead of parsing
# line by line.

# A quoted value. C5.0 writes `"` and `\` inside of a value with a backslash
# in front.
c5_text_value <- '"((?:[^"\\\\]|\\\\.)*)"'

c5_unescape <- function(x) {
  gsub("\\\\(.)", "\\1", x, perl = TRUE)
}

# Value of `key="value"` for each line (NA when the key is absent)
c5_field <- function(lines, key) {
  pattern <- paste0("(?:^| )", key, "=", c5_text_value)
  m <- regexpr(pattern, lines, perl = TRUE)
  start <- attr(m, "capture.start")[, 1]
  stop <- start + attr(m, "capture.length")[, 1] - 1L
  res <- c5_unescape(substring(lines, start, stop))
  res[m < 0] <- NA_character_
  res
}

# Categorical values for each line. A line has one `elts="a","b"` group per
# branch (trees) or a single group (rules), so each element of the result is a
# list of character vectors (or NULL when the line has no groups).
c5_elts <- function(lines) {
  res <- vector("list", length(lines))
  has_elts <- grepl('elts="', lines, fixed = TRUE)
  if (!any(has_elts)) {
    return(res)
  }

  elts_lines <- lines[has_elts]
  group_pattern <- paste0("elts=", c5_text_value, "(?:,", c5_text_value, ")*")
  m <- gregexpr(group_pattern, elts_lines, perl = TRUE)
  groups <- regmatches(elts_lines, m)
  flat <- unlist(groups)
  values <- regmatches(flat, gregexpr(c5_text_value, flat, perl = TRUE))
  values <- lapply(values, \(x) c5_unescape(substring(x, 2L, nchar(x) - 1L)))
  line_id <- rep(seq_along(groups), lengths(groups))
  line_id <- factor(line_id, levels = seq_along(groups))
  res[has_elts] <- unname(split(values, line_id))
  res
}

# Trees are stored in pre-order, one after another with no separator, so the
# tree that a node belongs to is found by counting the branches left to fill.
c5_tree_index <- function(forks) {
  res <- integer(length(forks))
  open <- 0L
  current <- 0L
  for (i in seq_along(forks)) {
    if (open == 0L) {
      current <- current + 1L
      open <- 1L
    }
    res[i] <- current
    open <- open - 1L + forks[i]
  }
  res
}

# Parse the nodes of every tree in the model text
#
# @param tree_text Character string containing the tree(s) in C5.0 format
#
# @return List of equal-length vectors with one element per node: type, att,
#   forks (0 for terminal nodes), cut, elts, and tree
c5_parse_tree_text <- function(tree_text) {
  lines <- trimws(strsplit(tree_text, "\n", fixed = TRUE)[[1]])
  lines <- lines[startsWith(lines, "type=")]

  type <- c5_field(lines, "type")
  forks <- as.integer(c5_field(lines, "forks"))
  forks[is.na(forks) | type == "0"] <- 0L

  list(
    type = type,
    att = c5_field(lines, "att"),
    forks = forks,
    cut = as.numeric(c5_field(lines, "cut")),
    elts = c5_elts(lines),
    tree = c5_tree_index(forks)
  )
}

c5_and <- function(x, y) {
  if (is.null(x)) {
    return(y)
  }
  call("&", x, y)
}

c5_and_all <- function(exprs) {
  if (length(exprs) == 0) {
    return(TRUE)
  }
  Reduce(c5_and, exprs)
}

# Factor levels of the predictors, as a named list. Fits from C50 >= 1.0.0
# store them for all predictors; before that, only the formula method did.
c5_predictor_levels <- function(x) {
  spec <- x$spec
  if (is.null(spec)) {
    return(x$xlevels)
  }
  lvls <- spec$levels
  names(lvls) <- spec$names
  lvls[spec$discrete]
}

# Expression for one branch of a split
#
# Splits have branches for C5.0's "not applicable" value: the first branch of
# a threshold split with three branches and of a split with one branch per
# level, and a first group of levels that is written as "N/A".
# Data from R never have that value (missing values are sent down every
# branch), so no sample can reach these branches.
#
# @param nodes Parsed nodes from c5_parse_tree_text()
# @param row Index of the split node
# @param branch Which branch (1-based)
# @param xlevels Named list of factor levels (or NULL)
#
# @return An expression or, for a "not applicable" branch, NULL
c5_branch_expr <- function(nodes, row, branch, xlevels) {
  att <- nodes$att[row]
  att_sym <- as.symbol(att)
  forks <- nodes$forks[row]

  if (nodes$type[row] == "2") {
    if (forks == 3L) {
      branch <- branch - 1L
    }
    if (branch == 0L) {
      return(NULL)
    }
    if (branch == 1L) {
      return(call("<=", att_sym, nodes$cut[row]))
    }
    return(call(">", att_sym, nodes$cut[row]))
  }

  lvls <- xlevels[[att]]
  groups <- nodes$elts[[row]]
  if (branch <= length(groups)) {
    # Subset split: one group of values per branch
    values <- groups[[branch]]
    if (identical(values, "N/A")) {
      # With an actual level of this name, the first of two such groups is
      # the "not applicable" one
      in_later_group <- branch == 1L && "N/A" %in% unlist(groups[-1])
      if (!("N/A" %in% lvls) || in_later_group) {
        return(NULL)
      }
    }
  } else if (branch == 1L) {
    return(NULL)
  } else if (length(lvls) == forks - 1L) {
    # Discrete split: one branch per factor level
    values <- lvls[branch - 1L]
  } else {
    # The levels are not saved by the x/y method before C50 1.0.0
    values <- paste0("branch", branch)
  }

  if (length(values) == 1L) {
    return(call("==", att_sym, values))
  }
  call("%in%", att_sym, as.call(c(list(quote(c)), as.list(values))))
}

# Rules (one per terminal node) for the nodes of a single tree. Terminal nodes
# below a "not applicable" branch do not get a rule.
#
# @param nodes Parsed nodes from c5_parse_tree_text()
# @param rows Indices of the nodes in the tree, in pre-order
# @param xlevels Named list of factor levels (or NULL)
#
# @return List of expressions
c5_tree_rules <- function(nodes, rows, xlevels = NULL) {
  rules <- list()
  num_rules <- 0L

  # Stack of splits that still have branches to visit
  stack_row <- integer()
  stack_left <- integer()
  stack_path <- list()
  stack_skip <- logical()
  depth <- 0L

  for (i in rows) {
    path <- NULL
    skip <- FALSE
    if (depth > 0L) {
      parent <- stack_row[depth]
      branch <- nodes$forks[parent] - stack_left[depth] + 1L
      skip <- stack_skip[depth]
      if (!skip) {
        branch_expr <- c5_branch_expr(nodes, parent, branch, xlevels)
        if (is.null(branch_expr)) {
          skip <- TRUE
        } else {
          path <- c5_and(stack_path[[depth]], branch_expr)
        }
      }
      stack_left[depth] <- stack_left[depth] - 1L
      if (stack_left[depth] == 0L) {
        depth <- depth - 1L
      }
    }

    if (nodes$forks[i] == 0L) {
      if (!skip) {
        num_rules <- num_rules + 1L
        if (is.null(path)) {
          path <- TRUE
        }
        rules[[num_rules]] <- path
      }
    } else {
      depth <- depth + 1L
      stack_row[depth] <- i
      stack_left[depth] <- nodes$forks[i]
      stack_path[depth] <- list(path)
      stack_skip[depth] <- skip
    }
  }

  rules
}

# ------------------------------------------------------------------------------
# Extract rules from C5.0

# Extract rules from C5.0 rule-based model
#
# @param x C5.0 model object with rules
# @param tree Integer vector of trial numbers to extract
#
# @return Tibble with id, rules, and tree columns
c5_extract_rules_from_rules_text <- function(x, tree) {
  lines <- strsplit(x$rules, "\n", fixed = TRUE)[[1]]

  # Each trial starts with a rules="N" line and each rule with a conds= line
  trial <- cumsum(startsWith(lines, "rules="))
  rule <- cumsum(startsWith(lines, "conds="))

  num_trials <- num_ensemble_members(x)
  missing_trial <- tree[tree > max(trial)]
  if (num_trials > 1 && length(missing_trial) > 0) {
    tree_num <- missing_trial[1]
    cli::cli_abort(
      "Tree {tree_num} not found in rule-based model with {num_trials} trials."
    )
  }

  in_tree <- trial %in% tree
  is_rule <- startsWith(lines, "conds=") & in_tree
  is_cond <- grepl('^type="[123]"', lines) & in_tree

  cond_exprs <- c5_rule_condition_exprs(lines[is_cond])
  is_valid <- lengths(cond_exprs) > 0
  cond_rule <- factor(rule[is_cond][is_valid], levels = rule[is_rule])
  rules <- lapply(split(cond_exprs[is_valid], cond_rule), c5_and_all)

  rule_trial <- trial[is_rule]
  res <- tibble::tibble(
    id = seq_along(rule_trial) - match(rule_trial, rule_trial) + 1L,
    rules = unname(rules),
    tree = rule_trial
  )

  if (anyDuplicated(tree) > 0) {
    res <- res[unlist(lapply(tree, \(i) which(res$tree == i))), ]
  }

  # Combine and format
  res |>
    dplyr::arrange(tree, id) |>
    tibble::new_tibble(class = c("rule_set_C5.0", "rule_set"))
}

# Convert condition lines into expressions (NULL for unusable conditions)
c5_rule_condition_exprs <- function(lines) {
  type <- c5_field(lines, "type")
  att <- c5_field(lines, "att")
  val <- c5_field(lines, "val")
  cut <- as.numeric(c5_field(lines, "cut"))
  result <- c5_field(lines, "result")
  elts <- c5_elts(lines)

  is_numeric <- type == "2" & !is.na(result) & !is.na(cut)
  bad_result <- setdiff(result[is_numeric], c("<", ">", "<=", ">="))
  if (length(bad_result) > 0) {
    result <- bad_result[1]
    cli::cli_abort("Unknown result type: {result}")
  }

  res <- vector("list", length(lines))
  for (i in which(!is.na(att))) {
    att_sym <- as.symbol(att[i])
    if (type[i] == "1") {
      # Type 1: Single categorical value (att="county" val="asotin")
      if (!is.na(val[i])) {
        res[[i]] <- call("==", att_sym, val[i])
      }
    } else if (type[i] == "2") {
      # Type 2: Numeric comparison (att="size" cut="15.6" result="<")
      if (is_numeric[i]) {
        res[[i]] <- call(result[i], att_sym, cut[i])
      }
    } else {
      # Type 3: Multiple categorical values (att="county" elts="asotin","garfield")
      values <- unlist(elts[[i]])
      if (length(values) == 1L) {
        res[[i]] <- call("==", att_sym, values)
      } else if (length(values) > 1L) {
        res[[i]] <- call("%in%", att_sym, values)
      }
    }
  }

  res
}

#' @rdname extract_rules
#' @param tree Integer vector specifying which trees (boosting trials) to
#'   extract rules from. Default is `1L` for the first tree or trial. Values must be
#'   between 1 and the number of actual trials (`x$trials["Actual"]`).
#'   For rule-based models, this parameter refers to the trial number.
#' @export
extract_rules.C5.0 <- function(x, tree = 1L, add_statistics = FALSE, ...) {
  rlang::check_dots_empty()
  check_bool(add_statistics)
  rlang::check_installed("C50")

  # Detect model type
  is_rule_model <- !is.null(x$rules) && nchar(x$rules) > 0

  # Validate tree argument
  tree <- check_tree_type(tree)

  # Validate tree range
  check_tree_range(tree, num_ensemble_members(x), noun = "trials")

  if (is_rule_model) {
    # Parse rule-based models directly
    res <- c5_extract_rules_from_rules_text(x, tree)
    return(maybe_add_rule_statistics(res, add_statistics))
  }

  # Tree-based model: Parse tree text directly without party conversion
  nodes <- c5_parse_tree_text(x$tree)
  xlevels <- c5_predictor_levels(x)

  # Extract rules for each requested tree
  results <- lapply(tree, function(tree_num) {
    rules <- c5_tree_rules(nodes, which(nodes$tree == tree_num), xlevels)
    tibble::tibble(id = seq_along(rules), rules = rules, tree = tree_num)
  })

  # Combine and sort by tree then id
  result_df <- dplyr::bind_rows(results) |>
    dplyr::arrange(tree, id)

  # Add the appropriate S3 classes
  class(result_df) <- c("rule_set_C5.0", "rule_set", class(result_df))

  maybe_add_rule_statistics(result_df, add_statistics)
}

# ------------------------------------------------------------------------------

#' @rdname active_predictors
#' @param tree Integer vector specifying which trees (boosting trials) to
#'   extract active predictors from. Default is `1L` for the first tree.
#'   Values must be between 1 and the number of actual trials
#'   (`x$trials["Actual"]`). Duplicate values are automatically removed.
#'   This parameter is ignored for rule-based models.
#' @export
active_predictors.C5.0 <- function(x, tree = 1L, ...) {
  rlang::check_installed("C50")

  # Detect model type - rule-based models have non-empty rules
  is_rule_model <- !is.null(x$rules) && nchar(x$rules) > 0

  if (is_rule_model) {
    # Extract from the condition lines of the rules
    rules_lines <- strsplit(x$rules, "\n", fixed = TRUE)[[1]]
    rules_lines <- rules_lines[grepl('^type="[123]"', rules_lines)]
    active_vars <- c5_field(rules_lines, "att")
    active_vars <- unique(active_vars[!is.na(active_vars)])
    return(new_active_predictors(active_vars))
  }

  # Tree-based model - validate tree argument
  if (!is.numeric(tree) || !all(tree == as.integer(tree))) {
    cli::cli_abort(
      "{.arg tree} must be an integer vector, not {.obj_type_friendly {tree}}.",
      call = rlang::caller_env()
    )
  }

  tree <- as.integer(tree)
  tree <- unique(tree)

  num_trials <- num_ensemble_members(x)
  if (any(tree < 1L) || any(tree > num_trials)) {
    cli::cli_abort(
      "{.arg tree} values must be between 1 and {num_trials}, not {tree}.",
      call = rlang::caller_env()
    )
  }

  nodes <- c5_parse_tree_text(x$tree)
  is_split <- nodes$forks > 0L & !is.na(nodes$att)

  # Extract active predictors for each requested tree
  results <- lapply(tree, function(tree_num) {
    active_vars <- nodes$att[is_split & nodes$tree == tree_num]
    new_active_predictors(active_vars, tree = tree_num)
  })

  # Combine results and sort by tree
  dplyr::bind_rows(results) |>
    dplyr::arrange(tree)
}

# ------------------------------------------------------------------------------

#' @rdname num_ensemble_members
#' @export
num_ensemble_members.C5.0 <- function(x, ...) {
  as.integer(unname(x$trials["Actual"]))
}
