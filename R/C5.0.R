#' Convert C5.0 model to party object
#'
#' Convert a single tree from a C5.0 decision tree or boosted model to a party
#' object for use with partykit visualization and analysis tools.
#'
#' @param obj A `C5.0` object from the \pkg{C50} package.
#' @param tree Integer specifying which tree to convert (1-based indexing,
#'   default is 1). For single tree models, use `tree = 1`. For boosted models
#'   with `trials > 1`, this selects which boosting iteration to extract.
#' @param data Data.frame containing the training data, including both predictors
#'   and response variable. Required for proper party object creation with fitted
#'   values and node summaries.
#' @param ... Not currently used.
#'
#' @return A `party` object from the \pkg{partykit} package.
#'
#' @details
#' ## C5.0 tree storage format
#'
#' The \pkg{C50} package stores trees in a custom text format in `obj$tree`. This
#' format uses indented lines with key-value pairs:
#' - `type="2"`: Internal node with split
#' - `type="0"`: Terminal/leaf node
#' - `att="VariableName"`: Attribute/variable to split on
#' - `forks="n"`: Number of branches (2+ for numeric, can be 4+ for categorical)
#' - `cut="threshold"`: Numeric threshold for split
#' - `class="ClassName"`: Predicted class
#' - `freq="n1,n2,n3"`: Frequency of each class at node
#'
#' ## Boosting and trials
#'
#' - Single tree models (`trials = 1`): Only `tree = 1` is valid
#' - Boosted models (`trials > 1`): Multiple sequential trees available
#' - The `tree` parameter maps to trial/iteration number
#' - Each boosting trial produces one tree
#'
#' ## Tree structure
#'
#' - Trees stored as sequential lines in pre-order (parent, then children)
#' - No indentation used - hierarchy determined by fork counts
#' - Numeric ternary splits: <= threshold, missing, > threshold
#' - Categorical multiway splits: one branch per level group
#'
#' ## Split encoding
#'
#' - Numeric splits: typically binary (<=, >) or ternary (<=, missing, >)
#' - Ternary numeric splits are simplified to binary by omitting the missing
#'   branch
#' - Categorical splits: can have 2+ branches, one for each level group
#' - Multiway categorical splits are preserved in the party object
#'
#' ## Variable names
#'
#' - `obj$predictors` contains ordered list of predictor variable names
#' - `att` attribute in tree text references these by name
#' - Map to 1-based indices for \pkg{partykit}
#'
#' ## Important limitations
#'
#' - \pkg{C50}'s text format is complex and may vary by version
#' - Ternary numeric splits simplified to binary (missing value branch omitted)
#' - Rule-based models (`obj$rules != ""`) not supported
#' - Some terminal nodes may have n=0 (empty branches where no observations fall)
#'
#' @examples
#' if (rlang::is_installed(c("C50", "palmerpenguins"))) {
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
as.party.C5.0 <- function(obj, tree = 1L, data = NULL, ...) {
  rlang::check_installed("C50")

  # Require data parameter
  if (is.null(data)) {
    cli::cli_abort(
      "{.arg data} is required for {.fn as.party.C5.0}.",
      "i" = "Provide the training data to create a valid party object with fitted values."
    )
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

  # Parse tree text format
  tree_text <- obj$tree
  if (is.null(tree_text) || nchar(tree_text) == 0) {
    cli::cli_abort(
      "{.pkg C50} model does not contain tree structure."
    )
  }

  # Parse the C5.0 tree format
  tree_lines <- strsplit(tree_text, "\n")[[1]]

  # Get variable names
  var_names <- obj$predictors

  # Get original training data first (needed for factor levels)
  orig_data <- validate_and_select_data(
    data,
    var_names,
    preserve_extra = TRUE
  )

  # Parse tree structure based on model type
  # - Boosted models (num_trials > 1): Multiple trees concatenated in tree_text
  #   Need to locate and extract the specific tree requested
  # - Single tree models (num_trials == 1): Tree text contains only one tree
  #   Can parse directly without needing to locate specific tree position
  if (num_trials > 1) {
    # Boosted model: locate the start of the requested tree
    # Skip header lines and previous trees to find where our tree begins
    tree_start_idx <- c5_find_tree_start(
      tree_lines,
      tree,
      var_names,
      obj$levels,
      orig_data
    )

    if (is.null(tree_start_idx)) {
      cli::cli_abort(
        "Could not locate tree {tree} in boosted {.pkg C50} model tree structure."
      )
    }

    # Parse from the located starting position
    root_node <- c5_parse_tree_at_index(
      tree_lines,
      tree_start_idx,
      var_names,
      obj$levels,
      orig_data
    )
  } else {
    # Single tree model: parse the entire tree text
    # tree_start_idx not needed since there's only one tree
    root_node <- c5_parse_tree_lines(
      tree_lines,
      var_names,
      obj$levels,
      orig_data
    )
  }

  if (is.null(root_node)) {
    cli::cli_abort(
      "Failed to parse {.pkg C50} tree structure. Tree format may not be supported."
    )
  }

  # Assign sequential IDs
  root_node <- assign_node_ids(root_node)$node

  # Create terms object
  terms <- obj$Terms
  if (is.null(terms) && nrow(orig_data) > 0) {
    formula <- stats::as.formula(paste(
      "~",
      paste(var_names, collapse = " + ")
    ))
    terms <- stats::terms(formula, data = orig_data)
  }

  # Create fitted values structure
  fitted <- NULL
  if (!is.null(orig_data) && nrow(orig_data) > 0) {
    # Compute which terminal node each observation belongs to
    fitted_ids <- compute_fitted_node_ids(
      root_node,
      orig_data[, var_names, drop = FALSE]
    )

    # Get response from data
    # C5.0 has Terms which we can use to extract response
    response <- NULL
    if (!is.null(obj$Terms)) {
      # Get response name from terms
      response_name <- all.vars(obj$Terms)[attr(obj$Terms, "response")]
      if (length(response_name) > 0 && response_name %in% names(orig_data)) {
        response <- orig_data[[response_name]]
      }
    }

    fitted <- create_fitted_dataframe(fitted_ids, response)
  }

  # Create party object
  party_obj <- create_party_object(
    node = root_node,
    data = orig_data,
    fitted = fitted,
    terms = terms,
    info = list(method = "C5.0", tree = tree)
  )

  # Set class to constparty if we have response data
  if (!is.null(fitted) && "(response)" %in% names(fitted)) {
    class(party_obj) <- c("constparty", "party")
  }

  party_obj
}

# Internal helper to parse C5.0 tree text format
#
# C5.0 stores trees as indented text with key="value" pairs.
# This parser handles basic tree structures.
#
# @param tree_lines Character vector of tree text lines
# @param var_names Character vector of variable names
# @param class_levels Character vector of class labels
# @param data Data.frame with training data (for factor levels)
#
# @return A partynode object or NULL if parsing fails
c5_parse_tree_lines <- function(tree_lines, var_names, class_levels, data) {
  # Remove empty lines and trim
  tree_lines <- tree_lines[nchar(trimws(tree_lines)) > 0]

  # Find the actual tree start (after header)
  start_idx <- 1
  for (i in seq_along(tree_lines)) {
    if (grepl("type=", tree_lines[i])) {
      start_idx <- i
      break
    }
  }

  if (start_idx > length(tree_lines)) {
    return(NULL)
  }

  # Parse recursively from start
  result <- c5_parse_node_recursive(
    tree_lines,
    start_idx,
    indent_level = 0,
    var_names,
    class_levels,
    data
  )

  result$node
}

# Internal helper to recursively parse C5.0 tree nodes
#
# @param tree_lines Character vector of all tree lines
# @param line_idx Current line index (1-based)
# @param indent_level Expected indentation level
# @param var_names Character vector of variable names
# @param class_levels Character vector of class labels
# @param data Data.frame with training data (for factor levels)
#
# @return List with elements:
#   - node: A partynode object
#   - next_line: Integer, index of next line to process
c5_parse_node_recursive <- function(
  tree_lines,
  line_idx,
  indent_level,
  var_names,
  class_levels,
  data
) {
  if (line_idx > length(tree_lines)) {
    return(NULL)
  }

  line <- tree_lines[line_idx]

  # Parse attributes from line (key="value" pairs)
  attrs <- c5_parse_attributes(line)

  # Determine node type
  node_type <- attrs$type
  if (is.null(node_type)) {
    return(NULL)
  }

  # Type "0" is terminal, "1"/"2"/"3" are internal splits
  if (node_type == "0") {
    # Terminal node - no info for constparty
    return(list(
      node = partykit::partynode(id = 1L),
      next_line = line_idx + 1L
    ))
  } else if (node_type %in% c("1", "2", "3")) {
    # Internal split node (numeric or categorical)
    split_var <- attrs$att
    split_cut <- as.numeric(attrs$cut)
    forks <- as.numeric(attrs$forks)

    if (is.null(split_var)) {
      cli::cli_abort(
        "Invalid split at line {line_idx}: missing att."
      )
    }

    # Map variable name to index
    varid <- which(var_names == split_var)
    if (length(varid) == 0) {
      cli::cli_abort(
        "Variable {split_var} not found in predictors."
      )
    }

    # Check if we have elts (categorical split with level groups)
    elts_groups <- attrs$elts

    # Create appropriate split
    if (!is.null(elts_groups) && length(elts_groups) > 0) {
      # Categorical split: create partysplit with index vector
      # elts_groups is a character vector where each element contains
      # comma-separated factor levels for one child

      # Get factor levels from data
      var_levels <- levels(data[[split_var]])
      if (is.null(var_levels)) {
        # Not a factor - treat as numeric split
        if (is.null(split_cut) || length(split_cut) == 0 || is.na(split_cut)) {
          split_cut <- 0
        }
        split <- build_partysplit(varid, split_cut, right = FALSE)
      } else {
        # Parse elts groups and create index vector
        # Initialize with 1s (not 0s) so unassigned levels default to child 1
        split_index <- rep(1L, length(var_levels))

        for (child_num in seq_along(elts_groups)) {
          # Split on commas to get individual levels
          levels_in_group <- strsplit(elts_groups[child_num], ",")[[1]]

          # Find matching levels in var_levels
          for (level in levels_in_group) {
            level_idx <- match(level, var_levels)
            if (!is.na(level_idx)) {
              split_index[level_idx] <- child_num
            }
          }
        }

        # Create categorical partysplit
        split <- partykit::partysplit(
          varid = as.integer(varid),
          breaks = NULL,
          index = split_index
        )
      }
    } else {
      # Numeric split
      if (is.null(split_cut) || length(split_cut) == 0 || is.na(split_cut)) {
        split_cut <- 0
      }
      split <- build_partysplit(varid, split_cut, right = FALSE)
    }

    # Parse children
    # C5.0 can have multiple branches:
    # - Numeric splits (type=2): typically 3 forks (<=, missing, >)
    # - Categorical splits (type=1/3): can have many forks (one per group)
    # For numeric ternary splits, we simplify to binary by skipping the middle child
    # For categorical splits, we keep all children to preserve the multiway split

    next_line <- line_idx + 1L

    # Determine number of children
    if (is.na(forks)) {
      num_children <- 2
    } else {
      num_children <- as.integer(forks)
    }

    # Check if this is a categorical split (type 1 or 3)
    is_categorical <- node_type %in% c("1", "3")

    # Parse all children first
    all_children <- list()
    for (i in seq_len(num_children)) {
      if (next_line > length(tree_lines)) {
        break
      }

      child_result <- c5_parse_node_recursive(
        tree_lines,
        next_line,
        indent_level + 1,
        var_names,
        class_levels,
        data
      )

      if (is.null(child_result)) {
        break
      }

      all_children[[i]] <- child_result$node
      next_line <- child_result$next_line
    }

    # Decide which children to keep
    if (is_categorical || num_children > 3) {
      # Categorical splits or multi-way splits: keep all children
      children <- all_children
    } else if (num_children == 3) {
      # Numeric ternary split: simplify to binary by keeping first and last
      # (middle child is typically for missing values)
      if (length(all_children) >= 2) {
        children <- list(
          all_children[[1]],
          all_children[[length(all_children)]]
        )
      } else {
        children <- all_children
      }
    } else {
      # Binary split: keep all (should be 2 children)
      children <- all_children
    }

    # Handle edge cases with fewer children
    # C5.0 sometimes creates degenerate splits where one branch may be missing
    if (length(children) == 0) {
      # No children parsed - treat as terminal
      return(list(
        node = partykit::partynode(id = 1L),
        next_line = next_line
      ))
    } else if (length(children) == 1) {
      # Only one child - this is a degenerate case
      # Create a dummy terminal node for the missing child
      dummy_terminal <- partykit::partynode(id = 1L)
      # Add dummy as second child
      children[[2]] <- dummy_terminal
    }

    return(list(
      node = partykit::partynode(
        id = 1L,
        split = split,
        kids = children
      ),
      next_line = next_line
    ))
  } else {
    # Unknown node type
    return(NULL)
  }
}

# Internal helper to parse key="value" attributes from C5.0 tree line
#
# @param line Character string containing key="value" pairs
#
# @return Named list of attribute values
# Note: For "elts" keys (categorical splits), each elts group is stored separately
c5_parse_attributes <- function(line) {
  attrs <- list()

  # First, extract elts groups specially (they have comma-separated quoted strings)
  elts_pattern <- 'elts="[^"]*"(,"[^"]*")*'
  elts_matches <- gregexpr(elts_pattern, line, perl = TRUE)
  elts_data <- regmatches(line, elts_matches)[[1]]

  if (length(elts_data) > 0) {
    # Parse each elts group
    elts_groups <- character(length(elts_data))
    for (i in seq_along(elts_data)) {
      # Extract all quoted strings after elts=
      # Remove "elts=" prefix
      group_str <- sub("^elts=", "", elts_data[i])
      # Extract all quoted strings
      quoted_matches <- gregexpr('"([^"]*)"', group_str, perl = TRUE)
      quoted_data <- regmatches(group_str, quoted_matches)[[1]]
      # Remove quotes
      levels_in_group <- gsub('"', '', quoted_data)
      # Store as comma-separated string
      elts_groups[i] <- paste(levels_in_group, collapse = ",")
    }
    attrs$elts <- elts_groups
  }

  # Now parse other key="value" pairs (excluding elts which we already handled)
  kv_pattern <- '(\\w+)="([^"]*)"'
  matches <- gregexpr(kv_pattern, line, perl = TRUE)
  match_data <- regmatches(line, matches)[[1]]

  for (match in match_data) {
    # Skip if this is part of an elts group
    if (grepl("^elts=", match)) {
      next
    }

    # Extract key and value
    parts <- regmatches(match, regexec(kv_pattern, match))[[1]]
    if (length(parts) == 3) {
      key <- parts[2]
      value <- parts[3]
      attrs[[key]] <- value
    }
  }

  attrs
}

# Find the starting line index for a specific tree in boosted C5.0 models
#
# @param tree_lines Character vector of all tree lines
# @param tree_num Which tree to find (1-based)
# @param var_names Character vector of variable names (needed for parsing)
# @param class_levels Character vector of class labels (needed for parsing)
# @param data Data.frame with training data (for factor levels)
#
# @return Integer line index where the tree starts, or NULL if not found
c5_find_tree_start <- function(
  tree_lines,
  tree_num,
  var_names,
  class_levels,
  data
) {
  # Skip header lines (id and entries lines)
  current_line <- 1
  while (
    current_line <= length(tree_lines) &&
      !grepl("type=", tree_lines[current_line])
  ) {
    current_line <- current_line + 1
  }

  if (current_line > length(tree_lines)) {
    return(NULL)
  }

  # If we want tree 1, return the first tree start
  if (tree_num == 1) {
    return(current_line)
  }

  # Otherwise, skip through (tree_num - 1) trees
  trees_skipped <- 0
  while (trees_skipped < (tree_num - 1) && current_line <= length(tree_lines)) {
    # Parse one tree to find where it ends
    result <- c5_parse_node_recursive(
      tree_lines,
      current_line,
      indent_level = 0,
      var_names = var_names,
      class_levels = class_levels,
      data = data
    )

    if (is.null(result)) {
      return(NULL)
    }

    trees_skipped <- trees_skipped + 1
    current_line <- result$next_line

    # Skip any empty lines between trees
    while (
      current_line <= length(tree_lines) &&
        nchar(trimws(tree_lines[current_line])) == 0
    ) {
      current_line <- current_line + 1
    }
  }

  if (
    current_line > length(tree_lines) ||
      !grepl("type=", tree_lines[current_line])
  ) {
    return(NULL)
  }

  current_line
}

# Parse a C5.0 tree starting from a specific line index
#
# @param tree_lines Character vector of all tree lines
# @param start_idx Line index to start parsing from (1-based)
# @param var_names Character vector of variable names
# @param class_levels Character vector of class labels
# @param data Data.frame with training data (for factor levels)
#
# @return A partynode object or NULL if parsing fails
c5_parse_tree_at_index <- function(
  tree_lines,
  start_idx,
  var_names,
  class_levels,
  data
) {
  if (start_idx > length(tree_lines)) {
    return(NULL)
  }

  # Parse recursively from start index
  result <- c5_parse_node_recursive(
    tree_lines,
    start_idx,
    indent_level = 0,
    var_names,
    class_levels,
    data
  )

  if (is.null(result)) {
    return(NULL)
  }

  result$node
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
