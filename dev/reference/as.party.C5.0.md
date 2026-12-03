# Convert C5.0 model to party object

Convert a single tree from a C5.0 decision tree or boosted model to a
party object for use with partykit visualization and analysis tools.

## Usage

``` r
# S3 method for class 'C5.0'
as.party(obj, tree = 1L, data = NULL, ..., trial = NULL)
```

## Arguments

- obj:

  A `C5.0` object from the C50 package.

- tree:

  Integer specifying which tree to convert (1-based indexing, default is
  1). For single tree models, use `tree = 1`. For boosted models with
  `trials > 1`, this selects which boosting iteration to extract.

- data:

  An optional data frame with the predictors and, for models fit with a
  formula, the outcome. It is needed when the training set can no longer
  be found from the model call, such as for models that were fit inside
  of a function. Without the outcome, the party object only has the node
  assignments.

- ...:

  Not currently used.

- trial:

  The zero-based equivalent of `tree`, as used by C50. It is here so
  that
  [`C50::plot.C5.0()`](https://topepo.github.io/C5.0/reference/plot.C5.0.html)
  works when lorax is loaded; use `tree` otherwise.

## Value

A `party` object from the partykit package.

## Details

The conversion is done by the
[`as.party()`](https://rdrr.io/pkg/partykit/man/party-coercion.html)
method in the C50 package (version 1.0.1.9000 or later), which reads the
tree from the saved model. This method only changes the interface so
that it matches the other
[`as.party()`](https://rdrr.io/pkg/partykit/man/party-coercion.html)
methods in lorax: trees are selected with the one-based `tree` argument,
and a value that is larger than the number of boosting trials gives a
warning.

C5.0 trees have branches for "not applicable" values, which data from R
never have. These are not in the party object. Rule-based models cannot
be converted.

## Examples

``` r
if (rlang::is_installed(c("C50 (>= 1.0.1.9000)", "palmerpenguins"))) {
  data(penguins, package = "palmerpenguins")
  penguins <- na.omit(penguins)

  # Single tree model
  set.seed(2847)
  c5_tree <- C50::C5.0(species ~ ., data = penguins)
  party_tree <- as.party(c5_tree, tree = 1L, data = penguins)
  print(party_tree)
  plot(party_tree)

  # Boosted model with multiple trials
  set.seed(5193)
  c5_boost <- C50::C5.0(species ~ ., data = penguins, trials = 3)
  # Extract first boosting iteration
  party_tree1 <- as.party(c5_boost, tree = 1L, data = penguins)
  # Extract third boosting iteration
  party_tree3 <- as.party(c5_boost, tree = 3L, data = penguins)
}
#> 
#> Model formula:
#> species ~ island + bill_length_mm + bill_depth_mm + flipper_length_mm + 
#>     body_mass_g + sex + year
#> 
#> Fitted party:
#> [1] root
#> |   [2] flipper_length_mm <= 206
#> |   |   [3] bill_length_mm <= 43.3
#> |   |   |   [4] bill_length_mm <= 42.3: Adelie (n = 134, err = 0.7%)
#> |   |   |   [5] bill_length_mm > 42.3
#> |   |   |   |   [6] sex in female: Chinstrap (n = 4, err = 0.0%)
#> |   |   |   |   [7] sex in male: Adelie (n = 7, err = 0.0%)
#> |   |   [8] bill_length_mm > 43.3
#> |   |   |   [9] island in Biscoe, Torgersen: Adelie (n = 4, err = 25.0%)
#> |   |   |   [10] island in Dream: Chinstrap (n = 59, err = 1.7%)
#> |   [11] flipper_length_mm > 206
#> |   |   [12] island in Biscoe: Gentoo (n = 118, err = 0.0%)
#> |   |   [13] island in Dream, Torgersen
#> |   |   |   [14] bill_length_mm <= 46.5: Adelie (n = 2, err = 0.0%)
#> |   |   |   [15] bill_length_mm > 46.5: Chinstrap (n = 5, err = 0.0%)
#> 
#> Number of inner nodes:    7
#> Number of terminal nodes: 8

```
