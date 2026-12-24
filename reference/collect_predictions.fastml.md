# Collect Tidy Predictions from a `fastml` Object

Extracts holdout test-set predictions or out-of-fold (OOF) resampling
predictions from a fitted `fastml` object as a consistent tibble.

## Usage

``` r
# S3 method for class 'fastml'
collect_predictions(x, source = c("holdout", "oof"), models = NULL, ...)
```

## Arguments

- x:

  A fitted `fastml` object returned by
  [`fastml`](https://selcukorkmaz.github.io/fastml/reference/fastml.md).

- source:

  Character string specifying which predictions to extract:

  `"holdout"`

  :   (Default) Holdout test-set predictions.

  `"oof"`

  :   Out-of-fold assessment predictions gathered across resampling
      splits (or outer nested-CV splits).

- models:

  Optional character vector of model names to retain. Accepts full
  `"algorithm (engine)"` keys, base algorithm names, or `"best"`.
  Default `NULL` returns all trained models.

- ...:

  Additional arguments (currently unused).

## Value

A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html)
containing `model`, `algorithm`, `engine`, and the corresponding
prediction columns (including `.fold` and `.row_id` when
`source = "oof"`). When `calibrate_probs` is enabled,
`source = "holdout"` contains post-calibration holdout predictions
whereas `source = "oof"` contains the raw out-of-fold probabilities used
to fit the calibrator.

## Examples

``` r
iris_bin <- iris[iris$Species != "setosa", ]
iris_bin$Species <- factor(iris_bin$Species)
fit <- fastml(
  data = iris_bin,
  label = "Species",
  algorithms = "logistic_reg",
  resampling_method = "cv",
  folds = 3,
  seed = 42
)
#> Warning: glm.fit: algorithm did not converge
#> Warning: glm.fit: fitted probabilities numerically 0 or 1 occurred
#> Warning: glm.fit: algorithm did not converge
#> Warning: glm.fit: fitted probabilities numerically 0 or 1 occurred
#> Warning: glm.fit: algorithm did not converge
#> Warning: glm.fit: fitted probabilities numerically 0 or 1 occurred
#> Warning: glm.fit: algorithm did not converge
#> Warning: glm.fit: fitted probabilities numerically 0 or 1 occurred
head(collect_predictions(fit, source = "oof"))
#> # A tibble: 6 × 9
#>   model           algorithm engine .fold .row_id truth estimate .pred_versicolor
#>   <chr>           <chr>     <chr>  <chr>   <int> <fct> <fct>               <dbl>
#> 1 logistic_reg (… logistic… glm    Fold1       1 vers… versico…                1
#> 2 logistic_reg (… logistic… glm    Fold1       2 vers… versico…                1
#> 3 logistic_reg (… logistic… glm    Fold1       3 vers… versico…                1
#> 4 logistic_reg (… logistic… glm    Fold1       4 vers… versico…                1
#> 5 logistic_reg (… logistic… glm    Fold1       8 vers… versico…                1
#> 6 logistic_reg (… logistic… glm    Fold1       9 vers… versico…                1
#> # ℹ 1 more variable: .pred_virginica <dbl>
```
