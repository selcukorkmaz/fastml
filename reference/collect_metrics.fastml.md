# Collect Tidy Performance Metrics from a `fastml` Object

Extracts holdout, aggregated cross-validation, or fold-level performance
metrics from a fitted `fastml` object as a consistent tibble across
single-engine and multi-engine fits.

## Usage

``` r
# S3 method for class 'fastml'
collect_metrics(
  x,
  source = c("holdout", "cv", "folds"),
  models = NULL,
  metrics = NULL,
  ...
)
```

## Arguments

- x:

  A fitted `fastml` object returned by
  [`fastml`](https://selcukorkmaz.github.io/fastml/reference/fastml.md).

- source:

  Character string specifying which metrics to extract:

  `"holdout"`

  :   (Default) Final holdout test-set metrics.

  `"cv"`

  :   Aggregated cross-validation (or outer nested-CV) mean, standard
      deviation, and standard error across folds.

  `"folds"`

  :   Per-fold resampling (or outer nested-CV) metrics.

- models:

  Optional character vector of model names to retain. Accepts full
  `"algorithm (engine)"` keys, base algorithm names, or `"best"`.
  Default `NULL` returns all trained models.

- metrics:

  Optional character vector of metric names (e.g.,
  `c("roc_auc", "brier_score")`) to retain. Default `NULL` returns all
  computed metrics.

- ...:

  Additional arguments (currently unused).

## Value

A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html)
containing standardized model identifiers (`model`, `algorithm`,
`engine`, `is_best`) and performance metric columns. When
`calibrate_probs` is enabled, `source = "holdout"` reflects calibrated
holdout probabilities whereas `source = "cv"` and `source = "folds"`
reflect pre-calibration out-of-fold metrics.

## Examples

``` r
fit <- fastml(
  data = mtcars,
  label = "mpg",
  algorithms = "linear_reg",
  resampling_method = "cv",
  folds = 3,
  seed = 42
)
collect_metrics(fit, source = "holdout")
#> # A tibble: 4 × 10
#>   model      algorithm engine .metric .estimator .estimate .lower .upper .n_boot
#>   <chr>      <chr>     <chr>  <chr>   <chr>          <dbl>  <dbl>  <dbl>   <int>
#> 1 linear_re… linear_r… lm     rmse    standard       4.88      NA     NA       0
#> 2 linear_re… linear_r… lm     rsq     standard       0.493     NA     NA       0
#> 3 linear_re… linear_r… lm     rsq_tr… standard       0.482     NA     NA       0
#> 4 linear_re… linear_r… lm     mae     standard       3.96      NA     NA       0
#> # ℹ 1 more variable: is_best <lgl>
collect_metrics(fit, source = "cv")
#> # A tibble: 4 × 10
#>   model      algorithm engine .metric .estimator .estimate std_dev std_err     n
#>   <chr>      <chr>     <chr>  <chr>   <chr>          <dbl>   <dbl>   <dbl> <int>
#> 1 linear_re… linear_r… lm     mae     standard    3.35      1.13    0.650      3
#> 2 linear_re… linear_r… lm     rmse    standard    4.19      1.35    0.777      3
#> 3 linear_re… linear_r… lm     rsq     standard    0.810     0.0903  0.0522     3
#> 4 linear_re… linear_r… lm     rsq_tr… standard   -0.000828  1.19    0.687      3
#> # ℹ 1 more variable: is_best <lgl>
```
