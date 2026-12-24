# Print Method for `fastml_comparison` Objects

Print Method for `fastml_comparison` Objects

## Usage

``` r
# S3 method for class 'fastml_comparison'
print(x, digits = 4, ...)
```

## Arguments

- x:

  A `fastml_comparison` object returned by
  [`compare_models`](https://selcukorkmaz.github.io/fastml/reference/compare_models.md).

- digits:

  Integer number of decimal places for formatted numeric columns.
  Default is `4`.

- ...:

  Additional arguments passed to `print.data.frame`.

## Value

Invisibly returns `x`.

## Examples

``` r
fit <- fastml(
  data = mtcars,
  label = "mpg",
  algorithms = c("linear_reg", "xgboost"),
  resampling_method = "cv",
  folds = 4,
  seed = 42
)
cmp <- compare_models(fit)
print(cmp, digits = 3)
#> fastml Model Comparison
#>   Method:     Nadeau-Bengio corrected resampled t-test (r = 0.334)
#>   Metric:     rmse (lower is better; diff = model_a - model_b)
#>   Resampling: cv [v=4, repeats=1, strata=NULL]
#>   Intervals:  95% CI | p-adjustment: holm
#> 
#>  model_a           model_b         folds mean_diff ci                p_value
#>  xgboost (xgboost) linear_reg (lm) 4     -2.857    [-18.293, 12.579] 0.6    
#>  p_adj favors           
#>  0.6   xgboost (xgboost)
```
