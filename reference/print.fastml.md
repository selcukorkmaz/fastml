# Print Method for `fastml` Objects

Displays a concise overview of a fitted `fastml` workflow, including the
task, data split sizes, resampling design, probability calibration and
threshold configuration (when active), trained models, and primary
selection and holdout metrics for the best model.

## Usage

``` r
# S3 method for class 'fastml'
print(x, ...)
```

## Arguments

- x:

  A fitted `fastml` object returned by
  [`fastml`](https://selcukorkmaz.github.io/fastml/reference/fastml.md).

- ...:

  Additional arguments (currently unused).

## Value

Invisibly returns `x`.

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
print(fit)
#> fastml object
#>   Task:        classification (binary; positive class: 'versicolor')
#>   Data:        80 train / 20 test rows
#>   Resampling:  cv [v=3, repeats=1, strata=Species]
#>   Models:      1 trained (logistic_reg (glm))
#>   Selection:   resampling by roc_auc
#>   Best model:  logistic_reg (glm)
#>                CV roc_auc:       0.9579 (SD 0.0374)
#>                Holdout roc_auc:  0.9000
#> 
#> Use summary(x) for tables, collect_metrics(x) for tidy metrics, or compare_models(x) for fold comparisons.
```
