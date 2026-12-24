# Paired Statistical Comparison of Resampled Models

Compares models trained inside a single
[`fastml`](https://selcukorkmaz.github.io/fastml/reference/fastml.md)
call using paired fold-level performance metrics. Because
cross-validation folds share training observations, a naive paired
*t*-test underestimates variance and inflates false-positive rates; by
default `compare_models()` uses the Nadeau and Bengio (2003)
variance-corrected resampled *t*-test (\\\widehat{\mathrm{Var}}(\bar{d})
= (1/J + r) s_d^2\\, where \\r = \overline{n\_{\mathrm{assess}} /
n\_{\mathrm{analysis}}}\\ approximates \\\rho / (1 - \rho)\\). A paired
Wilcoxon signed-rank test (with Hodges-Lehmann location estimate) is
also available.

## Usage

``` r
compare_models(
  object,
  metric = NULL,
  reference = "best",
  method = c("nadeau_bengio", "wilcoxon"),
  conf_level = 0.95,
  p_adjust = "holm",
  ...
)
```

## Arguments

- object:

  A fitted `fastml` object trained with resampling enabled (at least two
  models with fold-level metrics).

- metric:

  Character string naming the metric to compare. Defaults to the primary
  selection metric stored in `object$metric`.

- reference:

  Controls which model pairs are tested:

  `"best"`

  :   (Default) Compares the selected best model against every other
      trained model.

  `"all"`

  :   Performs all pairwise comparisons among trained models.

  Model name

  :   A specific `"algorithm (engine)"` key or unique base algorithm
      name to use as the reference model.

- method:

  Statistical test to apply to paired fold differences
  (`model_a - model_b`): `"nadeau_bengio"` (default) or `"wilcoxon"`.

- conf_level:

  Confidence level for the difference interval, strictly between 0
  and 1. Default is `0.95`.

- p_adjust:

  Method for multiple-testing p-value adjustment passed to
  [`p.adjust`](https://rdrr.io/r/stats/p.adjust.html). Default is
  `"holm"`.

- ...:

  Additional arguments (currently unused).

## Value

A tibble of class `"fastml_comparison"` with one row per tested model
pair and columns `model_a`, `model_b`, `metric`, `n_folds`, `mean_a`,
`mean_b`, `mean_diff`, `estimate` (equal to `mean_diff` for
`"nadeau_bengio"` and the Hodges-Lehmann pseudomedian for `"wilcoxon"`),
`se_diff` (`NA` for `"wilcoxon"`), `conf_low`, `conf_high`, `statistic`,
`df`, `p_value`, `p_adj`, and `favors`.

## References

Nadeau, C., & Bengio, Y. (2003). Inference for the generalization error.
*Machine Learning*, 52(3), 239–281.

Bouckaert, R. R., & Frank, E. (2004). Evaluating the replicability of
significance tests for comparing learning algorithms. *PAKDD 2004*,
Lecture Notes in Computer Science, 3056, 3–12.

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
print(cmp)
#> fastml Model Comparison
#>   Method:     Nadeau-Bengio corrected resampled t-test (r = 0.334)
#>   Metric:     rmse (lower is better; diff = model_a - model_b)
#>   Resampling: cv [v=4, repeats=1, strata=NULL]
#>   Intervals:  95% CI | p-adjustment: holm
#> 
#>  model_a           model_b         folds mean_diff ci                  p_value
#>  xgboost (xgboost) linear_reg (lm) 4     -2.8569   [-18.2929, 12.5791] 0.597  
#>  p_adj favors           
#>  0.597 xgboost (xgboost)
```
