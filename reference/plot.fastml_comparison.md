# Plot Method for `fastml_comparison` Objects

Produces a horizontal forest plot of paired fold-level metric
differences (`model_a - model_b`) with confidence intervals from
[`compare_models`](https://selcukorkmaz.github.io/fastml/reference/compare_models.md).

## Usage

``` r
# S3 method for class 'fastml_comparison'
plot(x, ...)
```

## Arguments

- x:

  A `fastml_comparison` object returned by
  [`compare_models`](https://selcukorkmaz.github.io/fastml/reference/compare_models.md).

- ...:

  Additional arguments (currently unused).

## Value

A [`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)
object.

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
p <- plot(cmp)
```
