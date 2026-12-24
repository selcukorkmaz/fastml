# Re-exported tidymodels collection generics

These generics are re-exported from tune
([`tune::collect_metrics`](https://tune.tidymodels.org/reference/collect_predictions.html)
and
[`tune::collect_predictions`](https://tune.tidymodels.org/reference/collect_predictions.html))
so that
[`collect_metrics.fastml`](https://selcukorkmaz.github.io/fastml/reference/collect_metrics.fastml.md)
and
[`collect_predictions.fastml`](https://selcukorkmaz.github.io/fastml/reference/collect_predictions.fastml.md)
work seamlessly whether or not tune or tidymodels is attached.
