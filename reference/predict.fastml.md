# Predict method for fastml objects

Generates predictions from a trained `fastml` object on new data.
Supports both single-model and multi-model workflows across
classification, regression, and survival tasks with optional
post-processing and verbosity.

## Usage

``` r
# S3 method for class 'fastml'
predict(
  object,
  newdata,
  type = "auto",
  model_name = NULL,
  verbose = FALSE,
  postprocess_fn = NULL,
  eval_time = NULL,
  calibrated = TRUE,
  ...
)
```

## Arguments

- object:

  A fitted `fastml` object created by
  [`fastml`](https://selcukorkmaz.github.io/fastml/reference/fastml.md).

- newdata:

  A data frame or tibble containing new predictor data for which to
  generate predictions.

- type:

  Type of prediction to return. One of `"auto"` (default), `"class"`,
  `"prob"`, `"numeric"`, `"survival"`, or `"risk"`.

  - `"auto"`: chooses `"class"` for classification, `"numeric"` for
    regression, and `"survival"` for survival.

  - `"prob"`: returns class probabilities (only for classification).

  - `"class"`: returns predicted class labels. When a binary model was
    fitted with `calibrate_probs` or a tuned/custom `class_threshold`,
    probabilities are calibrated (when `calibrated = TRUE`) and
    thresholded using the stored out-of-fold or fixed cutoff.

  - `"numeric"`: returns predicted numeric values (for regression).

  - `"survival"`: returns survival probabilities at the supplied
    `eval_time` horizons (for survival tasks).

  - `"risk"`: returns risk scores where higher values indicate higher
    hazard / worse survival (for survival tasks).

- model_name:

  (Optional) Name(s) of specific model(s) to use (exact display name,
  canonical algorithm name, or `"best"`). When omitted, predicts with
  `object$best_model`.

- verbose:

  Logical; if `TRUE`, prints progress messages showing which models are
  used during prediction.

- postprocess_fn:

  (Optional) A function to apply to the final predictions (e.g., inverse
  transforms, thresholding).

- eval_time:

  Optional numeric vector of time points (on the original time scale) at
  which to return survival probabilities when `type = "survival"`.
  Required for survival tasks when requesting survival curves.

- calibrated:

  Logical; if `TRUE` (default) and the `fastml` object was fitted with
  `calibrate_probs` (`"platt"` or `"isotonic"`), applies the stored
  out-of-fold probability calibrator before returning probabilities or
  thresholded class predictions. Set to `FALSE` to obtain raw
  uncalibrated probabilities (and, for `type = "class"` with a tuned
  threshold, apply the corresponding uncalibrated threshold rather than
  the calibrated cutoff).

- ...:

  Additional arguments (currently unused).

## Value

A vector of predictions, or a named list of predictions (if multiple
models are used). If \`postprocess_fn\` is supplied, its output will be
returned instead.
