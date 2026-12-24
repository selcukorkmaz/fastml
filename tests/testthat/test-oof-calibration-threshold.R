test_that("guarded resampling stores out-of-fold predictions for classification and regression", {
  data(iris)
  bin <- iris[iris$Species != "setosa", ]
  bin$Species <- droplevels(bin$Species)

  fit_cls <- suppressWarnings(fastml(
    data = bin,
    label = "Species",
    algorithms = c("logistic_reg", "xgboost"),
    resampling_method = "cv",
    folds = 4,
    seed = 42
  ))

  expect_true(is.list(fit_cls$oof_predictions))
  expect_setequal(names(fit_cls$oof_predictions), names(fit_cls$models))
  oof_xgb <- fit_cls$oof_predictions[["xgboost (xgboost)"]]
  expect_s3_class(oof_xgb, "tbl_df")
  expect_true(all(c(".fold", ".row_id", "truth", "estimate") %in% names(oof_xgb)))
  expect_equal(nrow(oof_xgb), nrow(fit_cls$raw_train_data))
  expect_setequal(oof_xgb$.row_id, seq_len(nrow(fit_cls$raw_train_data)))

  fit_reg <- fastml(
    data = mtcars,
    label = "mpg",
    algorithms = "linear_reg",
    resampling_method = "cv",
    folds = 4,
    seed = 42
  )
  oof_lm <- fit_reg$oof_predictions[["linear_reg (lm)"]]
  expect_s3_class(oof_lm, "tbl_df")
  expect_equal(nrow(oof_lm), nrow(fit_reg$raw_train_data))
  expect_true(all(c(".fold", ".row_id", "truth", "estimate") %in% names(oof_lm)))

  fit_none <- fastml(
    data = mtcars,
    label = "mpg",
    algorithms = "linear_reg",
    resampling_method = "none",
    seed = 42
  )
  expect_null(fit_none$oof_predictions)
})

test_that("nested_cv also captures outer out-of-fold predictions", {
  skip_on_cran()
  fit_nested <- fastml(
    data = mtcars,
    label = "mpg",
    algorithms = "linear_reg",
    resampling_method = "nested_cv",
    outer_folds = 3,
    folds = 2,
    seed = 101
  )
  expect_true(is.list(fit_nested$oof_predictions))
  oof_nested <- fit_nested$oof_predictions[["linear_reg (lm)"]]
  expect_s3_class(oof_nested, "tbl_df")
  expect_equal(nrow(oof_nested), nrow(fit_nested$raw_train_data))
  expect_setequal(oof_nested$.row_id, seq_len(nrow(fit_nested$raw_train_data)))
})

test_that("class_threshold tuning uses out-of-fold predictions and predict() honors it", {
  set.seed(2026)
  n <- 160
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  prob <- stats::plogis(-1.1 + 1.8 * x1 - 0.9 * x2)
  y <- factor(ifelse(stats::rbinom(n, 1, prob) == 1, "event", "nonevent"),
              levels = c("event", "nonevent"))
  df <- data.frame(x1 = x1, x2 = x2, y = y)

  fit_oof <- suppressWarnings(fastml(
    data = df,
    label = "y",
    algorithms = "xgboost",
    resampling_method = "cv",
    folds = 4,
    class_threshold = "youden",
    seed = 12
  ))

  thr_info <- fit_oof$class_thresholds[["xgboost (xgboost)"]]
  expect_true(is.list(thr_info))
  expect_identical(thr_info$source, "oof")
  expect_identical(thr_info$metric, "youden")
  expect_true(is.finite(thr_info$value) && thr_info$value >= 0 && thr_info$value <= 1)

  # Verify the stored threshold exactly matches computing Youden on OOF predictions
  oof_df <- fit_oof$oof_predictions[["xgboost (xgboost)"]]
  expected_thr <- fastml:::fastml_compute_optimal_threshold(
    truth_vec = oof_df$truth,
    prob_vec = oof_df$.pred_event,
    positive_class = "event",
    method = "youden"
  )
  expect_equal(thr_info$value, expected_thr, tolerance = 1e-12)

  # predict(..., type = "class") must match thresholding predicted probabilities at thr_info$value
  p_prob <- predict(fit_oof, newdata = fit_oof$raw_test_data, type = "prob")
  p_cls <- predict(fit_oof, newdata = fit_oof$raw_test_data, type = "class")
  manual_cls <- factor(
    ifelse(p_prob$.pred_event >= thr_info$value, "event", "nonevent"),
    levels = levels(df$y)
  )
  expect_identical(p_cls, manual_cls)
  expect_identical(p_cls, fit_oof$predictions$xgboost$estimate)

  # Verify leave-one-fold-out thresholding updated fold-level CV estimates cleanly
  folds_tbl <- collect_metrics(fit_oof, source = "folds", metrics = "f_meas")
  expect_equal(nrow(folds_tbl), 4L)
  expect_true(all(is.finite(folds_tbl$.estimate)))

  # Fixed non-0.5 threshold must also be honored in predict()
  fit_fixed <- fastml(
    data = df,
    label = "y",
    algorithms = "logistic_reg",
    resampling_method = "cv",
    folds = 3,
    class_threshold = 0.75,
    seed = 12
  )
  p_prob_f <- predict(fit_fixed, newdata = fit_fixed$raw_test_data, type = "prob")
  p_cls_f <- predict(fit_fixed, newdata = fit_fixed$raw_test_data, type = "class")
  manual_f <- factor(
    ifelse(p_prob_f$.pred_event >= 0.75, "event", "nonevent"),
    levels = levels(df$y)
  )
  expect_identical(p_cls_f, manual_f)

  # When resampling is disabled, tuned threshold warns and records in_sample source
  expect_warning(
    fit_none <- fastml(
      data = df,
      label = "y",
      algorithms = "logistic_reg",
      resampling_method = "none",
      class_threshold = "youden",
      seed = 12
    ),
    "Out-of-fold predictions are unavailable"
  )
  expect_identical(fit_none$class_thresholds[["logistic_reg (glm)"]]$source, "in_sample")
})

test_that("Platt and isotonic OOF calibration work end-to-end and respect calibrated toggle", {
  set.seed(99)
  n <- 180
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  p_true <- stats::plogis(1.4 * x1 - 1.0 * x2)
  y <- factor(ifelse(stats::rbinom(n, 1, p_true) == 1, "yes", "no"),
              levels = c("no", "yes"))
  df <- data.frame(x1 = x1, x2 = x2, y = y)

  for (cal_method in c("platt", "isotonic")) {
    fit_cal <- suppressWarnings(fastml(
      data = df,
      label = "y",
      algorithms = c("logistic_reg", "xgboost"),
      resampling_method = "cv",
      folds = 4,
      event_class = "second",
      calibrate_probs = cal_method,
      class_threshold = "auto",
      seed = 77
    ))

    expect_identical(fit_cal$calibrate_probs, cal_method)
    expect_true(is.list(fit_cal$calibrators))
    expect_setequal(names(fit_cal$calibrators), names(fit_cal$models))

    best_nm <- names(fit_cal$best_model)[1]
    cal_obj <- fit_cal$calibrators[[best_nm]]
    expect_s3_class(cal_obj, "fastml_calibrator")
    expect_identical(cal_obj$method, cal_method)
    expect_identical(cal_obj$positive_class, "yes")
    expect_equal(cal_obj$n_oof, nrow(fit_cal$raw_train_data))

    # Calibrated probs are in [0, 1] and sum to 1
    p_cal <- predict(fit_cal, newdata = fit_cal$raw_test_data, type = "prob", calibrated = TRUE)
    p_raw <- predict(fit_cal, newdata = fit_cal$raw_test_data, type = "prob", calibrated = FALSE)
    expect_true(all(p_cal$.pred_yes >= 0 & p_cal$.pred_yes <= 1))
    expect_equal(p_cal$.pred_yes + p_cal$.pred_no, rep(1, nrow(p_cal)), tolerance = 1e-12)
    expect_false(isTRUE(all.equal(p_cal$.pred_yes, p_raw$.pred_yes)))

    # Holdout predictions match calibrated predict()
    best_algo <- sub(" \\([^()]+\\)$", "", best_nm)
    ho_preds <- fit_cal$predictions[[best_algo]]
    expect_equal(ho_preds$.pred_yes, p_cal$.pred_yes, tolerance = 1e-12)
    p_cls <- predict(fit_cal, newdata = fit_cal$raw_test_data, type = "class", calibrated = TRUE)
    expect_identical(p_cls, ho_preds$estimate)

    # calibrated = FALSE must apply raw_value (uncalibrated threshold), not calibrated cutoff
    thr_entry <- fit_cal$class_thresholds[[best_nm]]
    expect_true(is.finite(thr_entry$raw_value))
    p_cls_raw <- predict(fit_cal, newdata = fit_cal$raw_test_data, type = "class", calibrated = FALSE)
    manual_raw <- factor(
      ifelse(p_raw$.pred_yes >= thr_entry$raw_value, "yes", "no"),
      levels = levels(df$y)
    )
    expect_identical(p_cls_raw, manual_raw)
  }
})

test_that("isotonic calibrator handles pre-sorted inputs without NULL iso$ord corruption", {
  p_sorted <- seq(0.05, 0.95, length.out = 40)
  y_bin <- ifelse(p_sorted > 0.5, "pos", "neg")
  oof_sorted <- tibble::tibble(
    truth = factor(y_bin, levels = c("pos", "neg")),
    .pred_pos = p_sorted,
    .pred_neg = 1 - p_sorted
  )
  cal_iso <- fastml:::fastml_fit_calibrator(
    oof_sorted, method = "isotonic", event_class = "first", truth_levels = c("pos", "neg")
  )
  expect_s3_class(cal_iso, "fastml_calibrator")
  expect_true(length(cal_iso$x) >= 2L)
  expect_true(all(diff(cal_iso$y) >= -1e-12))

  preds <- fastml:::fastml_apply_calibrator(cal_iso, oof_sorted)
  expect_true(all(is.finite(preds$.pred_pos)))
  expect_true(all(preds$.pred_pos >= 0 & preds$.pred_pos <= 1))
  expect_gt(mean(preds$.pred_pos[p_sorted > 0.6]), mean(preds$.pred_pos[p_sorted < 0.4]))
})

test_that("Platt calibrator handles complete separation, constant probs, and negative slope safely", {
  # Complete separation: target smoothing avoids glm separation warning and yields finite params
  oof_sep <- tibble::tibble(
    truth = factor(rep(c("neg", "pos"), each = 25), levels = c("neg", "pos")),
    .pred_pos = c(seq(0.02, 0.25, length.out = 25), seq(0.75, 0.98, length.out = 25)),
    .pred_neg = 1 - c(seq(0.02, 0.25, length.out = 25), seq(0.75, 0.98, length.out = 25))
  )
  expect_no_warning(
    cal_sep <- fastml:::fastml_fit_calibrator(
      oof_sep, method = "platt", event_class = "second", truth_levels = c("neg", "pos")
    )
  )
  expect_s3_class(cal_sep, "fastml_calibrator")
  expect_true(is.finite(cal_sep$intercept) && is.finite(cal_sep$slope) && cal_sep$slope > 0)

  # Constant predicted probability: falls back to base rate with slope = 0
  oof_const <- tibble::tibble(
    truth = factor(c(rep("pos", 15), rep("neg", 25)), levels = c("pos", "neg")),
    .pred_pos = rep(0.5, 40),
    .pred_neg = rep(0.5, 40)
  )
  cal_const <- fastml:::fastml_fit_calibrator(
    oof_const, method = "platt", event_class = "first", truth_levels = c("pos", "neg")
  )
  expect_s3_class(cal_const, "fastml_calibrator")
  expect_equal(cal_const$slope, 0)
  pred_const <- fastml:::fastml_apply_calibrator(cal_const, oof_const)
  expect_equal(unique(round(pred_const$.pred_pos, 2)), round(15 / 40, 2), tolerance = 0.05)

  # Inverted probabilities (negative Platt slope): warns and skips calibration (returns NULL)
  oof_inv <- tibble::tibble(
    truth = factor(rep(c("pos", "neg"), each = 25), levels = c("pos", "neg")),
    .pred_pos = c(seq(0.05, 0.25, length.out = 25), seq(0.75, 0.95, length.out = 25)),
    .pred_neg = 1 - c(seq(0.05, 0.25, length.out = 25), seq(0.75, 0.95, length.out = 25))
  )
  expect_warning(
    cal_inv <- fastml:::fastml_fit_calibrator(
      oof_inv, method = "platt", event_class = "first", truth_levels = c("pos", "neg")
    ),
    "non-positive slope"
  )
  expect_null(cal_inv)
})

test_that("event_class = 'second' produces non-inverted ROC AUC and valid probability metrics under tuning and nested_cv", {
  skip_on_cran()
  set.seed(321)
  n <- 160
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  y <- factor(ifelse(stats::rbinom(n, 1, stats::plogis(2.0 * x1 - 1.2 * x2)) == 1, "case", "control"),
              levels = c("control", "case"))
  df <- data.frame(x1 = x1, x2 = x2, y = y)

  fit_nested <- suppressWarnings(fastml(
    data = df,
    label = "y",
    algorithms = "xgboost",
    resampling_method = "nested_cv",
    outer_folds = 3,
    folds = 2,
    tune_params = list(xgboost = list(xgboost = list(trees = c(10, 25)))),
    event_class = "second",
    metric = "roc_auc",
    calibrate_probs = "platt",
    class_threshold = "youden",
    seed = 11
  ))

  cv_m <- collect_metrics(fit_nested, source = "cv")
  ho_m <- collect_metrics(fit_nested, source = "holdout")
  cv_auc <- cv_m$.estimate[cv_m$.metric == "roc_auc"]
  ho_auc <- ho_m$.estimate[ho_m$.metric == "roc_auc"]
  expect_gt(cv_auc, 0.70)
  expect_gt(ho_auc, 0.70)
  expect_true(all(is.finite(cv_m$.estimate[cv_m$.metric %in% c("logloss", "brier_score", "ece")])))
})

test_that("non-nested tuning combined with calibration/threshold emits optimism warning", {
  set.seed(55)
  n <- 120
  x1 <- rnorm(n)
  y <- factor(ifelse(stats::rbinom(n, 1, stats::plogis(1.5 * x1)) == 1, "a", "b"))
  df <- data.frame(x1 = x1, x2 = rnorm(n), y = y)

  expect_warning(
    suppressMessages(fastml(
      data = df,
      label = "y",
      algorithms = "xgboost",
      resampling_method = "cv",
      folds = 3,
      tune_params = list(xgboost = list(xgboost = list(trees = c(5, 10)))),
      calibrate_probs = "platt",
      seed = 7
    )),
    "nested_cv"
  )
})

test_that("Platt and isotonic calibrators reduce Brier score on systematically miscalibrated probabilities", {
  set.seed(1234)
  n <- 400
  logit_true <- rnorm(n, 0, 1.5)
  p_true <- stats::plogis(logit_true)
  y_bin <- stats::rbinom(n, 1, p_true)
  # Create deliberately overconfident / shifted raw probabilities
  p_raw <- stats::plogis(2.5 * logit_true + 1.2)
  truth_fac <- factor(ifelse(y_bin == 1, "pos", "neg"), levels = c("pos", "neg"))

  oof_df <- tibble::tibble(
    truth = truth_fac[1:250],
    .pred_pos = p_raw[1:250],
    .pred_neg = 1 - p_raw[1:250]
  )
  test_df <- tibble::tibble(
    truth = truth_fac[251:400],
    .pred_pos = p_raw[251:400],
    .pred_neg = 1 - p_raw[251:400]
  )
  y_test <- y_bin[251:400]
  raw_brier <- mean((test_df$.pred_pos - y_test)^2)

  cal_platt <- fastml:::fastml_fit_calibrator(oof_df, method = "platt", event_class = "first", truth_levels = c("pos", "neg"))
  cal_iso <- fastml:::fastml_fit_calibrator(oof_df, method = "isotonic", event_class = "first", truth_levels = c("pos", "neg"))

  platt_brier <- mean((fastml:::fastml_apply_calibrator(cal_platt, test_df)$.pred_pos - y_test)^2)
  iso_brier <- mean((fastml:::fastml_apply_calibrator(cal_iso, test_df)$.pred_pos - y_test)^2)

  expect_lt(platt_brier, raw_brier)
  expect_lt(iso_brier, raw_brier)
})

test_that("calibrate_probs and class_threshold validate inputs cleanly", {
  data(iris)
  bin <- iris[iris$Species != "setosa", ]
  bin$Species <- droplevels(bin$Species)

  expect_error(
    fastml(bin, label = "Species", algorithms = "logistic_reg", calibrate_probs = "bogus"),
    "Invalid 'calibrate_probs'"
  )
  expect_error(
    fastml(bin, label = "Species", algorithms = "logistic_reg",
           resampling_method = "none", calibrate_probs = "platt"),
    "requires resampling"
  )
  expect_error(
    fastml(iris, label = "Species", algorithms = "xgboost",
           resampling_method = "cv", folds = 3, calibrate_probs = "platt"),
    "binary classification"
  )
  expect_error(
    fastml(mtcars, label = "mpg", algorithms = "linear_reg",
           resampling_method = "cv", folds = 3, calibrate_probs = "isotonic"),
    "binary classification"
  )
  expect_warning(
    spec_oob <- fastml:::fastml_resolve_class_threshold_spec(1.5, "accuracy"),
    "outside \\[0, 1\\]"
  )
  expect_identical(spec_oob$mode, "fixed")
  expect_equal(spec_oob$value, 1)
})
