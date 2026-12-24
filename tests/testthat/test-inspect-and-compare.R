test_that("print.fastml displays concise summary and returns invisibly", {
  data(iris)
  bin <- iris[iris$Species != "setosa", ]
  bin$Species <- droplevels(bin$Species)

  fit_cls <- suppressWarnings(fastml(
    data = bin,
    label = "Species",
    algorithms = c("logistic_reg", "xgboost"),
    resampling_method = "cv",
    folds = 3,
    calibrate_probs = "platt",
    class_threshold = "auto",
    seed = 42
  ))
  out <- capture.output(ret <- print(fit_cls))
  expect_identical(ret, fit_cls)
  txt <- paste(out, collapse = "\n")
  expect_match(txt, "fastml object")
  expect_match(txt, "classification \\(binary")
  expect_match(txt, "Calibration: platt")
  expect_match(txt, "pre-calibration")
  expect_match(txt, "Threshold:")
  expect_match(txt, "Best model")
  expect_lt(length(out), 25L)

  fit_reg <- fastml(
    data = mtcars,
    label = "mpg",
    algorithms = "linear_reg",
    resampling_method = "none",
    seed = 42
  )
  out_reg <- capture.output(print(fit_reg))
  expect_match(paste(out_reg, collapse = "\n"), "regression")
})

test_that("collect_metrics and collect_predictions return tidy tibbles across sources", {
  fit <- suppressWarnings(fastml(
    data = mtcars,
    label = "mpg",
    algorithms = c("linear_reg", "xgboost"),
    resampling_method = "cv",
    folds = 4,
    seed = 42
  ))

  # Holdout metrics
  ho_m <- collect_metrics(fit, source = "holdout")
  expect_s3_class(ho_m, "tbl_df")
  expect_true(all(c("model", "algorithm", "engine", ".metric", ".estimate", "is_best") %in% names(ho_m)))
  expect_equal(length(unique(ho_m$model)), 2L)
  expect_equal(sum(unique(ho_m[, c("model", "is_best")])$is_best), 1L)

  # Filtered by models and metrics
  best_rmse <- collect_metrics(fit, source = "holdout", models = "best", metrics = "rmse")
  expect_equal(nrow(best_rmse), 1L)
  expect_true(best_rmse$is_best)

  lm_only <- collect_metrics(fit, source = "cv", models = "linear_reg", metrics = c("rmse", "mae"))
  expect_equal(nrow(lm_only), 2L)
  expect_true(all(lm_only$algorithm == "linear_reg"))
  expect_true(all(c("std_dev", "std_err", "n") %in% names(lm_only)))

  # Fold-level metrics
  fold_m <- collect_metrics(fit, source = "folds", metrics = "rmse")
  expect_equal(nrow(fold_m), 2L * 4L)
  expect_setequal(unique(fold_m$fold), c("1", "2", "3", "4"))

  # Predictions: holdout & oof
  ho_p <- collect_predictions(fit, source = "holdout")
  expect_s3_class(ho_p, "tbl_df")
  expect_equal(nrow(ho_p), 2L * nrow(fit$raw_test_data))

  oof_p <- collect_predictions(fit, source = "oof", models = "best")
  expect_s3_class(oof_p, "tbl_df")
  expect_equal(nrow(oof_p), nrow(fit$raw_train_data))
  expect_true(all(c("model", "algorithm", "engine", ".fold", ".row_id", "truth", "estimate") %in% names(oof_p)))

  # Error on unknown model
  expect_error(collect_metrics(fit, models = "not_a_model"), "not found")

  # Error when resampling was disabled
  fit_none <- fastml(mtcars, label = "mpg", algorithms = "linear_reg", resampling_method = "none", seed = 1)
  expect_error(collect_metrics(fit_none, source = "cv"), "No cross-validation metrics")
  expect_error(collect_metrics(fit_none, source = "folds"), "No fold-level resampling metrics")
  expect_error(collect_predictions(fit_none, source = "oof"), "No out-of-fold predictions")
})

test_that("compare_models matches exact Nadeau-Bengio corrected resampled t-test math", {
  fit <- suppressWarnings(fastml(
    data = mtcars,
    label = "mpg",
    algorithms = c("linear_reg", "xgboost"),
    resampling_method = "cv",
    folds = 8,
    seed = 42
  ))

  cmp <- compare_models(fit, metric = "rmse", reference = "best", method = "nadeau_bengio", p_adjust = "holm")
  expect_s3_class(cmp, "fastml_comparison")
  expect_s3_class(cmp, "tbl_df")
  expect_equal(nrow(cmp), 1L)
  expect_true("estimate" %in% names(cmp))
  expect_equal(cmp$estimate, cmp$mean_diff, tolerance = 1e-12)

  # Manually verify Nadeau-Bengio formula on the pair
  folds_tbl <- collect_metrics(fit, source = "folds", metrics = "rmse")
  m_a <- cmp$model_a[1]
  m_b <- cmp$model_b[1]
  fa <- folds_tbl[folds_tbl$model == m_a, ]
  fb <- folds_tbl[folds_tbl$model == m_b, ]
  mm <- merge(fa[, c("fold", ".estimate")], fb[, c("fold", ".estimate")], by = "fold")
  d <- mm$.estimate.x - mm$.estimate.y
  J <- length(d)

  splits <- fit$resampling_plan$splits$splits
  rho_expected <- mean(vapply(splits, function(sp) nrow(rsample::assessment(sp)) / nrow(rsample::analysis(sp)), numeric(1)))
  se_expected <- sqrt((1 / J + rho_expected) * stats::var(d))
  t_expected <- mean(d) / se_expected
  p_expected <- 2 * stats::pt(-abs(t_expected), df = J - 1)
  ci_half <- stats::qt(0.975, df = J - 1) * se_expected

  expect_equal(attr(cmp, "rho"), rho_expected, tolerance = 1e-12)
  expect_equal(cmp$mean_diff[1], mean(d), tolerance = 1e-12)
  expect_equal(cmp$se_diff[1], se_expected, tolerance = 1e-12)
  expect_equal(cmp$statistic[1], t_expected, tolerance = 1e-12)
  expect_equal(cmp$df[1], J - 1, tolerance = 1e-12)
  expect_equal(cmp$p_value[1], p_expected, tolerance = 1e-12)
  expect_equal(cmp$conf_low[1], mean(d) - ci_half, tolerance = 1e-12)
  expect_equal(cmp$conf_high[1], mean(d) + ci_half, tolerance = 1e-12)

  # Direction check: rmse is lower-is-better, so negative estimate favors model_a
  expected_favor <- ifelse(cmp$estimate < 0, cmp$model_a, cmp$model_b)
  expect_identical(cmp$favors, expected_favor)

  # Specific named reference
  cmp_lm <- compare_models(fit, reference = "linear_reg")
  expect_true(all(cmp_lm$model_a == "linear_reg (lm)"))

  # Paired Wilcoxon: uses Hodges-Lehmann estimate, se_diff = NA, valid CI at J = 6
  cmp_w <- compare_models(fit, method = "wilcoxon")
  expect_s3_class(cmp_w, "fastml_comparison")
  expect_true(all(is.finite(cmp_w$p_value)))
  expect_true(all(is.na(cmp_w$se_diff)))
  expect_true(all(is.finite(cmp_w$estimate)))
  expect_true(all(is.finite(cmp_w$conf_low) & is.finite(cmp_w$conf_high)))
  expect_true(cmp_w$estimate[1] >= cmp_w$conf_low[1] - 1e-12 && cmp_w$estimate[1] <= cmp_w$conf_high[1] + 1e-12)

  # Print (including conf_level = 0.995 formatting and subsetted data frame fallback)
  out_cmp <- capture.output(ret_cmp <- print(cmp))
  expect_identical(ret_cmp, cmp)
  expect_match(paste(out_cmp, collapse = "\n"), "Nadeau-Bengio")

  cmp_995 <- compare_models(fit, conf_level = 0.995)
  out_995 <- paste(capture.output(print(cmp_995)), collapse = "\n")
  expect_match(out_995, "99\\.5% CI")
  expect_false(grepl("100% CI", out_995))

  # Dropping display columns via subsetting must not crash print.fastml_comparison
  expect_no_error(capture.output(print(cmp[, c("model_a", "p_adj")])))

  # Plot works cleanly for both NB and Wilcoxon
  p <- plot(cmp)
  p_w <- plot(cmp_w)
  expect_s3_class(p, "ggplot")
  expect_s3_class(p_w, "ggplot")
  tf <- tempfile(fileext = ".pdf")
  grDevices::pdf(tf)
  on.exit({ grDevices::dev.off(); unlink(tf) }, add = TRUE)
  expect_no_warning(print(p))
  expect_no_warning(print(p_w))
})

test_that("compare_models handles small-J Wilcoxon CI, boot/rolling warnings, and repeated nested_cv", {
  fit_small <- suppressWarnings(fastml(
    data = mtcars,
    label = "mpg",
    algorithms = c("linear_reg", "xgboost"),
    resampling_method = "cv",
    folds = 4,
    seed = 7
  ))
  # At J = 4, Wilcoxon cannot achieve 95% CI coverage: warns and returns NA CI
  expect_warning(
    cmp_w4 <- compare_models(fit_small, method = "wilcoxon", conf_level = 0.95),
    "coverage"
  )
  expect_true(is.na(cmp_w4$conf_low[1]) && is.na(cmp_w4$conf_high[1]))
  expect_true(is.finite(cmp_w4$p_value[1]) && is.finite(cmp_w4$estimate[1]))

  # Bootstrap resampling: distinct analysis counts and approximate warning
  fit_boot <- suppressWarnings(fastml(
    data = mtcars,
    label = "mpg",
    algorithms = c("linear_reg", "xgboost"),
    resampling_method = "boot",
    folds = 6,
    seed = 7
  ))
  expect_warning(
    cmp_boot <- compare_models(fit_boot, method = "nadeau_bengio"),
    "bootstrap"
  )
  # Distinct analysis indices (~0.632*n) give r = n_oob / n_unique_in > n_oob / n
  splits_b <- fit_boot$resampling_plan$splits$splits
  expected_r_boot <- mean(vapply(splits_b, function(sp) {
    nrow(rsample::assessment(sp)) / length(unique(as.integer(sp, data = "analysis")))
  }, numeric(1)))
  expect_equal(attr(cmp_boot, "rho"), expected_r_boot, tolerance = 1e-12)

  # Repeated outer nested_cv uses unique Repeat_Fold labels (no Cartesian product in compare_models)
  skip_on_cran()
  tr_rn <- mtcars[1:24, ]
  te_rn <- mtcars[25:32, ]
  set.seed(13)
  rep_nested_rs <- suppressMessages(rsample::nested_cv(
    tr_rn,
    outside = rsample::vfold_cv(v = 3, repeats = 2),
    inside = rsample::vfold_cv(v = 2)
  ))
  fit_rep_nested <- suppressWarnings(fastml(
    train_data = tr_rn,
    test_data = te_rn,
    label = "mpg",
    algorithms = c("linear_reg", "xgboost"),
    resamples = rep_nested_rs,
    seed = 13
  ))
  folds_rn <- collect_metrics(fit_rep_nested, source = "folds", metrics = "rmse")
  expect_equal(length(unique(folds_rn$fold)), 6L)
  cmp_rn <- compare_models(fit_rep_nested, metric = "rmse")
  expect_equal(cmp_rn$n_folds[1], 6L)
})

test_that("compare_models handles edge cases and errors cleanly", {
  fit_one <- fastml(mtcars, label = "mpg", algorithms = "linear_reg", resampling_method = "cv", folds = 3, seed = 1)
  expect_error(compare_models(fit_one), "at least two models")

  fit_none <- suppressWarnings(fastml(mtcars, label = "mpg", algorithms = c("linear_reg", "xgboost"),
                                      resampling_method = "none", seed = 1))
  expect_error(compare_models(fit_none), "No fold-level resampling metrics")

  fit_two <- suppressWarnings(fastml(mtcars, label = "mpg", algorithms = c("linear_reg", "xgboost"),
                                     resampling_method = "cv", folds = 3, seed = 1))
  expect_error(compare_models(fit_two, conf_level = 1.5), "conf_level")
  expect_error(compare_models(fit_two, metric = "nonexistent"), "not found")
})
