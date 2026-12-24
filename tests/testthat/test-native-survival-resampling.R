skip_if_not_installed("survival")

canonical_lung <- function() {
  utils::data("cancer", package = "survival", envir = environment())
  d <- get("lung", envir = environment())
  d <- d[stats::complete.cases(d), ]
  d$status <- ifelse(d$status == 2, 1, 0)
  d
}

make_strong_surv_data <- function(n = 240, seed = 2026) {
  set.seed(seed)
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  grp <- factor(sample(c("A", "B"), n, replace = TRUE))
  # Higher x1 -> much higher hazard (shorter survival)
  rate <- exp(1.2 * x1 - 0.8 * x2 + ifelse(grp == "B", 0.5, 0))
  t_event <- stats::rexp(n, rate = rate)
  t_cens <- stats::rexp(n, rate = 0.25)
  time <- pmax(pmin(t_event, t_cens), 1e-3)
  status <- as.integer(t_event <= t_cens)
  data.frame(time = time, status = status, x1 = x1, x2 = x2, grp = grp)
}

test_that("Imports-only native survival guarded CV, deployment predict(), and leakage check run on CRAN", {
  d <- make_strong_surv_data(n = 140, seed = 42)
  fit <- suppressWarnings(fastml(
    data = d,
    label = c("time", "status"),
    task = "survival",
    algorithms = c("xgboost_aft", "stratified_cox"),
    strata_cols = "grp",
    resampling_method = "cv",
    folds = 2,
    bootstrap_ci = FALSE,
    seed = 42
  ))

  expect_s3_class(fit, "fastml")
  expect_identical(fit$selection$source, "resampling")
  expect_equal(length(fit$models), 2L)
  expect_true(all(names(fit$best_model_name) %in% c("xgboost_aft", "stratified_cox")))
  expect_true(all(unname(fit$best_model_name) %in% c("aft", "survival")))

  # Deployment prediction WITHOUT time or status columns must succeed for both models
  deploy_x <- fit$raw_test_data[1:5, c("x1", "x2", "grp"), drop = FALSE]
  s_xgb <- predict(fit, newdata = deploy_x, model_name = "xgboost_aft", type = "survival", eval_time = c(0.5, 1.5))
  s_scox <- predict(fit, newdata = deploy_x, model_name = "stratified_cox", type = "survival", eval_time = c(0.5, 1.5))
  expect_equal(dim(s_xgb), c(5L, 2L))
  expect_equal(dim(s_scox), c(5L, 2L))
  expect_true(all(is.finite(s_xgb) & s_xgb >= 0 & s_xgb <= 1))
  expect_true(all(is.finite(s_scox) & s_scox >= 0 & s_scox <= 1))
  # Subject-specific (non-collapsed) survival curves for stratified_cox
  expect_gt(stats::sd(s_scox[, 1]), 0)

  # summary() on xgboost_aft must not crash under xgboost >= 3.0
  expect_no_error(capture.output(summary(fit, algorithm = "xgboost_aft")))
  expect_no_error(capture.output(summary(fit, algorithm = "stratified_cox")))

  # Guarded leakage check rejects full-training custom split
  train_d <- d[1:100, ]
  test_d <- d[101:140, ]
  leaky_rs <- rsample::vfold_cv(train_d, v = 2)
  leaky_rs$splits[[1]]$in_id <- seq_len(nrow(train_d))
  expect_error(
    fastml(
      train_data = train_d,
      test_data = test_d,
      label = c("time", "status"),
      task = "survival",
      algorithms = "xgboost_aft",
      resamples = leaky_rs,
      bootstrap_ci = FALSE,
      seed = 42
    ),
    "Detected preprocessing on the full training set"
  )
})

test_that("xgboost_aft predicts log-time LP (outputmargin = TRUE), realistic IBS/surv_time, and all AFT distributions", {
  d <- make_strong_surv_data(n = 220, seed = 101)

  for (dist_nm in c("logistic", "normal", "extreme")) {
    fit_aft <- suppressWarnings(fastml(
      data = d[, c("time", "status", "x1", "x2")],
      label = c("time", "status"),
      task = "survival",
      algorithms = "xgboost_aft",
      engine_params = list(xgboost_aft = list(aft = list(
        aft_loss_distribution = dist_nm,
        aft_loss_distribution_scale = 1,
        trees = 25
      ))),
      resampling_method = "none",
      bootstrap_ci = FALSE,
      seed = 101
    ))

    # Canonical best_model_name must be c(xgboost_aft = "aft"), not c(xgboost = "AFT")
    expect_identical(names(fit_aft$best_model_name), "xgboost_aft")
    expect_identical(unname(fit_aft$best_model_name), "aft")

    ho <- collect_metrics(fit_aft, source = "holdout")
    c_val <- ho$.estimate[ho$.metric == "c_index"]
    ibs_val <- ho$.estimate[ho$.metric == "ibs"]
    expect_gt(c_val, 0.65)
    expect_true(is.finite(ibs_val) && ibs_val < 0.35)

    # Median survival time must be finite on the observed time scale (not exp(exp(mu)) = Inf)
    preds <- fit_aft$predictions$xgboost_aft
    expect_true(all(is.finite(preds$surv_time)))
    expect_lt(stats::median(preds$surv_time), max(d$time) * 20)
  }
})

test_that("native cox_ph, stratified_cox unseen strata, and custom survival resamples behave cleanly", {
  d <- make_strong_surv_data(n = 180, seed = 202)

  # Native cox_ph (resampling_method = "none") produces subject-specific non-flat survival curves
  fit_cox <- suppressWarnings(fastml(
    data = d[, c("time", "status", "x1", "x2")],
    label = c("time", "status"),
    task = "survival",
    algorithms = "cox_ph",
    resampling_method = "none",
    bootstrap_ci = FALSE,
    seed = 202
  ))
  s_cox <- predict(
    fit_cox,
    newdata = fit_cox$raw_test_data[1:10, c("x1", "x2")],
    type = "survival",
    eval_time = c(0.5, 1.5, 3.0)
  )
  expect_equal(dim(s_cox), c(10L, 3L))
  expect_true(all(is.finite(s_cox) & s_cox >= 0 & s_cox <= 1))
  expect_gt(stats::sd(s_cox[, 2]), 0.05)

  # stratified_cox: strong c_index (> 0.65) and graceful NA handling for unseen stratum level
  fit_scox <- suppressWarnings(fastml(
    data = d,
    label = c("time", "status"),
    task = "survival",
    algorithms = "stratified_cox",
    strata_cols = "grp",
    resampling_method = "none",
    bootstrap_ci = FALSE,
    seed = 202
  ))
  ho_scox <- collect_metrics(fit_scox, source = "holdout")
  expect_gt(ho_scox$.estimate[ho_scox$.metric == "c_index"], 0.65)

  nd_unseen <- fit_scox$raw_test_data[1:4, c("x1", "x2", "grp")]
  nd_unseen$grp <- factor(c("A", "UNSEEN_STRATUM", "B", "A"), levels = c("A", "B", "UNSEEN_STRATUM"))
  s_unseen <- predict(fit_scox, newdata = nd_unseen, type = "survival", eval_time = c(0.5, 1.5))
  expect_equal(dim(s_unseen), c(4L, 2L))
  expect_true(all(is.finite(s_unseen[c(1, 3, 4), ])))
  expect_true(all(is.na(s_unseen[2, ])))

  # Valid custom survival rsample object works without missing surv_obj error
  train_d <- d[1:130, ]
  test_d <- d[131:180, ]
  custom_rs <- rsample::vfold_cv(train_d, v = 2)
  fit_custom <- suppressWarnings(fastml(
    train_data = train_d,
    test_data = test_d,
    label = c("time", "status"),
    task = "survival",
    algorithms = "xgboost_aft",
    resamples = custom_rs,
    bootstrap_ci = FALSE,
    seed = 202
  ))
  expect_identical(fit_custom$selection$source, "resampling")
  expect_equal(nrow(fit_custom$oof_predictions[[1L]]), nrow(train_d))
})

test_that("survival::concordance uses reverse = TRUE and does not mirror intentionally inverted risks", {
  d <- make_strong_surv_data(n = 120, seed = 303)
  surv_obj <- survival::Surv(d$time, d$status)
  # Higher x1 = higher hazard = shorter survival. So +x1 is concordant (>0.5) and -x1 is inverted (<0.5).
  c_pos <- survival::concordance(surv_obj ~ d$x1, reverse = TRUE)$concordance
  c_neg <- survival::concordance(surv_obj ~ I(-d$x1), reverse = TRUE)$concordance
  expect_gt(c_pos, 0.65)
  expect_lt(c_neg, 0.35)
  expect_equal(c_pos + c_neg, 1, tolerance = 1e-12)
})

test_that("survreg risk predictions have higher = higher risk orientation", {
  d <- make_strong_surv_data(n = 180, seed = 404)
  fit_sr <- suppressWarnings(fastml(
    data = d[, c("time", "status", "x1", "x2")],
    label = c("time", "status"),
    task = "survival",
    algorithms = "survreg",
    resampling_method = "none",
    bootstrap_ci = FALSE,
    seed = 404
  ))
  nd <- fit_sr$raw_test_data[, c("x1", "x2")]
  r_pred <- predict(fit_sr, newdata = nd, type = "risk")
  s_pred <- predict(fit_sr, newdata = nd, type = "survival", eval_time = stats::median(d$time))
  expect_lt(stats::cor(r_pred, s_pred[, 1]), -0.8)
  expect_gt(stats::cor(r_pred, nd$x1), 0.5)

  if (requireNamespace("censored", quietly = TRUE)) {
    fit_sr_cv <- suppressWarnings(fastml(
      data = d[, c("time", "status", "x1", "x2")],
      label = c("time", "status"),
      task = "survival",
      algorithms = "survreg",
      resampling_method = "cv",
      folds = 2,
      bootstrap_ci = FALSE,
      seed = 404
    ))
    r_cv <- predict(fit_sr_cv, newdata = nd, type = "risk")
    s_cv <- predict(fit_sr_cv, newdata = nd, type = "survival", eval_time = stats::median(d$time))
    expect_lt(stats::cor(r_cv, s_cv[, 1]), -0.8)
  }
})

test_that("piecewise_exp and parametric_surv produce subject-specific curves and accurate risk on preprocessed factors", {
  skip_on_cran()
  skip_if_not_installed("flexsurv")
  d <- make_strong_surv_data(n = 220, seed = 505)

  fit_pe <- suppressWarnings(fastml(
    data = d,
    label = c("time", "status"),
    task = "survival",
    algorithms = "piecewise_exp",
    resampling_method = "none",
    bootstrap_ci = FALSE,
    seed = 505
  ))
  ho_pe <- collect_metrics(fit_pe, source = "holdout")
  expect_gt(ho_pe$.estimate[ho_pe$.metric == "c_index"], 0.65)
  s_pe <- predict(
    fit_pe,
    newdata = fit_pe$raw_test_data[1:10, c("x1", "x2", "grp")],
    type = "survival",
    eval_time = c(0.25, 0.75, 1.5)
  )
  expect_equal(dim(s_pe), c(10L, 3L))
  expect_true(all(is.finite(s_pe) & s_pe >= 0 & s_pe <= 1))
  expect_gt(stats::sd(s_pe[, 2]), 0.05)

  fit_ps <- suppressWarnings(fastml(
    data = d,
    label = c("time", "status"),
    task = "survival",
    algorithms = "parametric_surv",
    resampling_method = "none",
    bootstrap_ci = FALSE,
    seed = 505
  ))
  ho_ps <- collect_metrics(fit_ps, source = "holdout")
  expect_gt(ho_ps$.estimate[ho_ps$.metric == "c_index"], 0.65)
})

test_that("native survival engines support guarded fold-local resampling", {
  skip_on_cran()
  d <- canonical_lung()

  native_algos <- c("xgboost_aft", "stratified_cox")
  if (requireNamespace("flexsurv", quietly = TRUE)) {
    native_algos <- c(native_algos, "parametric_surv", "piecewise_exp")
  }
  if (requireNamespace("rstpm2", quietly = TRUE)) {
    native_algos <- c(native_algos, "royston_parmar")
  }

  for (algo in native_algos) {
    extra <- if (identical(algo, "stratified_cox")) list(strata_cols = "sex") else list()
    fit <- do.call(fastml, c(list(
      data = d,
      label = c("time", "status"),
      task = "survival",
      algorithms = algo,
      resampling_method = "cv",
      folds = 3,
      bootstrap_ci = FALSE,
      store_fold_models = TRUE,
      seed = 42
    ), extra))

    expect_s3_class(fit, "fastml")
    expect_identical(fit$selection$source, "resampling")
    expect_equal(length(fit$resampling_results), 1L, info = algo)
    res_entry <- fit$resampling_results[[1L]]
    expect_s3_class(res_entry$aggregated, "tbl_df")
    expect_s3_class(res_entry$folds, "tbl_df")
    expect_equal(length(unique(res_entry$folds$fold)), 3L, info = algo)

    c_idx <- res_entry$aggregated[res_entry$aggregated$.metric == "c_index", ".estimate", drop = TRUE]
    expect_true(is.finite(c_idx), info = algo)

    # Verify strict fold-local preprocessing: each fold's prepped recipe was trained
    # strictly on that fold's analysis subset, never on the full training set.
    full_n <- nrow(fit$raw_train_data)
    expect_equal(length(res_entry$fold_models), 3L, info = algo)
    for (k in seq_along(res_entry$fold_models)) {
      fm_k <- res_entry$fold_models[[k]]
      expect_s3_class(fm_k, "fastml_native_survival")
      baked_k <- recipes::bake(fm_k$recipe, new_data = NULL)
      expect_lt(nrow(baked_k), full_n)
      expect_equal(nrow(baked_k), nrow(res_entry$fold_train_data[[k]]))
    }

    # OOF predictions captured for every training row
    expect_equal(nrow(fit$oof_predictions[[1L]]), full_n, info = algo)
  }
})

test_that("mixed parsnip and native survival engines compare cleanly under guarded CV", {
  skip_on_cran()
  skip_if_not_installed("censored")
  skip_if_not_installed("flexsurv")
  d <- canonical_lung()

  fit <- fastml(
    data = d,
    label = c("time", "status"),
    task = "survival",
    algorithms = c("cox_ph", "xgboost_aft", "parametric_surv"),
    resampling_method = "cv",
    folds = 3,
    bootstrap_ci = FALSE,
    seed = 77
  )

  expect_equal(length(fit$models), 3L)
  expect_equal(length(fit$resampling_results), 3L)
  expect_setequal(names(fit$resampling_results), names(fit$models))
  expect_identical(fit$selection$source, "resampling")

  cv_tbl <- collect_metrics(fit, source = "cv", metrics = "c_index")
  expect_equal(nrow(cv_tbl), 3L)
  expect_true(all(is.finite(cv_tbl$.estimate)))

  cmp <- compare_models(fit, metric = "c_index")
  expect_s3_class(cmp, "fastml_comparison")
  expect_equal(nrow(cmp), 2L)
})

test_that("native survival supports grouped_cv, alias migration, and xgboost_aft tune_params precedence", {
  skip_on_cran()
  d <- canonical_lung()
  d$grp <- factor(paste0("G", rep(seq_len(6), length.out = nrow(d))))

  fit_grp <- suppressWarnings(fastml(
    data = d,
    label = c("time", "status"),
    task = "survival",
    algorithms = "xgboost_aft",
    group_cols = "grp",
    resampling_method = "grouped_cv",
    folds = 3,
    bootstrap_ci = FALSE,
    seed = 19
  ))
  expect_identical(fit_grp$selection$source, "resampling")
  expect_equal(length(unique(fit_grp$resampling_results[[1]]$folds$fold)), 3L)

  # tune_params must override engine_params AND honor store_fold_models = TRUE,
  # and alias "xgboost" must migrate engine_params/tune_params to "xgboost_aft".
  fit_tune <- suppressWarnings(fastml(
    data = d[, setdiff(names(d), "grp")],
    label = c("time", "status"),
    task = "survival",
    algorithms = "xgboost",
    resampling_method = "cv",
    folds = 3,
    engine_params = list(xgboost = list(aft = list(trees = 50))),
    tune_params = list(xgboost = list(aft = list(trees = c(10, 15), learn_rate = c(0.05, 0.1)))),
    store_fold_models = TRUE,
    bootstrap_ci = FALSE,
    seed = 19
  ))
  expect_true(!is.null(fit_tune$tuning_grid[["xgboost_aft"]][["aft"]]))
  expect_s3_class(fit_tune$tuning_grid[["xgboost_aft"]][["aft"]]$parameters, "data.frame")
  expect_true(all(c("trees", "learn_rate") %in% names(fit_tune$models[[1]]$tuned_params)))
  expect_true(fit_tune$models[[1]]$tuned_params$trees %in% c(10, 15))
  expect_equal(length(fit_tune$resampling_results[[1]]$fold_models), 3L)
  expect_output(summary(fit_tune, type = c("metrics", "grid")), "Tuning grid searched")
})

test_that("royston_parmar risk scores do not leak test times, clamp surv to [0,1], and leave rstpm2 detached", {
  skip_on_cran()
  skip_if_not_installed("rstpm2")
  d <- canonical_lung()

  if ("package:rstpm2" %in% search()) detach("package:rstpm2", character.only = TRUE)
  fit_rp <- fastml(
    data = d,
    label = c("time", "status"),
    task = "survival",
    algorithms = "royston_parmar",
    resampling_method = "cv",
    folds = 3,
    bootstrap_ci = FALSE,
    seed = 42
  )
  expect_false("package:rstpm2" %in% search())

  td1 <- fit_rp$raw_test_data
  td2 <- td1
  td2$time <- td2$time * 5 + 100

  r1 <- predict(fit_rp, newdata = td1, type = "risk")
  r2 <- predict(fit_rp, newdata = td2, type = "risk")
  expect_equal(r1, r2, tolerance = 1e-12)
  expect_true(all(is.finite(r1)))
  expect_gt(stats::sd(r1), 0)
  expect_false("package:rstpm2" %in% search())

  s1 <- predict(fit_rp, newdata = td1[1:5, ], type = "survival", eval_time = c(150, 300))
  expect_equal(dim(s1), c(5L, 2L))
  expect_true(all(is.finite(s1) & s1 >= 0 & s1 <= 1))
  expect_true(all(s1[, 2] <= s1[, 1] + 1e-12))
  expect_false("package:rstpm2" %in% search())

  # Additive hazards link ("AH") must also be clamped to [0, 1] and monotone non-increasing
  fit_ah <- suppressWarnings(fastml(
    data = d,
    label = c("time", "status"),
    task = "survival",
    algorithms = "royston_parmar",
    engine_params = list(royston_parmar = list(rstpm2 = list(link.type = "AH"))),
    resampling_method = "none",
    bootstrap_ci = FALSE,
    seed = 42
  ))
  s_ah <- predict(fit_ah, newdata = td1[1:5, setdiff(names(td1), c("time", "status"))],
                  type = "survival", eval_time = c(50, 150, 300))
  expect_true(all(is.finite(s_ah) & s_ah >= 0 & s_ah <= 1))
  expect_true(all(s_ah[, 2] <= s_ah[, 1] + 1e-12 & s_ah[, 3] <= s_ah[, 2] + 1e-12))
})
