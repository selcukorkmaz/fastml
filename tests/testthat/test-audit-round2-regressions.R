library(testthat)

# Regression tests covering the second-round 0.8.0 audit fixes:
# survival metrics (#2, #3), parsnip survival risk sign (#13b),
# parameter defaults/registries/grids (#11b, #18, #24, #25, #26, #27, #38, #43),
# explainability & plotting (#14, #15, #16, #17, #30, #32b, #33, #34, #42),
# leakage & security guards (#19, #28, #40), fastexplore (#29),
# summary brier_times (#31), learning_curve structured resampling (#23b),
# case-only class names (#21), get_best_model_idx NA handling (#36),
# sanitize collisions (#39), and spurious stratification warnings (#41).

test_that("#2 Uno's C-index retains comparable pairs with later subject > tau", {
  skip_if_not_installed("survival")

  # Construct deterministic dataset where subjects 3 and 4 survive past tau = 5
  train_time <- c(1, 2, 3, 4, 6, 8, 10, 12)
  train_status <- c(1, 1, 0, 1, 1, 0, 1, 1)

  test_time <- c(2, 4, 7, 9)
  test_status <- c(1, 1, 1, 0)
  # Pairs with event_i = 1 and T_i <= tau = 5:
  #   i = 1 (T=2, r=3): j=2 (T=4, r=4 -> discordant), j=3 (T=7 > tau, r=2 -> concordant), j=4 (T=9 > tau, r=1 -> concordant)
  #   i = 2 (T=4, r=4): j=3 (T=7 > tau, r=2 -> concordant), j=4 (T=9 > tau, r=1 -> concordant)
  # Old buggy code dropped j=3,4 because time_val <= tau filtered j as well,
  # leaving only pair (1,2) and reporting Uno C = 0.0 instead of ~0.8!
  risk <- c(3, 4, 2, 1)
  tau <- 5

  censor_fn <- fastml:::create_censor_eval(train_time, train_status)

  uno_val <- fastml:::compute_uno_c_index(
    train_time = train_time,
    train_status = train_status,
    test_time = test_time,
    test_status = test_status,
    risk_vec = risk,
    tau = tau,
    censor_eval_fn = censor_fn
  )

  # Exact reference computation (Uno et al. 2011)
  g_vals <- censor_fn(test_time)
  w1 <- 1 / (g_vals[1]^2)
  w2 <- 1 / (g_vals[2]^2)
  expected_uno <- (w1 * 2 + w2 * 2) / (w1 * 3 + w2 * 2)

  expect_true(is.finite(uno_val))
  expect_gt(uno_val, 0.7)
  expect_equal(uno_val, expected_uno, tolerance = 1e-6)
})

test_that("#3 compute_ibrier uses Graf IPCW normalization by n by default", {
  skip_if_not_installed("survival")

  # Training censoring survival G(t) = 1 everywhere (no training censoring)
  train_time <- c(2, 4, 6, 8, 10, 12)
  train_status <- rep(1, 6)

  # Test set of n = 4 subjects; two are censored BEFORE eval_time = 5
  # Subject 1: T=2, status=0 (censored before 5 -> contributes 0)
  # Subject 2: T=3, status=0 (censored before 5 -> contributes 0)
  # Subject 3: T=4, status=1 (event before 5 -> Y=0, (0 - 0.5)^2 = 0.25)
  # Subject 4: T=8, status=1 (event after 5  -> Y=1, (1 - 0.5)^2 = 0.25)
  # Graf estimator divides by n = 4 -> (0 + 0 + 0.25 + 0.25) / 4 = 0.125
  # Old inflated estimator divided by non-zero-weight count = 2 -> 0.250
  eval_times <- c(5, 7)
  surv_mat <- matrix(0.5, nrow = 4, ncol = 2)
  censor_fn <- fastml:::create_censor_eval(train_time, train_status)

  res_graf <- fastml:::compute_ibrier(
    eval_times = eval_times,
    surv_mat = surv_mat,
    time_vec = c(2, 3, 4, 8),
    status_vec = c(0, 0, 1, 1),
    tau = 7,
    censor_eval_fn = censor_fn,
    include_zero = FALSE
  )
  res_non_missing <- fastml:::compute_ibrier(
    eval_times = eval_times,
    surv_mat = surv_mat,
    time_vec = c(2, 3, 4, 8),
    status_vec = c(0, 0, 1, 1),
    tau = 7,
    censor_eval_fn = censor_fn,
    normalize_by = "non_missing",
    include_zero = FALSE
  )

  expect_equal(res_graf$curve[1], 0.125, tolerance = 1e-6)
  expect_equal(res_graf$ibs, 0.125 * (7 - 5) / 7, tolerance = 1e-6)
  expect_equal(res_non_missing$curve[1], 0.25, tolerance = 1e-6)
  expect_lt(res_graf$ibs, res_non_missing$ibs)
})

test_that("#11b, #24, #25, #26 parameter defaults, registries, xgboost mtry, and naive_Bayes grid", {
  # #11b natural-scale fixed defaults
  dt_def <- fastml::get_default_params("decision_tree", task = "classification", engine = "rpart")
  expect_equal(dt_def$cost_complexity, 0.01)
  expect_gt(dt_def$cost_complexity, 0)

  mlp_brulee <- fastml::get_default_params("mlp", task = "classification", engine = "brulee")
  expect_equal(mlp_brulee$learn_rate, 0.1)
  expect_gt(mlp_brulee$learn_rate, 0)

  # #11b multinom_reg default tune ranges on log10 scale (not collapsed to [0, 1])
  mn_glmnet <- fastml::get_default_tune_params("multinom_reg", iris, "Species", "glmnet")
  expect_equal(mn_glmnet$penalty, c(-5, 0))
  mn_nnet <- fastml::get_default_tune_params("multinom_reg", iris, "Species", "nnet")
  expect_equal(mn_nnet$penalty, c(-5, 0))

  # #24 parsnip default engines for multinom_reg and mlp
  expect_equal(fastml::get_parsnip_default_engine("multinom_reg"), "nnet")
  expect_equal(fastml::get_parsnip_default_engine("mlp"), "nnet")

  # #25 xgboost spec receives num_predictors in correct position so default mtry scales with p
  set.seed(1)
  df25 <- as.data.frame(matrix(rnorm(25 * 30), ncol = 25))
  df25$y <- rnorm(30)
  xgb_spec <- fastml:::define_xgboost_spec(
    task = "regression",
    train_data = df25,
    label = "y",
    tuning = FALSE,
    engine = "xgboost"
  )
  mtry_val <- rlang::eval_tidy(xgb_spec$model_spec$args$mtry)
  expect_equal(mtry_val, 5) # floor(sqrt(25)) = 5, not stuck at 2

  # #26 naive_Bayes smoothness strictly positive for klaR
  nb_grid <- fastml::get_default_tune_params("naive_Bayes", iris, "Species", "klaR")
  expect_gt(nb_grid$smoothness[1], 0)
  nb_exp <- fastml::get_expanded_tune_params("naive_Bayes", iris, "Species", "klaR")
  expect_gt(nb_exp$smoothness[1], 0)
})

test_that("#11b & #24 partial tune_params for decision_tree and untuned/tuned multinom_reg glmnet work", {
  skip_if_not_installed("rpart")
  skip_if_not_installed("glmnet")

  dt_fit <- fastml(
    data = iris,
    label = "Species",
    algorithms = "decision_tree",
    resampling_method = "cv",
    folds = 2,
    use_default_tuning = FALSE,
    tune_params = list(decision_tree = list(rpart = list(min_n = c(5, 10)))),
    seed = 42
  )
  expect_s3_class(dt_fit, "fastml")
  dt_acc <- collect_metrics(dt_fit)
  expect_gt(dt_acc$.estimate[dt_acc$.metric == "accuracy"][1], 0.8)

  mn_untuned <- fastml(
    data = iris,
    label = "Species",
    algorithms = "multinom_reg",
    algorithm_engines = list(multinom_reg = "glmnet"),
    resampling_method = "none",
    use_default_tuning = FALSE,
    seed = 42
  )
  mn_u_acc <- collect_metrics(mn_untuned)
  expect_gt(mn_u_acc$.estimate[mn_u_acc$.metric == "accuracy"][1], 0.8)

  mn_tuned <- suppressWarnings(fastml(
    data = iris,
    label = "Species",
    algorithms = "multinom_reg",
    algorithm_engines = list(multinom_reg = "glmnet"),
    resampling_method = "cv",
    folds = 2,
    use_default_tuning = TRUE,
    grid_levels = 2,
    seed = 42
  ))
  mn_t_acc <- collect_metrics(mn_tuned)
  expect_gt(mn_t_acc$.estimate[mn_t_acc$.metric == "accuracy"][1], 0.8)
})

test_that("#13b parsnip cox_ph and survreg predict(type = 'risk') has positive risk sign", {
  skip_if_not_installed("survival")
  skip_if_not_installed("censored")

  set.seed(101)
  n <- 160
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  # Higher x1 -> higher hazard -> shorter survival time
  time <- stats::rexp(n, rate = exp(1.4 * x1))
  censor <- stats::rexp(n, rate = 0.25)
  obs_time <- pmax(pmin(time, censor), 1e-3)
  status <- as.integer(time <= censor)
  surv_df <- data.frame(time = obs_time, status = status, x1 = x1, x2 = x2)

  fit_surv <- suppressWarnings(fastml(
    data = surv_df,
    label = c("time", "status"),
    task = "survival",
    algorithms = c("cox_ph", "survreg"),
    resampling_method = "cv",
    folds = 2,
    metric = "c_index",
    seed = 42
  ))

  newdata <- data.frame(x1 = seq(-2, 2, length.out = 20), x2 = 0)
  risk_cox <- predict(fit_surv, newdata = newdata, model_name = "cox_ph", type = "risk")
  risk_sr <- predict(fit_surv, newdata = newdata, model_name = "survreg", type = "risk")

  expect_gt(stats::cor(as.numeric(risk_cox), newdata$x1), 0.9)
  expect_gt(stats::cor(as.numeric(risk_sr), newdata$x1), 0.9)

  m <- collect_metrics(fit_surv)
  c_vals <- m$.estimate[m$.metric == "c_index"]
  expect_true(all(c_vals > 0.7))
})

test_that("#14 & #34 explain_stability aligns with event_class and drops group_cols", {
  skip_if_not_installed("DALEX")

  set.seed(202)
  n <- 120
  grp <- rep(paste0("G", seq_len(12)), each = 10)
  x_sig <- rnorm(n)
  x_noise <- rnorm(n)
  prob <- stats::plogis(2.5 * x_sig)
  y <- factor(ifelse(stats::runif(n) < prob, "pos", "neg"), levels = c("pos", "neg"))
  df <- data.frame(grp = grp, x_sig = x_sig, x_noise = x_noise, y = y)

  fit_first <- suppressMessages(fastml(
    data = df,
    label = "y",
    group_cols = "grp",
    algorithms = "logistic_reg",
    folds = 3,
    event_class = "first",
    store_fold_models = TRUE,
    seed = 11
  ))
  stab_first <- suppressMessages(explain_stability(fit_first, vi_iterations = 5, seed = 11))
  expect_false("grp" %in% stab_first$importance_summary$variable)
  sig_imp_1 <- stab_first$importance_summary$mean_importance[stab_first$importance_summary$variable == "x_sig"]
  noise_imp_1 <- stab_first$importance_summary$mean_importance[stab_first$importance_summary$variable == "x_noise"]
  expect_gt(sig_imp_1, noise_imp_1)
  expect_gt(sig_imp_1, 0)

  fit_second <- suppressMessages(fastml(
    data = df,
    label = "y",
    group_cols = "grp",
    algorithms = "logistic_reg",
    folds = 3,
    event_class = "second",
    store_fold_models = TRUE,
    seed = 11
  ))
  stab_second <- suppressMessages(explain_stability(fit_second, vi_iterations = 5, seed = 11))
  expect_false("grp" %in% stab_second$importance_summary$variable)
  sig_imp_2 <- stab_second$importance_summary$mean_importance[stab_second$importance_summary$variable == "x_sig"]
  noise_imp_2 <- stab_second$importance_summary$mean_importance[stab_second$importance_summary$variable == "x_noise"]
  expect_gt(sig_imp_2, noise_imp_2)
  expect_gt(sig_imp_2, 0)
})

test_that("#15, #30, #42 explain_dalex preserves multiclass y, maps grid_size to grid_points, and handles regression", {
  skip_if_not_installed("DALEX")
  skip_if_not_installed("nnet")

  pdf(tempfile(fileext = ".pdf"))
  on.exit(dev.off(), add = TRUE)

  fit_mc <- fastml(
    data = iris,
    label = "Species",
    algorithms = "multinom_reg",
    resampling_method = "none",
    use_default_tuning = FALSE,
    seed = 42
  )
  # Check explainer preserves 3-class factor target and multiclass model_info
  prep_mc <- fastml:::fastml_prepare_explainer_inputs(fit_mc, data = "train")
  expl_mc <- fastml:::fastml_build_dalex_explainers(prep_mc)$explainers[[1]]
  expect_true(is.factor(expl_mc$y))
  expect_equal(nlevels(expl_mc$y), 3L)
  expect_equal(expl_mc$model_info$type, "multiclass")

  exp_mc <- suppressWarnings(suppressMessages(explain_dalex(
    fit_mc,
    features = "Petal.Length",
    grid_size = 7,
    shap_sample = 2,
    vi_iterations = 2,
    seed = 42
  )))
  expect_false(is.null(exp_mc$variable_importance))
  expect_false(is.null(exp_mc$model_profiles))
  # grid_size = 7 should control grid_points (7 unique _x_ values), NOT sample N = 7 observations
  expect_equal(length(unique(exp_mc$model_profiles$agr_profiles$`_x_`)), 7L)
  expect_gt(length(unique(exp_mc$model_profiles$cp_profiles$`_ids_`)), 7L)

  # Regression task produces RMSE-based VI without classification labels
  fit_reg <- fastml(
    data = mtcars,
    label = "mpg",
    algorithms = "linear_reg",
    resampling_method = "none",
    use_default_tuning = FALSE,
    seed = 42
  )
  exp_reg <- suppressWarnings(suppressMessages(explain_dalex(
    fit_reg,
    features = "wt",
    grid_size = 6,
    shap_sample = 2,
    vi_iterations = 2,
    seed = 42
  )))
  expect_false(is.null(exp_reg$variable_importance))
  expect_equal(length(unique(exp_reg$model_profiles$agr_profiles$`_x_`)), 6L)
})

test_that("#16 plot_ice works with ranger and plots probabilities (not log-odds) for glm", {
  skip_if_not_installed("pdp")
  skip_if_not_installed("ranger")

  pdf(tempfile(fileext = ".pdf"))
  on.exit(dev.off(), add = TRUE)

  iris_bin <- iris[iris$Species != "setosa", ]
  iris_bin$Species <- droplevels(iris_bin$Species)

  fit_rf <- fastml(
    data = iris_bin,
    label = "Species",
    algorithms = "rand_forest",
    resampling_method = "none",
    use_default_tuning = FALSE,
    seed = 42
  )
  p_rf <- suppressWarnings(plot_ice(fit_rf, features = "Petal.Length", grid.resolution = 5))
  expect_s3_class(p_rf$plot, "ggplot")
  expect_true(is.data.frame(p_rf$data))

  fit_glm <- suppressWarnings(fastml(
    data = iris_bin,
    label = "Species",
    algorithms = "logistic_reg",
    resampling_method = "none",
    use_default_tuning = FALSE,
    seed = 42
  ))
  p_glm <- suppressWarnings(plot_ice(fit_glm, features = "Petal.Length", grid.resolution = 5))
  expect_s3_class(p_glm$plot, "ggplot")
  y_vals <- p_glm$data$yhat
  expect_true(all(is.finite(y_vals)))
  expect_true(all(y_vals >= -1e-8 & y_vals <= 1 + 1e-8))
})

test_that("#17 plot(type = 'roc') uses explicit levels & direction without flipping AUC < 0.5", {
  skip_if_not_installed("pROC")

  pdf(tempfile(fileext = ".pdf"))
  on.exit(dev.off(), add = TRUE)

  iris_bin <- iris[iris$Species != "setosa", ]
  iris_bin$Species <- droplevels(iris_bin$Species)

  fit <- suppressWarnings(fastml(
    data = iris_bin,
    label = "Species",
    algorithms = "logistic_reg",
    resampling_method = "none",
    use_default_tuning = FALSE,
    seed = 42
  ))

  # Deliberately invert probabilities so true ROC AUC for positive_class is < 0.2
  pos <- fit$positive_class
  neg <- setdiff(levels(iris_bin$Species), pos)[1]
  preds <- fit$predictions$logistic_reg
  old_pos <- preds[[paste0(".pred_", pos)]]
  preds[[paste0(".pred_", pos)]] <- 1 - old_pos
  preds[[paste0(".pred_", neg)]] <- old_pos
  fit$predictions$logistic_reg <- preds

  # Verify the explicit pROC::roc contract does not flip AUC above 0.5
  roc_check <- pROC::roc(
    response = preds$truth,
    predictor = preds[[paste0(".pred_", pos)]],
    levels = c(neg, pos),
    direction = "<",
    quiet = TRUE
  )
  expect_lt(as.numeric(pROC::auc(roc_check)), 0.5)
  expect_no_error(plot(fit, type = "roc"))
  p_roc <- ggplot2::last_plot()
  # Legend label inside the ROC plot should show AUC < 0.50 (not flipped to 1 - AUC)
  color_scale <- p_roc$scales$get_scales("colour")
  legend_labels <- as.character(color_scale$labels)
  auc_parsed <- as.numeric(sub(".*AUC = ([0-9.]+)\\).*", "\\1", legend_labels[1]))
  expect_true(is.finite(auc_parsed))
  expect_lt(auc_parsed, 0.5)
})

test_that("#18 nested_cv searches all user tuning values beyond grid_levels", {
  skip_if_not_installed("rpart")

  fit_nested <- fastml(
    data = iris,
    label = "Species",
    algorithms = "decision_tree",
    resampling_method = "nested_cv",
    outer_folds = 2,
    folds = 2,
    grid_levels = 3,
    use_default_tuning = FALSE,
    tune_params = list(decision_tree = list(rpart = list(min_n = c(2, 5, 10, 20)))),
    seed = 42
  )
  inner_res <- fit_nested$nested_cv[["decision_tree (rpart)"]]$inner_results[[1]]
  searched_min_n <- sort(unique(tune::collect_metrics(inner_res)$min_n))
  expect_equal(searched_min_n, c(2, 5, 10, 20))
})

test_that("#19 custom resamples built on full data errors for holdout leakage", {
  skip_if_not_installed("rsample")

  full_resamples <- rsample::vfold_cv(mtcars, v = 3)
  expect_error(
    fastml(
      data = mtcars,
      label = "mpg",
      algorithms = "linear_reg",
      resamples = full_resamples,
      use_default_tuning = FALSE,
      seed = 42
    ),
    "holdout|leak|train_data"
  )
})

test_that("#21 case-only class names ('A' vs 'a') keep distinct probability columns", {
  set.seed(303)
  n <- 120
  x <- rnorm(n)
  y <- factor(ifelse(stats::plogis(2.2 * x) > stats::runif(n), "A", "a"), levels = c("A", "a"))
  df <- data.frame(x = x, y = y)

  # Direct helper checks
  prob_df <- data.frame(.pred_A = c(0.9, 0.1), .pred_a = c(0.1, 0.9), check.names = FALSE)
  aligned <- fastml:::fastml_align_prob_matrix(prob_df, c(".pred_A", ".pred_a"), c("A", "a"))
  expect_equal(aligned$cols, c(".pred_A", ".pred_a"))
  expect_equal(as.numeric(aligned$mat[, ".pred_A"]), c(0.9, 0.1))
  expect_equal(as.numeric(aligned$mat[, ".pred_a"]), c(0.1, 0.9))

  res_first <- fastml:::fastml_resolve_binary_prob_column(c(".pred_A", ".pred_a"), c("A", "a"), "first")
  res_second <- fastml:::fastml_resolve_binary_prob_column(c(".pred_A", ".pred_a"), c("A", "a"), "second")
  expect_equal(res_first$prob_col, ".pred_A")
  expect_equal(res_second$prob_col, ".pred_a")

  fit <- fastml(
    data = df,
    label = "y",
    algorithms = "logistic_reg",
    resampling_method = "none",
    use_default_tuning = FALSE,
    seed = 42
  )
  m <- collect_metrics(fit)
  expect_gt(m$.estimate[m$.metric == "roc_auc"][1], 0.75)
  expect_lt(m$.estimate[m$.metric == "logloss"][1], 0.6)
})

test_that("#23b learning_curve = TRUE works with grouped, blocked, rolling, and stratified_cox", {
  set.seed(404)
  n <- 120
  df_grp <- data.frame(
    grp = rep(paste0("G", seq_len(20)), each = 6),
    x1 = rnorm(n),
    x2 = rnorm(n)
  )
  df_grp$y <- 2 * df_grp$x1 + rnorm(n, sd = 0.5)

  fit_grp <- suppressMessages(suppressWarnings(fastml(
    data = df_grp,
    label = "y",
    group_cols = "grp",
    resampling_method = "grouped_cv",
    folds = 3,
    algorithms = "linear_reg",
    use_default_tuning = FALSE,
    learning_curve = TRUE,
    seed = 42
  )))
  expect_true(is.data.frame(fit_grp$learning_curve$data))
  expect_true(any(is.finite(fit_grp$learning_curve$data$Performance)))

  df_time <- data.frame(
    t = seq_len(n),
    x1 = rnorm(n),
    x2 = rnorm(n)
  )
  df_time$y <- 1.5 * df_time$x1 + rnorm(n, sd = 0.5)

  fit_blk <- suppressWarnings(fastml(
    data = df_time,
    label = "y",
    block_col = "t",
    resampling_method = "blocked_cv",
    block_size = 10,
    folds = 3,
    algorithms = "linear_reg",
    use_default_tuning = FALSE,
    learning_curve = TRUE,
    seed = 42
  ))
  expect_true(is.data.frame(fit_blk$learning_curve$data))
  expect_true(any(is.finite(fit_blk$learning_curve$data$Performance)))

  fit_roll <- suppressWarnings(fastml(
    data = df_time,
    label = "y",
    block_col = "t",
    resampling_method = "rolling_origin",
    initial_window = 20,
    assess_window = 10,
    algorithms = "linear_reg",
    use_default_tuning = FALSE,
    learning_curve = TRUE,
    seed = 42
  ))
  expect_true(is.data.frame(fit_roll$learning_curve$data))
  expect_true(any(is.finite(fit_roll$learning_curve$data$Performance)))

  if (requireNamespace("survival", quietly = TRUE)) {
    lung_clean <- stats::na.omit(survival::lung[, c("time", "status", "age", "sex", "ph.ecog")])
    lung_clean$status <- as.integer(lung_clean$status == 2)
    lung_clean$sex <- factor(lung_clean$sex)

    fit_scox <- suppressWarnings(fastml(
      data = lung_clean,
      label = c("time", "status"),
      task = "survival",
      algorithms = "stratified_cox",
      strata_cols = "sex",
      resampling_method = "none",
      learning_curve = TRUE,
      seed = 42
    ))
    expect_true(is.data.frame(fit_scox$learning_curve$data))
    expect_true(any(is.finite(fit_scox$learning_curve$data$Performance)))
  }
})

test_that("#27 3-class logistic_reg remapping preserves algorithm_engines and tune_params", {
  skip_if_not_installed("glmnet")

  expect_warning(
    fit_remap <- fastml(
      data = iris,
      label = "Species",
      algorithms = "logistic_reg",
      algorithm_engines = list(logistic_reg = "glmnet"),
      tune_params = list(logistic_reg = list(glmnet = list(penalty = c(0.01, 0.1)))),
      resampling_method = "cv",
      folds = 2,
      use_default_tuning = FALSE,
      seed = 42
    ),
    "multinom_reg"
  )
  expect_true(any(grepl("^multinom_reg", names(fit_remap$models))))
  expect_equal(fit_remap$engine_names$multinom_reg, "glmnet")
  param_df <- fit_remap$tuning_grid$multinom_reg$glmnet$parameters
  pen_raw <- as.character(param_df$values[param_df$parameter == "penalty"][[1]])
  pen_vals <- as.numeric(trimws(strsplit(pen_raw, ",")[[1]]))
  expect_equal(sort(pen_vals), c(0.01, 0.1))
})

test_that("#28 & #40 security guards allow package functions, catch global df refs, and block <<-", {
  skip_if_not_installed("recipes")

  df_roll <- data.frame(x = as.numeric(seq_len(20)), y = rnorm(20))
  rec_valid <- recipes::recipe(y ~ x, data = df_roll) %>%
    recipes::step_impute_roll(x, statistic = stats::median, window = 3)
  expect_no_error(fastml:::fastml_validate_user_recipe(rec_valid))

  # Global data frame reference inside a custom recipe step quosure
  assign(".fastml_test_leak_df", data.frame(z = 1:5), envir = .GlobalEnv)
  on.exit(rm(".fastml_test_leak_df", envir = .GlobalEnv), add = TRUE)
  q_leak <- rlang::new_quosure(quote(mean(.fastml_test_leak_df$z)), env = .GlobalEnv)
  fake_rec <- structure(
    list(
      var_info = data.frame(variable = c("x", "y"), stringsAsFactors = FALSE),
      steps = list(structure(list(expr = q_leak), class = c("step_mutate", "step")))
    ),
    class = "recipe"
  )
  expect_error(
    fastml:::fastml_validate_user_recipe(fake_rec),
    "global|leak|external|unsafe"
  )

  # Sandbox blocks <<- and ->>
  audit_env <- fastml:::fastml_init_audit_env(enabled = TRUE)
  sb <- fastml:::fastml_build_sandbox_env(audit_env, context = "test_hook")
  expect_error(
    eval(parse(text = "x <<- 1"), envir = sb),
    "super-assignment"
  )
  expect_error(
    eval(parse(text = "1 ->> x"), envir = sb),
    "super-assignment"
  )
})

test_that("#29 fastexplore handles 1 NA col, constant numeric col, and date_time_cols", {
  pdf(tempfile(fileext = ".pdf"))
  on.exit(dev.off(), add = TRUE)

  df_exp <- data.frame(
    num_ok = rnorm(30),
    num_const = rep(5, 30),
    num_na = c(NA, NA, rnorm(28)),
    dt = as.Date("2025-01-01") + seq_len(30),
    grp = factor(rep(c("A", "B"), 15))
  )

  res <- suppressWarnings(suppressMessages(fastexplore(
    data = df_exp,
    visualize = c("histogram"),
    normality_tests = "shapiro",
    save_results = FALSE
  )))
  expect_true(is.list(res))
  expect_equal(res$date_time_cols, "dt")
})

test_that("#31 summary(brier_times = 100) evaluates at t = 100 instead of snapping to quartile", {
  skip_if_not_installed("survival")

  lung_clean <- stats::na.omit(survival::lung[, c("time", "status", "age", "sex", "ph.ecog")])
  lung_clean$status <- as.integer(lung_clean$status == 2)

  fit_s <- fastml(
    data = lung_clean,
    label = c("time", "status"),
    task = "survival",
    algorithms = "cox_ph",
    resampling_method = "none",
    seed = 42
  )

  out <- utils::capture.output(summary(fit_s, type = "metrics", brier_times = 100))
  expect_true(any(grepl("Brier\\(t=100\\)", out)))
})

test_that("#32b plot(type = 'bar') with bootstrap_ci = TRUE has 1 row per model and no NAs", {
  pdf(tempfile(fileext = ".pdf"))
  on.exit(dev.off(), add = TRUE)

  iris_bin <- iris[iris$Species != "setosa", ]
  iris_bin$Species <- droplevels(iris_bin$Species)

  fit_ci <- suppressWarnings(fastml(
    data = iris_bin,
    label = "Species",
    algorithms = "logistic_reg",
    resampling_method = "none",
    use_default_tuning = FALSE,
    bootstrap_ci = TRUE,
    bootstrap_samples = 20,
    seed = 42
  ))
  expect_no_error(plot(fit_ci, type = "bar"))
  p_bar <- ggplot2::last_plot()
  expect_false(any(is.na(p_bar$data$Value)))
  expect_equal(nrow(p_bar$data), length(unique(p_bar$data$Metric)))
})

test_that("#33 multiclass explain_ale facets by .class", {
  skip_if_not_installed("iml")
  skip_if_not_installed("nnet")

  pdf(tempfile(fileext = ".pdf"))
  on.exit(dev.off(), add = TRUE)

  fit_mc <- fastml(
    data = iris,
    label = "Species",
    algorithms = "multinom_reg",
    resampling_method = "none",
    use_default_tuning = FALSE,
    seed = 42
  )
  fe_ale <- suppressMessages(explain_ale(fit_mc, feature = "Petal.Length", grid.size = 5))
  expect_true(".class" %in% names(fe_ale$results))
  p_ale <- ggplot2::last_plot()
  expect_s3_class(p_ale, "ggplot")
  expect_true(inherits(p_ale$facet, "FacetWrap"))
})

test_that("#36 get_best_model_idx handles NA metric values cleanly", {
  df_na <- data.frame(
    Model = c("a", "b", "c"),
    Engine = c("e1", "e2", "e3"),
    roc_auc = c(NA_real_, 0.80, 0.92),
    rmse = c(NA_real_, 2.5, 1.1),
    all_na = c(NA_real_, NA_real_, NA_real_),
    stringsAsFactors = FALSE
  )

  expect_equal(fastml::get_best_model_idx(df_na, "roc_auc"), 3L)
  expect_equal(fastml::get_best_model_idx(df_na, "rmse"), 3L)
  expect_equal(fastml::get_best_model_idx(df_na, "all_na"), integer(0))
})

test_that("#38 tuning_complexity widens/narrows parameter ranges in tuning", {
  skip_if_not_installed("rpart")

  quick_p <- fastml::get_tuning_params_for_complexity("decision_tree", iris, "Species", "rpart", "quick")
  bal_p <- fastml::get_tuning_params_for_complexity("decision_tree", iris, "Species", "rpart", "balanced")
  thor_p <- fastml::get_tuning_params_for_complexity("decision_tree", iris, "Species", "rpart", "thorough")
  exh_p <- fastml::get_tuning_params_for_complexity("decision_tree", iris, "Species", "rpart", "exhaustive")

  expect_lt(diff(quick_p$cost_complexity), diff(bal_p$cost_complexity))
  expect_gt(thor_p$tree_depth[2], bal_p$tree_depth[2])
  expect_gte(diff(exh_p$cost_complexity), diff(thor_p$cost_complexity))

  # End-to-end check that tuning_complexity = 'thorough' uses wider tree_depth in fastml()
  fit_bal <- suppressWarnings(fastml(
    data = iris,
    label = "Species",
    algorithms = "decision_tree",
    resampling_method = "cv",
    folds = 2,
    tuning_complexity = "balanced",
    grid_levels = 2,
    use_default_tuning = TRUE,
    seed = 42
  ))
  fit_thor <- suppressWarnings(fastml(
    data = iris,
    label = "Species",
    algorithms = "decision_tree",
    resampling_method = "cv",
    folds = 2,
    tuning_complexity = "thorough",
    grid_levels = 2,
    use_default_tuning = TRUE,
    seed = 42
  ))
  bal_df <- fit_bal$tuning_grid$decision_tree$rpart$parameters
  thor_df <- fit_thor$tuning_grid$decision_tree$rpart$parameters
  bal_raw <- as.character(bal_df$values[bal_df$parameter == "tree_depth"][[1]])
  thor_raw <- as.character(thor_df$values[thor_df$parameter == "tree_depth"][[1]])
  max_depth_bal <- max(as.numeric(trimws(strsplit(bal_raw, ",")[[1]])))
  max_depth_thor <- max(as.numeric(trimws(strsplit(thor_raw, ",")[[1]])))
  expect_gt(max_depth_thor, max_depth_bal)
})

test_that("#39 sanitize prevents duplicate name collisions", {
  vec_out <- fastml::sanitize(c("growth%", "growth"))
  expect_equal(length(vec_out), 2L)
  expect_equal(anyDuplicated(vec_out), 0L)

  df_col <- data.frame("growth%" = 1:3, growth = 4:6, check.names = FALSE)
  df_out <- fastml::sanitize(df_col)
  expect_equal(anyDuplicated(names(df_out)), 0L)
  expect_true("growth" %in% names(df_out))
})

test_that("#41 no spurious stratification warnings for group_cols / block_col with default stratify", {
  set.seed(505)
  n <- 120
  df_g <- data.frame(
    grp = rep(paste0("G", seq_len(12)), each = 10),
    x1 = rnorm(n),
    x2 = rnorm(n),
    y = factor(sample(c("A", "B"), n, replace = TRUE))
  )

  warns_g <- character(0)
  withCallingHandlers(
    suppressMessages(fastml(
      data = df_g,
      label = "y",
      group_cols = "grp",
      folds = 3,
      algorithms = "logistic_reg",
      use_default_tuning = FALSE,
      seed = 42
    )),
    warning = function(w) {
      warns_g <<- c(warns_g, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false(any(grepl("Stratified holdout|Grouped stratification failed", warns_g)))

  df_t <- data.frame(
    t = seq_len(n),
    x1 = rnorm(n),
    y = factor(sample(c("A", "B"), n, replace = TRUE))
  )
  warns_t <- character(0)
  withCallingHandlers(
    suppressMessages(fastml(
      data = df_t,
      label = "y",
      block_col = "t",
      resampling_method = "blocked_cv",
      block_size = 15,
      folds = 3,
      algorithms = "logistic_reg",
      use_default_tuning = FALSE,
      seed = 42
    )),
    warning = function(w) {
      warns_t <<- c(warns_t, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false(any(grepl("Stratified holdout", warns_t)))
})

test_that("#43 LiblineaR logistic_reg omits invalid mixture=0.5 and fixes mixture=0 when tuning", {
  iris_bin <- iris[iris$Species != "setosa", ]
  iris_bin$Species <- droplevels(iris_bin$Species)

  def_grid <- fastml::get_default_tune_params("logistic_reg", iris_bin, "Species", "LiblineaR")
  expect_null(def_grid$mixture)
  expect_equal(def_grid$penalty, c(-5, 0))

  exp_grid <- fastml::get_expanded_tune_params("logistic_reg", iris_bin, "Species", "LiblineaR")
  expect_null(exp_grid$mixture)

  spec_lib <- fastml:::define_logistic_reg_spec(
    task = "classification",
    tuning = TRUE,
    engine = "LiblineaR"
  )
  mix_val <- rlang::eval_tidy(spec_lib$model_spec$args$mixture)
  expect_equal(mix_val, 0)
})

test_that("re-audit #21 explain_dalex does not invert case-only class names ('A' vs 'a')", {
  skip_if_not_installed("DALEX")

  pdf(tempfile(fileext = ".pdf"))
  on.exit(dev.off(), add = TRUE)

  set.seed(601)
  n <- 100
  x <- rnorm(n)
  y <- factor(ifelse(x > 0, "a", "A"), levels = c("A", "a"))
  df <- data.frame(x = x, noise = rnorm(n), y = y)

  fit_case <- suppressWarnings(fastml(
    data = df,
    label = "y",
    algorithms = "logistic_reg",
    event_class = "second",
    resampling_method = "none",
    use_default_tuning = FALSE,
    seed = 42
  ))
  ed <- suppressWarnings(suppressMessages(explain_dalex(
    fit_case,
    features = NULL,
    shap_sample = 2,
    vi_iterations = 2,
    seed = 42
  )))
  full_loss <- ed$variable_importance$dropout_loss[ed$variable_importance$variable == "_full_model_"][1]
  expect_true(is.finite(full_loss))
  expect_lt(full_loss, 0.5)
})

test_that("re-audit #17 plot(type = 'roc') works for class labels starting with 'p' (e.g. 'pos')", {
  skip_if_not_installed("pROC")

  pdf(tempfile(fileext = ".pdf"))
  on.exit(dev.off(), add = TRUE)

  set.seed(602)
  n <- 100
  x <- rnorm(n)
  y <- factor(ifelse(stats::plogis(2 * x) > stats::runif(n), "pos", "neg"), levels = c("neg", "pos"))
  df <- data.frame(x = x, y = y)

  fit_pos <- suppressWarnings(fastml(
    data = df,
    label = "y",
    algorithms = "logistic_reg",
    event_class = "second",
    resampling_method = "none",
    use_default_tuning = FALSE,
    seed = 42
  ))
  out <- utils::capture.output(plot(fit_pos, type = "roc"))
  expect_false(any(grepl("not found", out, ignore.case = TRUE)))
  p_roc <- ggplot2::last_plot()
  expect_s3_class(p_roc, "ggplot")
})

test_that("re-audit #29 fastexplore preserves integer-backed Date columns from seq.Date()", {
  pdf(tempfile(fileext = ".pdf"))
  on.exit(dev.off(), add = TRUE)

  df_dt <- data.frame(
    x = rnorm(30),
    dt_int = seq.Date(as.Date("2024-01-01"), by = "day", length.out = 30)
  )
  expect_true(is.integer(df_dt$dt_int))

  res <- suppressWarnings(suppressMessages(fastexplore(
    data = df_dt,
    visualize = NULL,
    normality_tests = "shapiro",
    save_results = FALSE
  )))
  expect_true("dt_int" %in% res$date_time_cols)
})

test_that("re-audit #6, #7, #13 exported predict_survival/predict_risk workflows, unsorted times, and aorsf risk", {
  skip_if_not_installed("survival")
  skip_if_not_installed("censored")

  set.seed(603)
  n <- 120
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  time <- stats::rexp(n, rate = exp(1.3 * x1))
  censor <- stats::rexp(n, rate = 0.25)
  df_s <- data.frame(time = pmax(pmin(time, censor), 1e-3), status = as.integer(time <= censor), x1 = x1, x2 = x2)

  fit_wf <- suppressWarnings(fastml(
    data = df_s,
    label = c("time", "status"),
    task = "survival",
    algorithms = "cox_ph",
    resampling_method = "cv",
    folds = 2,
    metric = "c_index",
    seed = 42
  ))
  nd <- data.frame(x1 = c(-1.5, 0, 1.5), x2 = c(0, 0, 0))
  wf_obj <- fit_wf$models[[1]]

  # Exported predict_survival.workflow works cleanly
  s_wf <- fastml::predict_survival(wf_obj, newdata = nd, times = c(0.5, 1.0, 2.0))
  expect_true(is.matrix(s_wf))
  expect_equal(dim(s_wf), c(3L, 3L))
  expect_true(all(is.finite(s_wf)))

  # Exported predict_risk.workflow matches predict(type = "risk") orientation (higher = worse)
  r_wf <- fastml::predict_risk(wf_obj, newdata = nd)
  r_fm <- predict(fit_wf, newdata = nd, type = "risk")
  expect_equal(as.numeric(r_wf), as.numeric(r_fm), tolerance = 1e-10)
  expect_gt(stats::cor(as.numeric(r_wf), nd$x1), 0.9)

  # Unsorted times in xgboost_aft predict_survival do not corrupt earlier time columns
  fit_xgb <- suppressWarnings(fastml(
    data = df_s,
    label = c("time", "status"),
    task = "survival",
    algorithms = "xgboost_aft",
    resampling_method = "none",
    seed = 42
  ))
  xgb_mod <- fit_xgb$models[[1]]
  t_asc <- c(0.2, 1.0, 3.0)
  s_asc <- fastml::predict_survival(xgb_mod, newdata = nd, times = t_asc)
  s_rev <- fastml::predict_survival(xgb_mod, newdata = nd, times = rev(t_asc))
  expect_equal(s_rev, s_asc[, rev(seq_along(t_asc)), drop = FALSE], tolerance = 1e-10)

  # rand_forest_survival (aorsf) supports predict(type = "risk") via -log(S(t0))
  if (requireNamespace("aorsf", quietly = TRUE)) {
    fit_rf_s <- suppressWarnings(fastml(
      data = df_s,
      label = c("time", "status"),
      task = "survival",
      algorithms = "rand_forest_survival",
      algorithm_engines = list(rand_forest_survival = "aorsf"),
      resampling_method = "none",
      seed = 42
    ))
    r_rf <- predict(fit_rf_s, newdata = nd, type = "risk")
    expect_equal(length(r_rf), 3L)
    expect_true(all(is.finite(r_rf)))
  }
})

test_that("re-audit #8 stratified_cox handles numeric strata* column with scaling without returning NAs", {
  skip_if_not_installed("survival")

  set.seed(604)
  n <- 120
  strata_site <- rep(c(10, 20, 30), length.out = n)
  x1 <- rnorm(n)
  time <- stats::rexp(n, rate = exp(0.8 * x1 + 0.02 * strata_site))
  df_sc <- data.frame(
    time = pmax(time, 1e-3),
    status = rep(1L, n),
    strata_site = strata_site,
    x1 = x1
  )

  fit_sc <- suppressWarnings(fastml(
    data = df_sc,
    label = c("time", "status"),
    task = "survival",
    algorithms = "stratified_cox",
    scaling_methods = c("center", "scale"),
    resampling_method = "none",
    seed = 42
  ))
  m <- collect_metrics(fit_sc)
  expect_true(is.finite(m$.estimate[m$.metric == "ibs"][1]))
  expect_gt(m$.estimate[m$.metric == "c_index"][1], 0.6)

  nd <- data.frame(strata_site = c(10, 20, 30), x1 = c(-1, 0, 1))
  r_sc <- predict(fit_sc, newdata = nd, type = "risk")
  s_sc <- predict(fit_sc, newdata = nd, type = "survival", eval_time = c(0.5, 1.5))
  expect_true(all(is.finite(r_sc)))
  expect_true(all(is.finite(as.matrix(s_sc))))
})

test_that("re-audit #3, #19, #25, #28, #31, #32, #40, #43 edge-case fixes", {
  skip_if_not_installed("survival")

  # #3 compute_ibrier returns NA when 100% of subjects are censored before eval_time
  cfn <- fastml:::create_censor_eval(c(1, 2, 3, 4, 5), c(1, 1, 1, 1, 1))
  ib_all_cens <- fastml:::compute_ibrier(
    eval_times = c(5, 6),
    surv_mat = matrix(0.5, nrow = 3, ncol = 2),
    time_vec = c(1, 2, 3),
    status_vec = c(0, 0, 0),
    tau = 6,
    censor_eval_fn = cfn,
    include_zero = FALSE
  )
  expect_true(all(is.na(ib_all_cens$curve)))

  # #19 custom resamples built on test_data errors
  tr <- mtcars[1:22, ]
  te <- mtcars[23:32, ]
  rs_te <- rsample::vfold_cv(te, v = 2)
  expect_error(
    fastml(train_data = tr, test_data = te, label = "mpg", algorithms = "linear_reg", resamples = rs_te, use_default_tuning = FALSE),
    "train_data|holdout|leak"
  )

  # #25 define_naive_Bayes_spec forwards engine properly (not into num_predictors)
  if (requireNamespace("discrim", quietly = TRUE)) {
    nb_h2o <- fastml:::define_naive_Bayes_spec("classification", tuning = FALSE, engine = "h2o")
    expect_equal(nb_h2o$model_spec$engine, "h2o")
  }

  # #28 recipe leakage guard catches get("global_df") lookup
  q_get <- rlang::new_quosure(quote(mean(get("some_global_df")$x)), env = .GlobalEnv)
  fake_rec_get <- structure(
    list(
      var_info = data.frame(variable = c("x", "y"), stringsAsFactors = FALSE),
      steps = list(structure(list(expr = q_get), class = c("step_mutate", "step")))
    ),
    class = "recipe"
  )
  expect_error(fastml:::fastml_validate_user_recipe(fake_rec_get), "global|leak|external|unsafe")

  # #40 sandbox rejects base::`<<-` bypass
  audit_env <- fastml:::fastml_init_audit_env(enabled = TRUE)
  expect_error(
    fastml:::fastml_prepare_sandboxed_function(
      function(d) { base::`<<-`(.fastml_tmp_x, 1); d },
      audit_env = audit_env,
      context = "test_hook"
    ),
    "namespace-qualified"
  )

  # #31 summary(brier_times = c(100, -5)) warns on non-positive -5
  lung_clean <- stats::na.omit(survival::lung[, c("time", "status", "age", "sex", "ph.ecog")])
  lung_clean$status <- as.integer(lung_clean$status == 2)
  fit_s <- fastml(data = lung_clean, label = c("time", "status"), task = "survival", algorithms = "cox_ph", resampling_method = "none", seed = 42)
  expect_warning(
    utils::capture.output(summary(fit_s, type = "metrics", brier_times = c(100, -5))),
    "-5"
  )

  # #32 regression bar plot includes R-squared (trad)
  pdf(tempfile(fileext = ".pdf"))
  on.exit(dev.off(), add = TRUE)
  fit_reg <- fastml(data = mtcars, label = "mpg", algorithms = "linear_reg", resampling_method = "none", use_default_tuning = FALSE, seed = 42)
  plot(fit_reg, type = "bar")
  p_reg <- ggplot2::last_plot()
  expect_true("R-squared (trad)" %in% levels(p_reg$data$Metric))

  # #43 LiblineaR logistic_reg spec does not pass protected cost = Inf
  spec_lib_u <- fastml:::define_logistic_reg_spec("classification", tuning = FALSE, engine = "LiblineaR")
  expect_false("cost" %in% names(spec_lib_u$model_spec$eng_args))
  spec_lib_t <- fastml:::define_logistic_reg_spec("classification", tuning = TRUE, engine = "LiblineaR")
  expect_false("cost" %in% names(spec_lib_t$model_spec$eng_args))
})
