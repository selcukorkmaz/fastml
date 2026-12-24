test_that("plot.fastml(type = 'bar') has no NA facets and supports ece and logloss > 1", {
  data(iris)
  bin <- iris[iris$Species != "setosa", ]
  bin$Species <- droplevels(bin$Species)

  fit <- suppressWarnings(fastml(
    data = bin,
    label = "Species",
    algorithms = "logistic_reg",
    metric = "ece",
    resampling_method = "cv",
    folds = 3,
    seed = 42
  ))

  # Capture ggplot printed by plot.fastml without leaving Rplots.pdf
  tf <- tempfile(fileext = ".pdf")
  grDevices::pdf(tf)
  on.exit({ grDevices::dev.off(); unlink(tf) }, add = TRUE)
  expect_no_error(plot(fit, type = "bar"))
  p_last <- ggplot2::last_plot()
  expect_s3_class(p_last, "ggplot")
  expect_false(anyNA(p_last$data$Metric))
  expect_true(all(c("Logloss", "Brier Score", "ECE") %in% as.character(p_last$data$Metric)))
})

test_that("pre-split train_data and test_data enforce NA checks, label checks, and type coercions", {
  df <- mtcars
  df$cyl_chr <- paste0("C", df$cyl)
  df$gear_int <- as.integer(df$gear)
  tr <- df[1:22, ]
  te <- df[23:32, ]

  # Missing values in pre-split train_data or test_data stop under impute_method = "error"
  tr_na <- tr; tr_na$hp[1] <- NA
  expect_error(
    fastml(train_data = tr_na, test_data = te, label = "mpg", algorithms = "linear_reg",
           resampling_method = "none", impute_method = "error"),
    "Data contains NAs"
  )
  te_na <- te; te_na$hp[1] <- NA
  expect_error(
    fastml(train_data = tr, test_data = te_na, label = "mpg", algorithms = "linear_reg",
           resampling_method = "none", impute_method = "error"),
    "Data contains NAs"
  )

  # Missing label column or NA label in test_data errors clearly
  expect_error(
    fastml(train_data = tr, test_data = te[, setdiff(names(te), "mpg")], label = "mpg",
           algorithms = "linear_reg", resampling_method = "none"),
    "both 'train_data' and 'test_data'"
  )
  te_lna <- te; te_lna$mpg[1] <- NA
  expect_error(
    fastml(train_data = tr, test_data = te_lna, label = "mpg", algorithms = "linear_reg",
           resampling_method = "none", impute_method = "medianImpute"),
    "contains 1 missing values"
  )

  # Character and integer predictors in pre-split frames train cleanly
  fit_ps <- suppressWarnings(fastml(
    train_data = tr,
    test_data = te,
    label = "mpg",
    algorithms = "linear_reg",
    resampling_method = "none",
    seed = 42
  ))
  expect_s3_class(fit_ps, "fastml")
  expect_true(is.factor(fit_ps$raw_train_data$cyl_chr))
  expect_true(is.factor(fit_ps$raw_test_data$cyl_chr))
  expect_true(is.double(fit_ps$raw_train_data$gear_int))
})

test_that("summaryFunction on regression raises an informative error", {
  custom_fn <- function(data, truth, estimate, na_rm = TRUE, ...) {
    tibble::tibble(.metric = "my_m", .estimator = "standard", .estimate = 0.5)
  }
  expect_error(
    fastml(
      data = mtcars,
      label = "mpg",
      algorithms = "linear_reg",
      summaryFunction = custom_fn,
      resampling_method = "none"
    ),
    "only supported for classification"
  )
})

test_that("logistic_reg glmnet default penalty is natural-scale and multi-engine fits work end-to-end", {
  skip_if_not_installed("glmnet")
  data(iris)
  bin <- iris[iris$Species != "setosa", ]
  bin$Species <- droplevels(bin$Species)

  # Natural-scale penalty defaults in get_default_params
  def_glmnet <- get_default_params("logistic_reg", "classification", engine = "glmnet")
  expect_gt(def_glmnet$penalty, 0)
  def_brulee <- get_default_params("logistic_reg", "classification", engine = "brulee")
  expect_gt(def_brulee$penalty, 0)
  def_lib <- get_default_params("logistic_reg", "classification", engine = "LiblineaR")
  expect_gt(def_lib$penalty, 0)

  # Multi-engine logistic_reg (glm + glmnet) trains, summarizes, predicts, and compares cleanly
  fit_me <- suppressWarnings(fastml(
    data = bin,
    label = "Species",
    algorithms = "logistic_reg",
    algorithm_engines = list(logistic_reg = c("glm", "glmnet")),
    resampling_method = "cv",
    folds = 3,
    seed = 42
  ))
  expect_equal(length(fit_me$models), 2L)
  expect_setequal(names(fit_me$models), c("logistic_reg (glm)", "logistic_reg (glmnet)"))

  # Ambiguous base algorithm name in compare_models(reference = "logistic_reg") must error
  expect_error(compare_models(fit_me, reference = "logistic_reg"), "Ambiguous 'reference'")
  cmp_me <- compare_models(fit_me, reference = "logistic_reg (glm)")
  expect_equal(nrow(cmp_me), 1L)

  # summary(algorithm = "logistic_reg") shows both engines
  sum_txt <- paste(capture.output(summary(fit_me, algorithm = "logistic_reg", type = "metrics")), collapse = "\n")
  expect_match(sum_txt, "glmnet")
  expect_match(sum_txt, "glm")

  # predict(model_name = "logistic_reg") returns named list for both engines
  preds_both <- predict(fit_me, newdata = fit_me$raw_test_data[1:4, ], model_name = "logistic_reg")
  expect_true(is.list(preds_both))
  expect_setequal(names(preds_both), c("logistic_reg (glm)", "logistic_reg (glmnet)"))
})

test_that("predict.fastml handles a bare workflow in best_model without corrupting names", {
  fit <- fastml(
    data = mtcars,
    label = "mpg",
    algorithms = "linear_reg",
    resampling_method = "none",
    seed = 42
  )
  fit_bare <- fit
  fit_bare$best_model <- fit$models[[1]]
  p <- predict(fit_bare, newdata = fit$raw_test_data[1:3, ])
  expect_true(is.numeric(p))
  expect_length(p, 3L)
})

test_that("summary.fastml reports defaulted model honestly when resampling_method = 'none'", {
  fit <- suppressWarnings(fastml(
    data = mtcars,
    label = "mpg",
    algorithms = c("linear_reg", "xgboost"),
    resampling_method = "none",
    seed = 42
  ))
  txt <- paste(capture.output(summary(fit, type = "metrics")), collapse = "\n")
  expect_match(txt, "Defaulted to first trained model")
})

test_that("explain_stability handles tied best_model_name cleanly", {
  skip_if_not_installed("DALEX")
  fit <- suppressWarnings(fastml(
    data = mtcars,
    label = "mpg",
    algorithms = c("linear_reg", "xgboost"),
    resampling_method = "cv",
    folds = 3,
    store_fold_models = TRUE,
    seed = 42
  ))
  # Simulate a tie between both models in best_model_name / best_model
  fit_tied <- fit
  fit_tied$best_model <- fit$models
  fit_tied$best_model_name <- c(linear_reg = "lm", xgboost = "xgboost")

  expect_message(
    stab <- suppressWarnings(explain_stability(fit_tied, vi_iterations = 2, seed = 42)),
    "tied for best"
  )
  expect_s3_class(stab, "fastml_stability")
})
