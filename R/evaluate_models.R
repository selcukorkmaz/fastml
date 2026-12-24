#' Evaluate Models Function
#'
#' Evaluates the trained models on the test data and computes performance metrics.
#'
#' @param models A list of trained model objects.
#' @param train_data Preprocessed training data frame.
#' @param test_data Preprocessed test data frame.
#' @param label Name of the target variable. For survival analysis this should
#'   be a character vector of length two giving the names of the time and status
#'   columns.
#' @param start_col Optional string. The name of the column specifying the
#'   start time in counting process (e.g., `(start, stop, event)`) survival
#'   data. Only used when \code{task = "survival"}.
#' @param time_col String. The name of the column specifying the event or
#'   censoring time (the "stop" time in counting process data). Only used
#'   when \code{task = "survival"}.
#' @param status_col String. The name of the column specifying the event
#'   status (e.g., 0 for censored, 1 for event). Only used when
#'   \code{task = "survival"}.
#' @param task Type of task: "classification", "regression", or "survival".
#' @param metric The performance metric to optimize (e.g., "accuracy", "rmse").
#' @param event_class A single string. Either "first" or "second" to specify which level of truth to consider as the "event".
#' @param class_threshold For binary classification, controls how class probabilities
#'   are converted into hard class predictions. The default is \code{0.5} (standard threshold).
#'   Numeric values in (0, 1) set a fixed threshold. Use \code{"auto"} (or a metric
#'   name such as \code{"f1"}, \code{"youden"}, \code{"sens"}, \code{"spec"}) to
#'   tune a threshold, or \code{"model"} to keep the model's default predictions.
#'   When \code{resolved_thresholds} supplies an entry for a model (e.g., from
#'   out-of-fold tuning), it takes precedence over \code{class_threshold}.
#' @param multiclass_auc For multiclass ROC AUC, the averaging method to use:
#'   `"macro"` (default, tidymodels) or `"macro_weighted"`. Macro weights each
#'   class equally, while macro_weighted weights by class prevalence and can
#'   change model rankings on imbalanced data.
#' @importFrom dplyr filter bind_rows pull mutate select bind_cols
#' @importFrom yardstick metric_set accuracy kap roc_auc sens spec precision f_meas rmse rsq rsq_trad mae
#' @importFrom workflows pull_workflow_spec pull_workflow_preprocessor workflow add_model add_recipe
#' @importFrom parsnip fit predict.model_fit
#' @importFrom tune select_best finalize_model
#' @importFrom rlang sym syms
#' @importFrom tibble tibble
#' @param eval_times Optional numeric vector of evaluation horizons for survival
#'   metrics. Passed through to \code{process_model}.
#' @param bootstrap_ci Logical indicating whether bootstrap confidence intervals
#'   should be computed for the evaluation metrics.
#' @param bootstrap_samples Number of bootstrap resamples used when
#'   \code{bootstrap_ci = TRUE}.
#' @param bootstrap_seed Optional integer seed for the bootstrap procedure used
#'   in metric estimation.
#' @param at_risk_threshold Minimum proportion of subjects that must remain at
#'   risk to define \eqn{t_{max}} when computing survival metrics such as the
#'   integrated Brier score.
#' @param survival_metric_convention Character string specifying which survival
#'   metric conventions to follow. `"fastml"` (default) uses fastml's internal
#'   defaults for evaluation horizons and t_max. `"tidymodels"` uses
#'   `eval_times` as the explicit evaluation grid and applies yardstick-style
#'   Brier/IBS normalization; when `eval_times` is `NULL`, time-dependent Brier
#'   metrics are omitted.
#' @param precomputed_predictions Reserved for internal API compatibility
#'   (currently unused; predictions are computed directly from each fitted model).
#' @param summaryFunction Optional custom classification metric function passed
#'   through to \code{process_model} for holdout evaluation.
#' @param calibrators Optional named list of \code{fastml_calibrator} objects
#'   (keyed by algorithm or nested by algorithm and engine) to apply during
#'   binary classification holdout evaluation.
#' @param resolved_thresholds Optional named list of pre-resolved threshold
#'   specifications (keyed by algorithm or nested by algorithm and engine) to
#'   apply during binary classification holdout evaluation.
#' @return A list with two elements:
#'   \describe{
#'     \item{performance}{A named list of performance metric tibbles for each model.}
#'     \item{predictions}{A named list of data frames with columns including truth, predictions, and probabilities per model.}
#'   }
#' @export
fastml_compute_holdout_results <- function(models,
                                           train_data,
                                           test_data,
                                           label,
                                           start_col = NULL,
                                           time_col = NULL,
                                           status_col = NULL,
                                           task,
                                           metric = NULL,
                                           event_class,
                                           class_threshold = 0.5,
                                           eval_times = NULL,
                                           bootstrap_ci = TRUE,
                                           bootstrap_samples = 500,
                                           bootstrap_seed = 1234,
                                           at_risk_threshold = 0.1,
                                           survival_metric_convention = "fastml",
                                           precomputed_predictions = NULL,
                                           summaryFunction = NULL,
                                           multiclass_auc = "macro",
                                           calibrators = NULL,
                                           resolved_thresholds = NULL) {
  survival_metric_convention <- fastml_normalize_survival_convention(survival_metric_convention)
  # Load required packages
  required_pkgs <- c("yardstick", "parsnip", "tune", "workflows",
                     "dplyr", "rlang", "tibble")
  if (task == "survival") {
    required_pkgs <- c(required_pkgs, "survival")
  }
  for(pkg in required_pkgs){
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop(sprintf("The '%s' package is required but not installed.", pkg))
    }
  }

  # Determine engine names for each algorithm
  engine_names <- get_engine_names(models)
  # Initialize performance and predictions lists
  performance <- list()
  predictions_list <- list()

  reuse_prediction <- function(algo_name, engine_name) {
    if (is.null(precomputed_predictions)) {
      return(NULL)
    }
    entry <- precomputed_predictions[[algo_name]]
    if (is.null(entry)) {
      return(NULL)
    }
    if (is.list(entry) && !is.data.frame(entry)) {
      return(entry[[engine_name]])
    }
    if (is.data.frame(entry) && (is.null(engine_name) || is.na(engine_name))) {
      return(entry)
    }
    NULL
  }

  lookup_nested_entry <- function(container, algo_name, engine_name, leaf_predicate) {
    if (is.null(container) || !is.list(container)) {
      return(NULL)
    }
    entry <- container[[algo_name]]
    if (is.null(entry)) {
      return(NULL)
    }
    if (leaf_predicate(entry)) {
      return(entry)
    }
    if (is.list(entry) && !is.null(engine_name) && !is.na(engine_name)) {
      sub_entry <- entry[[engine_name]]
      if (!is.null(sub_entry) && leaf_predicate(sub_entry)) {
        return(sub_entry)
      }
    }
    NULL
  }

  # Iterate over the models object. Check if the model is nested (i.e. a list of engines)
  for (algo in names(models)) {
    performance[[algo]] <- list()
    predictions_list[[algo]] <- list()

    # If the model object has names, assume it is nested by engine.
    # But skip this for native survival models stored as lists.
    if (is.list(models[[algo]]) && !inherits(models[[algo]], "workflow") && !inherits(models[[algo]], "tune_results") && !inherits(models[[algo]], "fastml_native_survival")) {
      for (eng in names(models[[algo]])) {
        model_obj <- models[[algo]][[eng]]
        reused_preds <- reuse_prediction(algo, eng)
        cal_obj <- lookup_nested_entry(
          calibrators, algo, eng,
          function(x) inherits(x, "fastml_calibrator")
        )
        thr_obj <- lookup_nested_entry(
          resolved_thresholds, algo, eng,
          function(x) is.list(x) && "value" %in% names(x)
        )
        result <- process_model(model_obj,
                                model_id = paste(algo, eng, sep = "_"),
                                task = task,
                                test_data = test_data,
                                label = label,
                                event_class = event_class,
                                class_threshold = class_threshold,
                                start_col = start_col,
                                time_col = time_col,
                                status_col = status_col,
                                engine = eng,
                                train_data = train_data,
                                metric = metric,
                                summaryFunction = summaryFunction,
                                eval_times_user = eval_times,
                                bootstrap_ci = bootstrap_ci,
                                bootstrap_samples = bootstrap_samples,
                                bootstrap_seed = bootstrap_seed,
                                at_risk_threshold = at_risk_threshold,
                                survival_metric_convention = survival_metric_convention,
                                precomputed_predictions = reused_preds,
                                multiclass_auc = multiclass_auc,
                                calibrator = cal_obj,
                                resolved_threshold = thr_obj)
        if (!is.null(result)) {
          performance[[algo]][[eng]] <- result$performance
          predictions_list[[algo]][[eng]] <- result$predictions
        }
      }
    } else {
      # Otherwise, assume a single model (not nested)
      eng <- if (inherits(models[[algo]], "fastml_native_survival")) {
        models[[algo]]$engine
      } else if (!is.null(engine_names[[algo]])) {
        engine_names[[algo]][1]
      } else if (inherits(models[[algo]], "workflow")) {
        workflows::extract_fit_parsnip(models[[algo]])$spec$engine
      } else {
        NA
      }
      reused_preds <- reuse_prediction(algo, eng)
      cal_obj <- lookup_nested_entry(
        calibrators, algo, eng,
        function(x) inherits(x, "fastml_calibrator")
      )
      thr_obj <- lookup_nested_entry(
        resolved_thresholds, algo, eng,
        function(x) is.list(x) && "value" %in% names(x)
      )
      result <- process_model(model_obj = models[[algo]],
                              model_id = algo,
                              task = task,
                              test_data = test_data,
                              label = label,
                              start_col = start_col,
                              time_col = time_col,
                              status_col = status_col,
                              event_class = event_class,
                              class_threshold = class_threshold,
                              engine = eng,
                              train_data = train_data,
                              metric = metric,
                              summaryFunction = summaryFunction,
                              eval_times_user = eval_times,
                              bootstrap_ci = bootstrap_ci,
                              bootstrap_samples = bootstrap_samples,
                              bootstrap_seed = bootstrap_seed,
                              at_risk_threshold = at_risk_threshold,
                              survival_metric_convention = survival_metric_convention,
                              precomputed_predictions = reused_preds,
                              multiclass_auc = multiclass_auc,
                              calibrator = cal_obj,
                              resolved_threshold = thr_obj)



      if (!is.null(result)) {
        performance[[algo]] <- result$performance
        predictions_list[[algo]] <- result$predictions
      }
    }
  }

  unwrap_single_engine <- function(entry, algo_name) {
    orig_entry <- models[[algo_name]]
    was_multi_engine <- is.list(orig_entry) &&
      !inherits(orig_entry, c("workflow", "tune_results", "fastml_native_survival")) &&
      length(orig_entry) > 1L
    if (!was_multi_engine && is.list(entry) && !inherits(entry, "data.frame") && length(entry) == 1L) {
      single <- entry[[1]]
      if (inherits(single, "data.frame")) {
        return(single)
      }
    }
    entry
  }

  performance <- stats::setNames(
    lapply(names(performance), function(alg) unwrap_single_engine(performance[[alg]], alg)),
    names(performance)
  )
  predictions_list <- stats::setNames(
    lapply(names(predictions_list), function(alg) unwrap_single_engine(predictions_list[[alg]], alg)),
    names(predictions_list)
  )

  list(performance = performance, predictions = predictions_list)
}

evaluate_models <- function(models,
                            train_data,
                            test_data,
                            label,
                            start_col = NULL,
                            time_col = NULL,
                            status_col = NULL,
                            task,
                            metric = NULL,
                            event_class,
                            class_threshold = 0.5,
                            eval_times = NULL,
                            bootstrap_ci = TRUE,
                            bootstrap_samples = 500,
                            bootstrap_seed = 1234,
                            at_risk_threshold = 0.1,
                            survival_metric_convention = "fastml",
                            precomputed_predictions = NULL,
                            summaryFunction = NULL,
                            multiclass_auc = "macro",
                            calibrators = NULL,
                            resolved_thresholds = NULL) {
  fastml_compute_holdout_results(
    models = models,
    train_data = train_data,
    test_data = test_data,
    label = label,
    start_col = start_col,
    time_col = time_col,
    status_col = status_col,
    task = task,
    metric = metric,
    event_class = event_class,
    class_threshold = class_threshold,
    eval_times = eval_times,
    bootstrap_ci = bootstrap_ci,
    bootstrap_samples = bootstrap_samples,
    bootstrap_seed = bootstrap_seed,
    at_risk_threshold = at_risk_threshold,
    survival_metric_convention = survival_metric_convention,
    precomputed_predictions = precomputed_predictions,
    summaryFunction = summaryFunction,
    multiclass_auc = multiclass_auc,
    calibrators = calibrators,
    resolved_thresholds = resolved_thresholds
  )
}
