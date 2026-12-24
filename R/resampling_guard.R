#' Guarded Resampling Utilities
#'
#' Internal helpers that enforce the Guarded Resampling Principle by
#' fitting preprocessing pipelines independently within each resampling
#' split. These functions are not exported.
#' @param indices Numeric vector of row indices for a resample split.
#' @param label Character string used to identify the index source in errors.
#'
#' @importFrom dplyr bind_rows group_by summarise mutate rename ungroup n
#' @importFrom tibble as_tibble
#' @importFrom rsample analysis assessment
fastml_guard_validate_indices <- function(indices, label) {
  if (!is.atomic(indices) || length(dim(indices)) > 0) {
    stop(sprintf("Guarded resampling requires '%s' to be a vector of indices.", label))
  }
  if (!is.numeric(indices)) {
    stop(sprintf("Guarded resampling requires '%s' to be numeric indices.", label))
  }
  if (length(indices) == 0) {
    stop(sprintf("Guarded resampling requires '%s' to contain at least one index.", label))
  }
  if (anyNA(indices)) {
    stop(sprintf("Guarded resampling requires '%s' to contain no missing values.", label))
  }
  if (any(indices < 1)) {
    stop(sprintf("Guarded resampling requires '%s' to contain positive indices.", label))
  }
  if (any(indices != floor(indices))) {
    stop(sprintf("Guarded resampling requires '%s' to contain integer indices.", label))
  }
  as.integer(indices)
}

fastml_guard_index_candidates <- function() {
  c("in_id", "analysis_id", "analysis_ids", "analysis_index", "analysis_indices", "analysis")
}

fastml_guard_split_index_candidates <- function(split) {
  candidates <- fastml_guard_index_candidates()
  valid <- character(0)
  for (candidate in candidates) {
    value <- split[[candidate]]
    if (is.null(value)) {
      next
    }
    if (!is.atomic(value) || length(dim(value)) > 0 || !is.numeric(value)) {
      next
    }
    ok <- tryCatch({
      fastml_guard_validate_indices(value, candidate)
      TRUE
    }, error = function(e) FALSE)
    if (ok) {
      valid <- c(valid, candidate)
    }
  }
  valid
}

fastml_guard_select_index_name <- function(splits) {
  candidates <- fastml_guard_index_candidates()
  valid_names <- lapply(splits, fastml_guard_split_index_candidates)
  has_valid <- vapply(valid_names, length, integer(1)) > 0
  if (!all(has_valid)) {
    stop(
      "Guarded resampling requires split index information (e.g., `in_id`) for every resample."
    )
  }
  common <- Reduce(intersect, valid_names)
  if (length(common) == 0) {
    stop(
      "Guarded resampling requires a consistent index field (e.g., `in_id`) across resamples."
    )
  }
  for (candidate in candidates) {
    if (candidate %in% common) {
      return(candidate)
    }
  }
  common[[1]]
}

fastml_guard_extract_in_id <- function(split, index_name = NULL) {
  if (!is.null(index_name)) {
    value <- split[[index_name]]
    if (is.null(value)) {
      stop(
        sprintf(
          "Guarded resampling requires '%s' index information for every resample.",
          index_name
        )
      )
    }
    return(fastml_guard_validate_indices(value, index_name))
  }
  candidates <- fastml_guard_index_candidates()
  for (candidate in candidates) {
    value <- split[[candidate]]
    if (is.null(value)) {
      next
    }
    if (!is.atomic(value) || length(dim(value)) > 0 || !is.numeric(value)) {
      next
    }
    return(fastml_guard_validate_indices(value, candidate))
  }
  NULL
}

fastml_guard_is_bootstrap_split <- function(split) {
  inherits(split, "boot_split")
}

fastml_guard_is_bootstrap_resamples <- function(resamples, plan = NULL) {
  if (!is.null(plan)) {
    method <- fastml_resample_method(plan)
    if (!is.null(method)) {
      method <- tolower(as.character(method))
      if (!is.na(method) && method %in% c("boot", "bootstrap", "bootstraps")) {
        return(TRUE)
      }
    }
  }
  if (!is.null(resamples) && inherits(resamples, "bootstraps")) {
    return(TRUE)
  }
  FALSE
}

fastml_guard_detect_full_analysis <- function(in_id, total_rows, is_bootstrap = FALSE) {
  if (is_bootstrap) {
    return(FALSE)
  }
  if (length(in_id) < total_rows) {
    return(FALSE)
  }
  sorted_unique <- sort(unique(in_id))
  if (length(sorted_unique) != total_rows) {
    return(FALSE)
  }
  all(sorted_unique == seq_len(total_rows))
}

fastml_guarded_resample_fit <- function(workflow_spec = NULL,
                                        resamples,
                                        original_train_rows,
                                        task,
                                        label,
                                        metric,
                                        event_class,
                                        class_threshold = 0.5,
                                        engine,
                                        start_col = NULL,
                                        time_col = NULL,
                                        status_col = NULL,
                                        eval_times = NULL,
                                        at_risk_threshold = 0.1,
                                        survival_metric_convention = "fastml",
                                        engine_args = list(),
                                        seed = NULL,
                                        summaryFunction = NULL,
                                        multiclass_auc = "macro",
                                        store_fold_models = FALSE,
                                        fit_fn = NULL,
                                        capture_oof = TRUE) {
  survival_metric_convention <- fastml_normalize_survival_convention(survival_metric_convention)
  plan <- NULL
  if (fastml_is_resample_plan(resamples)) {
    plan <- fastml_resample_validate(resamples)
    resamples <- fastml_resample_splits(plan)
  }

  if (!inherits(resamples, "rset")) {
    stop("'resamples' must be an 'rset' object for guarded resampling.")
  }

  splits <- resamples$splits
  if (length(splits) == 0) {
    return(NULL)
  }

  index_name <- fastml_guard_select_index_name(splits)
  bootstrap_resamples <- fastml_guard_is_bootstrap_resamples(resamples, plan)
  fold_labels <- fastml_extract_fold_labels(resamples, length(splits))

  thr_spec_guard <- if (identical(task, "classification")) {
    suppressWarnings(fastml_resolve_class_threshold_spec(class_threshold, metric))
  } else {
    list(mode = "model", metric = NULL, value = NA_real_)
  }
  use_lofo_threshold <- identical(task, "classification") &&
    identical(thr_spec_guard$mode, "tuned") &&
    length(splits) >= 2L
  fold_class_threshold <- if (use_lofo_threshold) 0.5 else class_threshold
  capture_preds_internal <- isTRUE(capture_oof) || use_lofo_threshold

  fold_metrics <- vector("list", length(splits))
  names(fold_metrics) <- as.character(seq_along(splits))
  fold_preds <- if (capture_preds_internal) vector("list", length(splits)) else NULL
  fold_models <- if (store_fold_models) vector("list", length(splits)) else NULL
  fold_train_data <- if (store_fold_models) vector("list", length(splits)) else NULL
  fold_errors <- character(0)

  for (i in seq_along(splits)) {
    split <- splits[[i]]

    in_id <- fastml_guard_extract_in_id(split, index_name = index_name)
    is_bootstrap_split <- bootstrap_resamples || fastml_guard_is_bootstrap_split(split)

    if (fastml_guard_detect_full_analysis(in_id, original_train_rows, is_bootstrap_split)) {
      stop(
        paste(
          "Detected preprocessing on the full training set during resampling.",
          "Each fold must train preprocessing exclusively on its analysis subset."
        )
      )
    }

    analysis_data <- rsample::analysis(split)
    assessment_data <- rsample::assessment(split)

    fold_seed <- fastml_tuning_seed(seed, offset = i)
    if (!is.null(fit_fn)) {
      fold_fit <- tryCatch(
        fastml_with_seed(fold_seed, function() {
          fit_fn(analysis_data, fold_seed)
        }),
        error = function(e) {
          msg <- conditionMessage(e)
          fold_errors <<- c(fold_errors, sprintf("%s: %s", fold_labels[[i]], msg))
          warning(
            sprintf("Fold '%s' failed during guarded native survival fit: %s", fold_labels[[i]], msg),
            call. = FALSE
          )
          NULL
        }
      )
      if (is.null(fold_fit)) {
        rm(analysis_data)
        rm(assessment_data)
        next
      }
    } else {
      fit_args <- list(object = workflow_spec, data = analysis_data)
      fold_fit <- fastml_with_seed(fold_seed, function() {
        if (!is.null(engine_args) && length(engine_args) > 0) {
          call_with_engine_params(parsnip::fit, fit_args, engine_args)
        } else {
          parsnip::fit(workflow_spec, data = analysis_data)
        }
      })
    }

    fold_result <- if (!is.null(fit_fn)) {
      tryCatch(
        process_model(
          model_obj = fold_fit,
          model_id = paste0("fold_", i),
          task = task,
          test_data = assessment_data,
          label = label,
          event_class = event_class,
          class_threshold = fold_class_threshold,
          start_col = start_col,
          time_col = time_col,
          status_col = status_col,
          engine = engine,
          train_data = analysis_data,
          metric = metric,
          eval_times_user = eval_times,
          bootstrap_ci = FALSE,
          bootstrap_samples = 0,
          bootstrap_seed = NULL,
          at_risk_threshold = at_risk_threshold,
          survival_metric_convention = survival_metric_convention,
          summaryFunction = summaryFunction,
          multiclass_auc = multiclass_auc
        ),
        error = function(e) {
          msg <- conditionMessage(e)
          fold_errors <<- c(fold_errors, sprintf("%s: %s", fold_labels[[i]], msg))
          warning(
            sprintf("Fold '%s' evaluation failed during guarded native survival resampling: %s", fold_labels[[i]], msg),
            call. = FALSE
          )
          NULL
        }
      )
    } else {
      process_model(
        model_obj = fold_fit,
        model_id = paste0("fold_", i),
        task = task,
        test_data = assessment_data,
        label = label,
        event_class = event_class,
        class_threshold = fold_class_threshold,
        start_col = start_col,
        time_col = time_col,
        status_col = status_col,
        engine = engine,
        train_data = analysis_data,
        metric = metric,
        eval_times_user = eval_times,
        bootstrap_ci = FALSE,
        bootstrap_samples = 0,
        bootstrap_seed = NULL,
        at_risk_threshold = at_risk_threshold,
        survival_metric_convention = survival_metric_convention,
        summaryFunction = summaryFunction,
        multiclass_auc = multiclass_auc
      )
    }

    if (!is.null(fold_result) && !is.null(fold_result$performance)) {
      fold_metrics[[i]] <- fold_result$performance
      if (capture_preds_internal && !is.null(fold_result$predictions)) {
        fold_preds[[i]] <- fastml_prepare_oof_slice(
          pred_df = fold_result$predictions,
          split = split,
          fold_label = fold_labels[[i]],
          task = task
        )
      }
      if (store_fold_models) {
        fold_models[[i]] <- fold_fit
        fold_train_data[[i]] <- analysis_data
      }
    }

    if (!store_fold_models || is.null(fold_result) || is.null(fold_result$performance)) {
      rm(fold_fit)
      rm(analysis_data)
    }
    rm(assessment_data)
    gc(verbose = FALSE)
  }

  valid_fold_idx <- !vapply(fold_metrics, is.null, logical(1))
  if (!any(valid_fold_idx)) {
    err_detail <- if (length(fold_errors) > 0) paste(fold_errors, collapse = "; ") else "no folds returned metrics"
    stop(sprintf("All resampling folds failed: %s", err_detail), call. = FALSE)
  }

  if (use_lofo_threshold && !is.null(fold_preds)) {
    lofo_res <- fastml_recompute_lofo_threshold_folds(
      fold_metrics = fold_metrics,
      fold_preds = fold_preds,
      threshold_metric = thr_spec_guard$metric,
      event_class = event_class,
      metric_name = metric,
      summaryFunction = summaryFunction
    )
    fold_metrics <- lofo_res$fold_metrics
    fold_preds <- lofo_res$fold_preds
  }

  fold_metrics <- fold_metrics[valid_fold_idx]

  fold_metrics_df <- dplyr::bind_rows(fold_metrics, .id = "fold")
  ci_cols <- c(".lower", ".upper", ".n_boot")
  keep_cols <- setdiff(names(fold_metrics_df), ci_cols)
  fold_metrics_df <- fold_metrics_df[, keep_cols, drop = FALSE]

  # Explicitly ungroup and convert to plain tibble to strip any lingering

  # grouping attributes that may have carried over from the fold processing
  fold_metrics_df <- dplyr::ungroup(fold_metrics_df)
  fold_metrics_df <- tibble::as_tibble(fold_metrics_df)

  if (identical(task, "survival")) {
    fold_metrics_df <- fold_metrics_df[, setdiff(names(fold_metrics_df), ".estimator"), drop = FALSE]
    aggregated <- fold_metrics_df %>%
      dplyr::group_by(.metric) %>%
      dplyr::summarise(
        mean_est = mean(.estimate, na.rm = TRUE),
        n_valid = sum(is.finite(.estimate)),
        sd_est = stats::sd(.estimate, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      dplyr::mutate(
        std_err = ifelse(n_valid > 0, sd_est / sqrt(n_valid), NA_real_)
      ) %>%
      dplyr::rename(
        .estimate = mean_est,
        n = n_valid,
        std_dev = sd_est
      )
  } else {
    if (!".estimator" %in% names(fold_metrics_df)) {
      fold_metrics_df$.estimator <- NA_character_
    }
    aggregated <- fold_metrics_df %>%
      dplyr::group_by(.metric, .estimator) %>%
      dplyr::summarise(
        mean_est = mean(.estimate, na.rm = TRUE),
        n_valid = sum(is.finite(.estimate)),
        sd_est = stats::sd(.estimate, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      dplyr::mutate(
        std_err = ifelse(n_valid > 0, sd_est / sqrt(n_valid), NA_real_)
      ) %>%
      dplyr::rename(
        .estimate = mean_est,
        n = n_valid,
        std_dev = sd_est
      )
  }

  oof_predictions <- NULL
  if (isTRUE(capture_oof) && !is.null(fold_preds)) {
    non_null_preds <- fold_preds[!vapply(fold_preds, is.null, logical(1))]
    if (length(non_null_preds) > 0) {
      oof_predictions <- tibble::as_tibble(dplyr::bind_rows(non_null_preds))
    }
  }

  result <- list(
    aggregated = aggregated,
    folds = fold_metrics_df,
    oof_predictions = oof_predictions
  )

  # Add fold models for stability analysis if requested
  if (store_fold_models && !is.null(fold_models)) {
    result$fold_models <- fold_models
    result$fold_train_data <- fold_train_data
  }

  if (!is.null(plan)) {
    result$metadata <- fastml_resample_metadata(plan)
  }

  result
}
