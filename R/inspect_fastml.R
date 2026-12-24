#' Re-exported tidymodels collection generics
#'
#' These generics are re-exported from \pkg{tune}
#' (\code{\link[tune:collect_metrics]{tune::collect_metrics}} and
#' \code{\link[tune:collect_predictions]{tune::collect_predictions}}) so that
#' \code{\link{collect_metrics.fastml}} and \code{\link{collect_predictions.fastml}}
#' work seamlessly whether or not \pkg{tune} or \pkg{tidymodels} is attached.
#'
#' @usage NULL
#' @importFrom tune collect_metrics
#' @export
#' @name fastml-reexports
#' @rdname fastml-reexports
#' @keywords internal
tune::collect_metrics

#' @usage NULL
#' @importFrom tune collect_predictions
#' @export
#' @rdname fastml-reexports
tune::collect_predictions

# Internal helpers for parsing and normalizing fastml model keys ------------

fastml_split_model_name <- function(model_names) {
  model_names <- as.character(model_names)
  has_eng <- grepl(" \\([^()]+\\)$", model_names)
  algorithm <- ifelse(
    has_eng,
    sub(" \\([^()]+\\)$", "", model_names),
    model_names
  )
  engine <- ifelse(
    has_eng,
    sub("^.* \\(([^()]+)\\)$", "\\1", model_names),
    NA_character_
  )
  list(algorithm = algorithm, engine = engine)
}

fastml_display_algo_name <- function(algo, task) {
  if (identical(task, "survival")) {
    if (algo %in% c("xgboost", "xgboost_aft")) return("xgboost (AFT)")
    if (algo %in% c("rand_forest", "rand_forest_survival")) return("rand_forest (censored)")
  }
  algo
}

fastml_metric_lower_is_better <- function(metric_name) {
  if (is.null(metric_name) || length(metric_name) == 0L || is.na(metric_name)) {
    return(FALSE)
  }
  metric_name <- as.character(metric_name)[1]
  direction <- tryCatch({
    if (requireNamespace("yardstick", quietly = TRUE) &&
        exists(metric_name, envir = asNamespace("yardstick"), inherits = FALSE)) {
      attr(get(metric_name, envir = asNamespace("yardstick")), "direction", exact = TRUE)
    } else {
      NA_character_
    }
  }, error = function(e) NA_character_)

  if (!is.null(direction) && length(direction) == 1L && !is.na(direction)) {
    return(identical(direction, "minimize"))
  }
  lower_metrics <- c("rmse", "mae", "ibs", "logloss", "mse", "brier_score", "ece")
  metric_name %in% lower_metrics ||
    grepl("^brier_t", metric_name) ||
    grepl("brier", metric_name, fixed = TRUE)
}

fastml_normalize_named_entries <- function(container, engine_names, task) {
  out <- list()
  if (is.null(container) || length(container) == 0L) {
    return(out)
  }
  for (alg in names(container)) {
    entry <- container[[alg]]
    if (is.null(entry)) next
    if (is.list(entry) && !inherits(entry, "data.frame")) {
      for (eng in names(entry)) {
        sub_df <- entry[[eng]]
        if (is.data.frame(sub_df)) {
          nm <- paste0(fastml_display_algo_name(alg, task), " (", eng, ")")
          out[[nm]] <- sub_df
        }
      }
    } else if (inherits(entry, "data.frame")) {
      eng_cand <- tryCatch(engine_names[[alg]], error = function(e) NULL)
      eng <- if (!is.null(eng_cand) && length(eng_cand) >= 1L && !is.na(eng_cand[1])) {
        eng_cand[1]
      } else {
        tryCatch(get_default_engine(alg, task), error = function(e) "unknown")
      }
      nm <- paste0(fastml_display_algo_name(alg, task), " (", eng, ")")
      out[[nm]] <- entry
    }
  }
  out
}

fastml_filter_model_names <- function(available, requested, best_names = character()) {
  if (is.null(requested) || length(requested) == 0L) {
    return(available)
  }
  requested <- as.character(requested)
  parts <- fastml_split_model_name(available)
  selected <- character(0)
  missing_req <- character(0)

  for (req in requested) {
    if (identical(req, "best")) {
      selected <- c(selected, intersect(best_names, available))
      next
    }
    if (req %in% available) {
      selected <- c(selected, req)
      next
    }
    # Match by base algorithm name (including survival aliases)
    base_hits <- available[parts$algorithm == req]
    if (length(base_hits) == 0L) {
      alt_req <- if (req %in% c("xgboost_aft", "xgboost")) {
        "xgboost (AFT)"
      } else if (req %in% c("rand_forest_survival", "rand_forest")) {
        "rand_forest (censored)"
      } else {
        NULL
      }
      if (!is.null(alt_req)) {
        base_hits <- available[parts$algorithm == alt_req]
      }
    }
    if (length(base_hits) > 0L) {
      selected <- c(selected, base_hits)
    } else {
      missing_req <- c(missing_req, req)
    }
  }

  if (length(missing_req) > 0L) {
    stop(
      sprintf(
        "Requested model(s) not found in fastml object: %s. Available: %s.",
        paste(unique(missing_req), collapse = ", "),
        paste(available, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  unique(selected)
}

fastml_best_model_keys <- function(object) {
  if (!is.null(object$best_model) && !is.null(names(object$best_model))) {
    return(names(object$best_model))
  }
  if (!is.null(object$best_model_name) && !is.null(names(object$best_model_name))) {
    return(paste0(names(object$best_model_name), " (", as.character(object$best_model_name), ")"))
  }
  character(0)
}

#' Print Method for \code{fastml} Objects
#'
#' Displays a concise overview of a fitted \code{fastml} workflow, including the
#' task, data split sizes, resampling design, probability calibration and
#' threshold configuration (when active), trained models, and primary selection
#' and holdout metrics for the best model.
#'
#' @param x A fitted \code{fastml} object returned by \code{\link{fastml}}.
#' @param ... Additional arguments (currently unused).
#'
#' @return Invisibly returns \code{x}.
#'
#' @examples
#' iris_bin <- iris[iris$Species != "setosa", ]
#' iris_bin$Species <- factor(iris_bin$Species)
#' fit <- fastml(
#'   data = iris_bin,
#'   label = "Species",
#'   algorithms = "logistic_reg",
#'   resampling_method = "cv",
#'   folds = 3,
#'   seed = 42
#' )
#' print(fit)
#'
#' @method print fastml
#' @export
print.fastml <- function(x, ...) {
  if (!inherits(x, "fastml")) {
    stop("The input must be a 'fastml' object.", call. = FALSE)
  }

  task_label <- x$task %||% "unknown"
  if (identical(task_label, "classification")) {
    n_cls <- if (!is.null(x$raw_train_data) && !is.null(x$label) && x$label %in% names(x$raw_train_data)) {
      length(levels(as.factor(x$raw_train_data[[x$label]])))
    } else {
      NA_integer_
    }
    if (identical(n_cls, 2L)) {
      pos_str <- if (!is.null(x$positive_class)) sprintf("; positive class: '%s'", x$positive_class) else ""
      task_label <- paste0("classification (binary", pos_str, ")")
    } else if (is.finite(n_cls) && n_cls > 2L) {
      task_label <- sprintf("classification (%d classes)", n_cls)
    }
  }

  n_train <- if (is.data.frame(x$raw_train_data)) nrow(x$raw_train_data) else NA_integer_
  n_test <- if (is.data.frame(x$raw_test_data)) nrow(x$raw_test_data) else NA_integer_
  resamp_desc <- fastml_describe_resampling(x$resampling_plan)
  sel_src <- if (!is.null(x$selection$source)) x$selection$source else "none"
  primary_metric <- x$metric %||% NA_character_

  model_names <- names(x$models)
  best_keys <- fastml_best_model_keys(x)
  n_mod <- length(model_names)

  cat("fastml object\n")
  cat("  Task:        ", task_label, "\n", sep = "")
  if (is.finite(n_train) && is.finite(n_test)) {
    cat(sprintf("  Data:        %d train / %d test rows\n", n_train, n_test))
  }
  cat("  Resampling:  ", resamp_desc, "\n", sep = "")

  cal_method <- x$calibrate_probs %||% "none"
  n_cal <- if (!is.null(x$calibrators) && is.list(x$calibrators)) length(x$calibrators) else 0L
  cal_active <- !identical(cal_method, "none") && n_cal > 0L
  if (!identical(cal_method, "none")) {
    if (n_cal == 0L) {
      cat(sprintf("  Calibration: %s (inactive; no probability calibrators fitted)\n", cal_method))
    } else if (n_mod > 0L && n_cal < n_mod) {
      cat(sprintf("  Calibration: %s (out-of-fold; %d/%d models)\n", cal_method, n_cal, n_mod))
    } else {
      cat(sprintf("  Calibration: %s (out-of-fold)\n", cal_method))
    }
  }

  if (identical(x$task, "classification") && !is.null(x$class_thresholds) && length(best_keys) > 0L) {
    best_thr <- x$class_thresholds[[best_keys[1]]]
    if (!is.null(best_thr) && is.finite(best_thr$value)) {
      show_thr <- !identical(best_thr$source, "fixed") || abs(best_thr$value - 0.5) > 1e-12
      if (isTRUE(show_thr)) {
        src_txt <- if (identical(best_thr$source, "oof")) {
          sprintf("OOF %s", best_thr$metric)
        } else if (identical(best_thr$source, "in_sample")) {
          sprintf("in-sample %s", best_thr$metric)
        } else {
          "fixed"
        }
        tie_suffix <- if (length(best_keys) > 1L) sprintf(" [%s]", best_keys[1]) else ""
        cat(sprintf("  Threshold:   %.4f (%s)%s\n", best_thr$value, src_txt, tie_suffix))
      }
    }
  }

  preview_mods <- if (n_mod <= 5L) {
    paste(model_names, collapse = ", ")
  } else {
    paste0(paste(model_names[1:4], collapse = ", "), sprintf(", ... (+%d more)", n_mod - 4L))
  }
  cat(sprintf("  Models:      %d trained (%s)\n", n_mod, preview_mods))

  if (!identical(sel_src, "none") && !is.na(primary_metric)) {
    cat(sprintf("  Selection:   %s by %s\n", sel_src, primary_metric))
  } else if (!is.na(primary_metric)) {
    cat(sprintf("  Metric:      %s (no resampling selection)\n", primary_metric))
  }

  if (length(best_keys) > 0L) {
    if (length(best_keys) > 1L) {
      cat("  Best models: ", paste(best_keys, collapse = ", "), " (tied)\n", sep = "")
    } else {
      cat("  Best model:  ", best_keys[1], "\n", sep = "")
    }
    best_primary <- best_keys[1]

    metric_lbl_cv <- paste0("CV ", primary_metric, ":")
    metric_lbl_ho <- paste0("Holdout ", primary_metric, ":")
    lbl_w <- max(nchar(metric_lbl_cv), nchar(metric_lbl_ho)) + 1L
    tie_note <- if (length(best_keys) > 1L) sprintf(" [%s]", best_primary) else ""
    cal_cv_note <- if (cal_active) " [pre-calibration]" else ""
    cal_ho_note <- if (cal_active) " [calibrated]" else ""

    # Show CV metric if available
    if (!identical(sel_src, "none") && !is.na(primary_metric)) {
      cv_tbl <- tryCatch(
        collect_metrics(x, source = "cv", models = best_primary, metrics = primary_metric),
        error = function(e) NULL
      )
      if (!is.null(cv_tbl) && nrow(cv_tbl) > 0L && is.finite(cv_tbl$.estimate[1])) {
        sd_val <- cv_tbl$std_dev[1]
        if (is.finite(sd_val)) {
          cat(sprintf("               %-*s %.4f (SD %.4f)%s%s\n",
                      lbl_w, metric_lbl_cv, cv_tbl$.estimate[1], sd_val, cal_cv_note, tie_note))
        } else {
          cat(sprintf("               %-*s %.4f%s%s\n",
                      lbl_w, metric_lbl_cv, cv_tbl$.estimate[1], cal_cv_note, tie_note))
        }
      }
    }

    # Show Holdout metric
    if (!is.na(primary_metric)) {
      ho_tbl <- tryCatch(
        collect_metrics(x, source = "holdout", models = best_primary, metrics = primary_metric),
        error = function(e) NULL
      )
      if (!is.null(ho_tbl) && nrow(ho_tbl) > 0L && is.finite(ho_tbl$.estimate[1])) {
        cat(sprintf("               %-*s %.4f%s%s\n",
                    lbl_w, metric_lbl_ho, ho_tbl$.estimate[1], cal_ho_note, tie_note))
      }
    }
  }

  cat("\nUse summary(x) for tables, collect_metrics(x) for tidy metrics, or compare_models(x) for fold comparisons.\n")
  invisible(x)
}

#' Collect Tidy Performance Metrics from a \code{fastml} Object
#'
#' Extracts holdout, aggregated cross-validation, or fold-level performance
#' metrics from a fitted \code{fastml} object as a consistent tibble across
#' single-engine and multi-engine fits.
#'
#' @param x A fitted \code{fastml} object returned by \code{\link{fastml}}.
#' @param source Character string specifying which metrics to extract:
#'   \describe{
#'     \item{\code{"holdout"}}{(Default) Final holdout test-set metrics.}
#'     \item{\code{"cv"}}{Aggregated cross-validation (or outer nested-CV) mean,
#'       standard deviation, and standard error across folds.}
#'     \item{\code{"folds"}}{Per-fold resampling (or outer nested-CV) metrics.}
#'   }
#' @param models Optional character vector of model names to retain. Accepts
#'   full \code{"algorithm (engine)"} keys, base algorithm names, or
#'   \code{"best"}. Default \code{NULL} returns all trained models.
#' @param metrics Optional character vector of metric names (e.g.,
#'   \code{c("roc_auc", "brier_score")}) to retain. Default \code{NULL} returns
#'   all computed metrics.
#' @param ... Additional arguments (currently unused).
#'
#' @return A \code{\link[tibble]{tibble}} containing standardized model
#'   identifiers (\code{model}, \code{algorithm}, \code{engine}, \code{is_best})
#'   and performance metric columns. When \code{calibrate_probs} is enabled,
#'   \code{source = "holdout"} reflects calibrated holdout probabilities whereas
#'   \code{source = "cv"} and \code{source = "folds"} reflect pre-calibration
#'   out-of-fold metrics.
#'
#' @examples
#' fit <- fastml(
#'   data = mtcars,
#'   label = "mpg",
#'   algorithms = "linear_reg",
#'   resampling_method = "cv",
#'   folds = 3,
#'   seed = 42
#' )
#' collect_metrics(fit, source = "holdout")
#' collect_metrics(fit, source = "cv")
#'
#' @method collect_metrics fastml
#' @export
collect_metrics.fastml <- function(x,
                                   source = c("holdout", "cv", "folds"),
                                   models = NULL,
                                   metrics = NULL,
                                   ...) {
  if (!inherits(x, "fastml")) {
    stop("The input must be a 'fastml' object.", call. = FALSE)
  }
  source <- match.arg(source)
  best_keys <- fastml_best_model_keys(x)

  if (identical(source, "holdout")) {
    perf_map <- fastml_normalize_named_entries(x$performance, x$engine_names, x$task)
    if (length(perf_map) == 0L) {
      stop("No holdout performance metrics found in fastml object.", call. = FALSE)
    }
    keep_names <- fastml_filter_model_names(names(perf_map), models, best_keys)
    rows <- lapply(keep_names, function(nm) {
      df <- tibble::as_tibble(perf_map[[nm]])
      parts <- fastml_split_model_name(nm)
      if (!(".estimator" %in% names(df))) df$.estimator <- NA_character_
      if (!(".lower" %in% names(df))) df$.lower <- NA_real_
      if (!(".upper" %in% names(df))) df$.upper <- NA_real_
      if (!(".n_boot" %in% names(df))) df$.n_boot <- 0L
      tibble::tibble(
        model = nm,
        algorithm = parts$algorithm,
        engine = parts$engine,
        .metric = as.character(df$.metric),
        .estimator = as.character(df$.estimator),
        .estimate = as.numeric(df$.estimate),
        .lower = as.numeric(df$.lower),
        .upper = as.numeric(df$.upper),
        .n_boot = as.integer(df$.n_boot),
        is_best = nm %in% best_keys
      )
    })
    out <- dplyr::bind_rows(rows)
  } else if (identical(source, "cv")) {
    cv_map <- list()
    if (!is.null(x$resampling_results) && length(x$resampling_results) > 0L) {
      for (nm in names(x$resampling_results)) {
        entry <- x$resampling_results[[nm]]
        if (is.list(entry) && !is.data.frame(entry) && is.data.frame(entry$aggregated)) {
          cv_map[[nm]] <- entry$aggregated
        }
      }
    } else if (!is.null(x$nested_cv) && length(x$nested_cv) > 0L) {
      for (nm in names(x$nested_cv)) {
        entry <- x$nested_cv[[nm]]
        if (is.list(entry) && is.data.frame(entry$outer_performance) && nrow(entry$outer_performance) > 0L) {
          agg <- fastml_aggregate_resample_metrics(entry$outer_performance, x$task)
          if (is.data.frame(agg) && nrow(agg) > 0L) {
            cv_map[[nm]] <- agg
          }
        }
      }
    }
    if (length(cv_map) == 0L) {
      stop(
        "No cross-validation metrics are available. Enable resampling (e.g., resampling_method = \"cv\") when calling fastml().",
        call. = FALSE
      )
    }
    keep_names <- fastml_filter_model_names(names(cv_map), models, best_keys)
    rows <- lapply(keep_names, function(nm) {
      df <- tibble::as_tibble(cv_map[[nm]])
      parts <- fastml_split_model_name(nm)
      if (!(".estimator" %in% names(df))) df$.estimator <- NA_character_
      if (!("std_dev" %in% names(df))) df$std_dev <- NA_real_
      if (!("std_err" %in% names(df))) df$std_err <- NA_real_
      if (!("n" %in% names(df))) df$n <- NA_integer_
      tibble::tibble(
        model = nm,
        algorithm = parts$algorithm,
        engine = parts$engine,
        .metric = as.character(df$.metric),
        .estimator = as.character(df$.estimator),
        .estimate = as.numeric(df$.estimate),
        std_dev = as.numeric(df$std_dev),
        std_err = as.numeric(df$std_err),
        n = as.integer(df$n),
        is_best = nm %in% best_keys
      )
    })
    out <- dplyr::bind_rows(rows)
  } else {
    # source == "folds"
    fold_map <- list()
    if (!is.null(x$resampling_results) && length(x$resampling_results) > 0L) {
      for (nm in names(x$resampling_results)) {
        entry <- x$resampling_results[[nm]]
        if (is.list(entry) && !is.data.frame(entry) && is.data.frame(entry$folds) && nrow(entry$folds) > 0L) {
          fold_map[[nm]] <- entry$folds
        }
      }
    } else if (!is.null(x$nested_cv) && length(x$nested_cv) > 0L) {
      for (nm in names(x$nested_cv)) {
        entry <- x$nested_cv[[nm]]
        if (is.list(entry) && is.data.frame(entry$outer_performance) && nrow(entry$outer_performance) > 0L) {
          df_nested <- entry$outer_performance
          if ("outer_id" %in% names(df_nested) && !("fold" %in% names(df_nested))) {
            df_nested$fold <- as.character(df_nested$outer_id)
          }
          fold_map[[nm]] <- df_nested
        }
      }
    }
    if (length(fold_map) == 0L) {
      stop(
        "No fold-level resampling metrics are available. Enable resampling (e.g., resampling_method = \"cv\") when calling fastml().",
        call. = FALSE
      )
    }
    keep_names <- fastml_filter_model_names(names(fold_map), models, best_keys)
    rows <- lapply(keep_names, function(nm) {
      df <- tibble::as_tibble(fold_map[[nm]])
      parts <- fastml_split_model_name(nm)
      if (!(".estimator" %in% names(df))) df$.estimator <- NA_character_
      if (!("fold" %in% names(df))) df$fold <- NA_character_
      res_tbl <- tibble::tibble(
        model = nm,
        algorithm = parts$algorithm,
        engine = parts$engine,
        fold = as.character(df$fold),
        .metric = as.character(df$.metric),
        .estimator = as.character(df$.estimator),
        .estimate = as.numeric(df$.estimate)
      )
      if (".n" %in% names(df)) {
        res_tbl$.n <- as.integer(df$.n)
      }
      res_tbl$is_best <- nm %in% best_keys
      res_tbl
    })
    out <- dplyr::bind_rows(rows)
  }

  if (!is.null(metrics)) {
    metrics <- as.character(metrics)
    out <- out[out$.metric %in% metrics, , drop = FALSE]
  }
  tibble::as_tibble(out)
}

#' Collect Tidy Predictions from a \code{fastml} Object
#'
#' Extracts holdout test-set predictions or out-of-fold (OOF) resampling
#' predictions from a fitted \code{fastml} object as a consistent tibble.
#'
#' @param x A fitted \code{fastml} object returned by \code{\link{fastml}}.
#' @param source Character string specifying which predictions to extract:
#'   \describe{
#'     \item{\code{"holdout"}}{(Default) Holdout test-set predictions.}
#'     \item{\code{"oof"}}{Out-of-fold assessment predictions gathered across
#'       resampling splits (or outer nested-CV splits).}
#'   }
#' @param models Optional character vector of model names to retain. Accepts
#'   full \code{"algorithm (engine)"} keys, base algorithm names, or
#'   \code{"best"}. Default \code{NULL} returns all trained models.
#' @param ... Additional arguments (currently unused).
#'
#' @return A \code{\link[tibble]{tibble}} containing \code{model},
#'   \code{algorithm}, \code{engine}, and the corresponding prediction columns
#'   (including \code{.fold} and \code{.row_id} when \code{source = "oof"}).
#'   When \code{calibrate_probs} is enabled, \code{source = "holdout"} contains
#'   post-calibration holdout predictions whereas \code{source = "oof"} contains
#'   the raw out-of-fold probabilities used to fit the calibrator.
#'
#' @examples
#' iris_bin <- iris[iris$Species != "setosa", ]
#' iris_bin$Species <- factor(iris_bin$Species)
#' fit <- fastml(
#'   data = iris_bin,
#'   label = "Species",
#'   algorithms = "logistic_reg",
#'   resampling_method = "cv",
#'   folds = 3,
#'   seed = 42
#' )
#' head(collect_predictions(fit, source = "oof"))
#'
#' @method collect_predictions fastml
#' @export
collect_predictions.fastml <- function(x,
                                       source = c("holdout", "oof"),
                                       models = NULL,
                                       ...) {
  if (!inherits(x, "fastml")) {
    stop("The input must be a 'fastml' object.", call. = FALSE)
  }
  source <- match.arg(source)
  best_keys <- fastml_best_model_keys(x)

  if (identical(source, "holdout")) {
    pred_map <- fastml_normalize_named_entries(x$predictions, x$engine_names, x$task)
    if (length(pred_map) == 0L) {
      stop("No holdout predictions found in fastml object.", call. = FALSE)
    }
  } else {
    pred_map <- x$oof_predictions
    if (is.null(pred_map) || length(pred_map) == 0L) {
      stop(
        "No out-of-fold predictions are available. Enable resampling (e.g., resampling_method = \"cv\") when calling fastml().",
        call. = FALSE
      )
    }
  }

  keep_names <- fastml_filter_model_names(names(pred_map), models, best_keys)
  rows <- lapply(keep_names, function(nm) {
    df <- tibble::as_tibble(pred_map[[nm]])
    parts <- fastml_split_model_name(nm)
    meta <- tibble::tibble(
      model = rep(nm, nrow(df)),
      algorithm = rep(parts$algorithm, nrow(df)),
      engine = rep(parts$engine, nrow(df))
    )
    dplyr::bind_cols(meta, df)
  })
  tibble::as_tibble(dplyr::bind_rows(rows))
}
