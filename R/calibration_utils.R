# Internal helpers for out-of-fold (OOF) probability calibration,
# OOF threshold optimization, cross-fitted leave-one-fold-out calibration and
# thresholding, and OOF prediction assembly.

fastml_normalize_calibrate_probs <- function(calibrate_probs) {
  if (is.null(calibrate_probs)) {
    return("none")
  }
  if (!is.character(calibrate_probs) || length(calibrate_probs) != 1L || is.na(calibrate_probs)) {
    stop(
      "'calibrate_probs' must be a single character string: one of \"none\", \"platt\", or \"isotonic\".",
      call. = FALSE
    )
  }
  val <- tolower(trimws(calibrate_probs))
  allowed <- c("none", "platt", "isotonic")
  if (!(val %in% allowed)) {
    stop(
      sprintf(
        "Invalid 'calibrate_probs' value '%s'. Choose one of: %s.",
        calibrate_probs,
        paste(allowed, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  val
}

fastml_resolve_class_threshold_spec <- function(class_threshold, metric_name = NULL) {
  if (is.null(class_threshold)) {
    return(list(mode = "model", metric = NULL, value = NA_real_))
  }
  if (is.numeric(class_threshold)) {
    if (length(class_threshold) != 1L || !is.finite(class_threshold)) {
      warning(
        "'class_threshold' must be a single finite number in [0, 1] or a supported method name; using model default predictions.",
        call. = FALSE
      )
      return(list(mode = "model", metric = NULL, value = NA_real_))
    }
    raw_val <- as.numeric(class_threshold)
    if (raw_val < 0 || raw_val > 1) {
      warning(
        sprintf("'class_threshold' value %g is outside [0, 1]; clamping to [0, 1].", raw_val),
        call. = FALSE
      )
    }
    return(list(
      mode = "fixed",
      metric = "fixed",
      value = min(max(raw_val, 0), 1)
    ))
  }
  if (!is.character(class_threshold) || length(class_threshold) != 1L || !nzchar(class_threshold)) {
    return(list(mode = "model", metric = NULL, value = NA_real_))
  }
  method <- tolower(trimws(class_threshold))
  if (method %in% c("f1", "f1_score", "f1-score")) {
    method <- "f_meas"
  }
  if (method %in% c("model", "none", "default")) {
    return(list(mode = "model", metric = NULL, value = NA_real_))
  }
  if (method == "auto") {
    threshold_metrics <- c("accuracy", "sens", "spec", "precision", "f_meas")
    if (!is.null(metric_name) && metric_name %in% threshold_metrics) {
      method <- metric_name
    } else {
      method <- "f_meas"
    }
  }
  if (method %in% c("accuracy", "sens", "spec", "precision", "f_meas", "youden")) {
    return(list(mode = "tuned", metric = method, value = NA_real_))
  }
  warning(
    sprintf("Unsupported class_threshold '%s'; using model default predictions.", class_threshold),
    call. = FALSE
  )
  list(mode = "model", metric = NULL, value = NA_real_)
}

fastml_compute_optimal_threshold <- function(truth_vec, prob_vec, positive_class, method) {
  if (is.null(positive_class) || is.na(positive_class)) {
    return(NA_real_)
  }
  valid <- is.finite(prob_vec) & !is.na(truth_vec)
  if (!any(valid)) {
    return(NA_real_)
  }
  truth_vec <- as.character(truth_vec[valid])
  prob_vec <- as.numeric(prob_vec[valid])
  if (length(unique(truth_vec)) < 2L) {
    return(NA_real_)
  }
  pos <- truth_vec == positive_class
  n_pos <- sum(pos)
  n_neg <- length(pos) - n_pos
  if (n_pos == 0L || n_neg == 0L) {
    return(NA_real_)
  }

  ord <- order(prob_vec, decreasing = TRUE)
  prob_sorted <- prob_vec[ord]
  pos_sorted <- pos[ord]
  rle_probs <- rle(prob_sorted)
  uniq_vals <- rle_probs$values
  idx_end <- cumsum(rle_probs$lengths)

  # Prepend the all-negative decision state (tp = 0, fp = 0) so metrics such as
  # accuracy or specificity can select predicting all negative when optimal.
  all_neg_thr <- if (uniq_vals[1L] < 1) {
    min(1, uniq_vals[1L] + min(1e-6, (1 - uniq_vals[1L]) / 2))
  } else {
    1 + 1e-6
  }
  m <- length(uniq_vals)
  # Use midpoints between consecutive unique probabilities for interior cutoffs
  # to maximize decision margin rather than sitting flush on an observed OOF value.
  interior_thrs <- if (m > 1L) {
    c((uniq_vals[-m] + uniq_vals[-1L]) / 2, uniq_vals[m])
  } else {
    uniq_vals
  }
  cand_thrs <- c(all_neg_thr, interior_thrs)

  tp <- c(0, cumsum(pos_sorted)[idx_end])
  fp <- c(0, cumsum(!pos_sorted)[idx_end])
  fn <- n_pos - tp
  tn <- n_neg - fp

  accuracy <- (tp + tn) / (n_pos + n_neg)
  sens <- ifelse((tp + fn) > 0, tp / (tp + fn), NA_real_)
  spec <- ifelse((tn + fp) > 0, tn / (tn + fp), NA_real_)
  precision <- ifelse((tp + fp) > 0, tp / (tp + fp), NA_real_)
  f_meas <- ifelse((precision + sens) > 0, 2 * precision * sens / (precision + sens), NA_real_)
  youden <- sens + spec - 1

  metric_vals <- switch(
    method,
    accuracy = accuracy,
    sens = sens,
    spec = spec,
    precision = precision,
    f_meas = f_meas,
    youden = youden,
    accuracy
  )
  if (!any(is.finite(metric_vals))) {
    return(NA_real_)
  }
  best_val <- max(metric_vals, na.rm = TRUE)
  best_idx <- which(is.finite(metric_vals) & abs(metric_vals - best_val) <= 1e-12)
  if (length(best_idx) > 1L) {
    best_idx <- best_idx[which.min(abs(cand_thrs[best_idx] - 0.5))]
  }
  min(max(as.numeric(cand_thrs[best_idx]), 0), 1)
}

fastml_extract_prob_columns <- function(df) {
  if (is.null(df) || !is.data.frame(df)) {
    return(character(0))
  }
  cand <- setdiff(names(df), c(".fold", ".row_id", "truth", "estimate", "model", "algorithm", "engine", ".pred_class"))
  if (length(cand) == 0L) {
    return(character(0))
  }
  cand <- cand[grepl("^\\.pred_", cand)]
  if (length(cand) == 0L) {
    return(character(0))
  }
  cand[vapply(df[cand], is.numeric, logical(1))]
}

fastml_fit_calibrator <- function(oof_df,
                                  method = c("platt", "isotonic"),
                                  event_class = "first",
                                  truth_levels = NULL,
                                  quiet = FALSE) {
  method <- match.arg(method)
  if (is.null(oof_df) || !is.data.frame(oof_df) || nrow(oof_df) == 0L || !("truth" %in% names(oof_df))) {
    return(NULL)
  }

  truth_vec <- oof_df$truth
  if (is.null(truth_levels) || length(truth_levels) == 0L) {
    truth_levels <- if (is.factor(truth_vec)) levels(truth_vec) else unique(as.character(truth_vec[!is.na(truth_vec)]))
  }
  if (length(truth_levels) != 2L) {
    return(NULL)
  }

  prob_cols <- fastml_extract_prob_columns(oof_df)
  if (length(prob_cols) < 2L) {
    if (!isTRUE(quiet)) {
      warning(
        sprintf("No probability predictions available to fit '%s' calibrator; leaving model uncalibrated.", method),
        call. = FALSE
      )
    }
    return(NULL)
  }

  prob_meta <- fastml_resolve_binary_prob_column(
    prob_cols = prob_cols,
    truth_levels = truth_levels,
    event_class = event_class
  )
  prob_col <- prob_meta$prob_col
  positive_class <- prob_meta$positive_class
  if (is.null(prob_col) || is.null(positive_class) || !(prob_col %in% names(oof_df))) {
    return(NULL)
  }
  negative_class <- setdiff(truth_levels, positive_class)[1]
  neg_prob_cols <- setdiff(prob_cols, prob_col)
  neg_prob_col <- if (length(neg_prob_cols) >= 1L) neg_prob_cols[1] else NULL

  p_raw <- as.numeric(oof_df[[prob_col]])
  truth_chr <- as.character(truth_vec)
  valid <- is.finite(p_raw) & !is.na(truth_chr)
  p_raw <- p_raw[valid]
  y <- as.integer(truth_chr[valid] == positive_class)

  if (length(y) < 4L || length(unique(y)) < 2L) {
    if (!isTRUE(quiet)) {
      warning(
        sprintf("Insufficient valid out-of-fold predictions (%d rows) to fit '%s' calibrator; leaving probabilities uncalibrated.",
                length(y), method),
        call. = FALSE
      )
    }
    return(NULL)
  }

  base_meta <- list(
    method = method,
    positive_class = positive_class,
    negative_class = negative_class,
    truth_levels = as.character(truth_levels),
    prob_col = prob_col,
    neg_prob_col = neg_prob_col,
    event_class = event_class,
    n_oof = length(y)
  )

  if (identical(method, "platt")) {
    eps <- 1e-6
    p_clip <- pmin(pmax(p_raw, eps), 1 - eps)
    logit_p <- stats::qlogis(p_clip)

    # Platt (1999) / Lin, Lin & Weng (2007) target smoothing prevents complete-
    # separation divergence while preserving the exact logistic calibration likelihood.
    n_pos <- sum(y == 1L)
    n_neg <- sum(y == 0L)
    t_pos <- (n_pos + 1) / (n_pos + 2)
    t_neg <- 1 / (n_neg + 2)
    y_smooth <- ifelse(y == 1L, t_pos, t_neg)

    if (stats::sd(logit_p) <= 1e-12) {
      base_rate <- mean(y_smooth)
      out <- c(
        base_meta,
        list(
          intercept = as.numeric(stats::qlogis(pmin(pmax(base_rate, eps), 1 - eps))),
          slope = 0,
          eps = eps
        )
      )
      class(out) <- "fastml_calibrator"
      return(out)
    }

    fit_df <- data.frame(y_smooth = y_smooth, logit_p = logit_p)
    fit <- tryCatch(
      suppressWarnings(stats::glm(y_smooth ~ logit_p, data = fit_df, family = stats::quasibinomial())),
      error = function(e) NULL
    )
    if (is.null(fit) || !isTRUE(fit$converged)) {
      if (!isTRUE(quiet)) {
        warning("Platt scaling did not converge on out-of-fold predictions; leaving probabilities uncalibrated.", call. = FALSE)
      }
      return(NULL)
    }
    coefs <- stats::coef(fit)
    if (length(coefs) != 2L || any(!is.finite(coefs))) {
      if (!isTRUE(quiet)) {
        warning("Platt scaling produced non-finite coefficients; leaving probabilities uncalibrated.", call. = FALSE)
      }
      return(NULL)
    }
    slope_val <- as.numeric(coefs[[2]])
    if (slope_val <= 0) {
      if (!isTRUE(quiet)) {
        warning(
          "Platt scaling estimated a non-positive slope on out-of-fold predictions; leaving probabilities uncalibrated to avoid inverting class rankings.",
          call. = FALSE
        )
      }
      return(NULL)
    }
    out <- c(
      base_meta,
      list(
        intercept = as.numeric(coefs[[1]]),
        slope = slope_val,
        eps = eps
      )
    )
    class(out) <- "fastml_calibrator"
    return(out)
  }

  # Isotonic regression via Pool Adjacent Violators Algorithm (PAVA)
  iso <- tryCatch(
    stats::isoreg(p_raw, y),
    error = function(e) NULL
  )
  if (is.null(iso)) {
    if (!isTRUE(quiet)) {
      warning("Isotonic calibration fit failed on out-of-fold predictions; leaving probabilities uncalibrated.", call. = FALSE)
    }
    return(NULL)
  }
  # stats::isoreg() sets iso$ord <- NULL whenever x is already strictly ascending
  # (iso$isOrd == TRUE); indexing iso$x[NULL] would silently produce numeric(0).
  x_sorted <- if (isTRUE(iso$isOrd) || is.null(iso$ord)) {
    as.numeric(iso$x)
  } else {
    as.numeric(iso$x[iso$ord])
  }
  y_fitted <- as.numeric(iso$yf)
  if (length(x_sorted) == 0L || length(x_sorted) != length(y_fitted)) {
    if (!isTRUE(quiet)) {
      warning("Isotonic calibration produced empty knots; leaving probabilities uncalibrated.", call. = FALSE)
    }
    return(NULL)
  }

  # Collapse duplicate x values preserving exact numeric coordinates
  rle_x <- rle(x_sorted)
  ends <- cumsum(rle_x$lengths)
  starts <- ends - rle_x$lengths + 1L
  knots_x <- rle_x$values
  knots_y <- vapply(
    seq_along(knots_x),
    function(k) mean(y_fitted[starts[k]:ends[k]]),
    numeric(1)
  )
  knots_y <- pmin(pmax(knots_y, 0), 1)
  if (length(knots_x) == 0L || any(!is.finite(knots_x)) || any(!is.finite(knots_y))) {
    if (!isTRUE(quiet)) {
      warning("Isotonic calibration produced non-finite knots; leaving probabilities uncalibrated.", call. = FALSE)
    }
    return(NULL)
  }

  out <- c(
    base_meta,
    list(
      x = knots_x,
      y = knots_y
    )
  )
  class(out) <- "fastml_calibrator"
  out
}

fastml_predict_calibrator_prob <- function(calibrator, p_raw) {
  if (is.null(calibrator) || !inherits(calibrator, "fastml_calibrator")) {
    return(as.numeric(p_raw))
  }
  p_num <- as.numeric(p_raw)
  out <- rep(NA_real_, length(p_num))
  ok <- is.finite(p_num)
  if (!any(ok)) {
    return(out)
  }
  p_ok <- p_num[ok]

  if (identical(calibrator$method, "platt")) {
    eps <- calibrator$eps %||% 1e-6
    p_clip <- pmin(pmax(p_ok, eps), 1 - eps)
    out[ok] <- stats::plogis(calibrator$intercept + calibrator$slope * stats::qlogis(p_clip))
  } else if (identical(calibrator$method, "isotonic")) {
    if (length(calibrator$x) == 0L || length(calibrator$y) == 0L) {
      out[ok] <- p_ok
    } else if (length(calibrator$x) == 1L) {
      out[ok] <- rep(calibrator$y[1L], length(p_ok))
    } else {
      out[ok] <- stats::approx(
        x = calibrator$x,
        y = calibrator$y,
        xout = p_ok,
        rule = 2,
        ties = mean
      )$y
    }
  } else {
    out[ok] <- p_ok
  }
  out[ok] <- pmin(pmax(out[ok], 0), 1)
  out
}

fastml_apply_calibrator <- function(calibrator, pred_df) {
  if (is.null(calibrator) || !inherits(calibrator, "fastml_calibrator") ||
      is.null(pred_df) || !is.data.frame(pred_df) || nrow(pred_df) == 0L) {
    return(pred_df)
  }

  prob_col <- calibrator$prob_col
  neg_prob_col <- calibrator$neg_prob_col

  if (is.null(prob_col) || !(prob_col %in% names(pred_df))) {
    prob_cols <- fastml_extract_prob_columns(pred_df)
    if (length(prob_cols) < 2L) {
      return(pred_df)
    }
    meta <- fastml_resolve_binary_prob_column(
      prob_cols = prob_cols,
      truth_levels = calibrator$truth_levels,
      event_class = calibrator$event_class %||% "first"
    )
    prob_col <- meta$prob_col
    neg_prob_cols <- setdiff(prob_cols, prob_col)
    neg_prob_col <- if (length(neg_prob_cols) >= 1L) neg_prob_cols[1] else NULL
  }

  if (is.null(prob_col) || !(prob_col %in% names(pred_df))) {
    return(pred_df)
  }

  p_cal <- fastml_predict_calibrator_prob(calibrator, pred_df[[prob_col]])
  pred_df[[prob_col]] <- p_cal
  if (!is.null(neg_prob_col) && neg_prob_col %in% names(pred_df)) {
    pred_df[[neg_prob_col]] <- ifelse(is.finite(p_cal), 1 - p_cal, NA_real_)
  }
  pred_df
}

# Cross-fitted (leave-one-fold-out) calibration of OOF predictions so that
# downstream threshold tuning never double-dips into in-sample calibrator fits.
fastml_crossfit_oof_calibrate <- function(oof_df,
                                          method = c("platt", "isotonic"),
                                          event_class = "first",
                                          truth_levels = NULL,
                                          fallback_calibrator = NULL) {
  method <- match.arg(method)
  if (is.null(oof_df) || !is.data.frame(oof_df) || nrow(oof_df) == 0L) {
    return(oof_df)
  }
  if (!(".fold" %in% names(oof_df))) {
    return(if (!is.null(fallback_calibrator)) fastml_apply_calibrator(fallback_calibrator, oof_df) else oof_df)
  }
  folds_uniq <- unique(as.character(oof_df$.fold))
  if (length(folds_uniq) < 2L) {
    return(if (!is.null(fallback_calibrator)) fastml_apply_calibrator(fallback_calibrator, oof_df) else oof_df)
  }

  out_df <- oof_df
  for (fl in folds_uniq) {
    in_k <- as.character(oof_df$.fold) == fl
    other_df <- oof_df[!in_k, , drop = FALSE]
    cal_k <- fastml_fit_calibrator(
      oof_df = other_df,
      method = method,
      event_class = event_class,
      truth_levels = truth_levels,
      quiet = TRUE
    )
    if (is.null(cal_k)) {
      cal_k <- fallback_calibrator
    }
    if (!is.null(cal_k)) {
      out_df[in_k, ] <- fastml_apply_calibrator(cal_k, oof_df[in_k, , drop = FALSE])
    }
  }
  out_df
}

fastml_tune_threshold_from_oof <- function(oof_df,
                                           method,
                                           event_class = "first",
                                           truth_levels = NULL,
                                           calibrator = NULL,
                                           calibrate_method = "none") {
  if (is.null(oof_df) || !is.data.frame(oof_df) || nrow(oof_df) == 0L || !("truth" %in% names(oof_df))) {
    return(NA_real_)
  }
  df_use <- if (!is.null(calibrator) && !identical(calibrate_method, "none")) {
    fastml_crossfit_oof_calibrate(
      oof_df = oof_df,
      method = calibrate_method,
      event_class = event_class,
      truth_levels = truth_levels,
      fallback_calibrator = calibrator
    )
  } else if (!is.null(calibrator)) {
    fastml_apply_calibrator(calibrator, oof_df)
  } else {
    oof_df
  }
  truth_vec <- df_use$truth
  if (is.null(truth_levels) || length(truth_levels) == 0L) {
    truth_levels <- if (is.factor(truth_vec)) levels(truth_vec) else unique(as.character(truth_vec[!is.na(truth_vec)]))
  }
  if (length(truth_levels) != 2L) {
    return(NA_real_)
  }
  prob_cols <- fastml_extract_prob_columns(df_use)
  if (length(prob_cols) < 2L) {
    return(NA_real_)
  }
  prob_meta <- fastml_resolve_binary_prob_column(
    prob_cols = prob_cols,
    truth_levels = truth_levels,
    event_class = event_class
  )
  prob_col <- prob_meta$prob_col
  positive_class <- prob_meta$positive_class
  if (is.null(prob_col) || is.null(positive_class) || !(prob_col %in% names(df_use))) {
    return(NA_real_)
  }
  fastml_compute_optimal_threshold(
    truth_vec = factor(truth_vec, levels = truth_levels),
    prob_vec = df_use[[prob_col]],
    positive_class = positive_class,
    method = method
  )
}

# Recompute binary classification fold class metrics using leave-one-fold-out
# (cross-fitted) thresholds so CV fold metrics reflect out-of-fold thresholding
# rather than in-sample overfitting on analysis_data.
fastml_recompute_lofo_threshold_folds <- function(fold_metrics,
                                                  fold_preds,
                                                  threshold_metric,
                                                  event_class = "first",
                                                  metric_name = NULL,
                                                  summaryFunction = NULL) {
  non_null_idx <- which(!vapply(fold_preds, is.null, logical(1)) & !vapply(fold_metrics, is.null, logical(1)))
  if (length(non_null_idx) < 2L) {
    return(list(fold_metrics = fold_metrics, fold_preds = fold_preds))
  }

  sample_df <- fold_preds[[non_null_idx[1L]]]
  if (!("truth" %in% names(sample_df))) {
    return(list(fold_metrics = fold_metrics, fold_preds = fold_preds))
  }
  truth_levels <- if (is.factor(sample_df$truth)) {
    levels(sample_df$truth)
  } else {
    unique(as.character(sample_df$truth[!is.na(sample_df$truth)]))
  }
  if (length(truth_levels) != 2L) {
    return(list(fold_metrics = fold_metrics, fold_preds = fold_preds))
  }
  prob_cols <- fastml_extract_prob_columns(sample_df)
  if (length(prob_cols) < 2L) {
    return(list(fold_metrics = fold_metrics, fold_preds = fold_preds))
  }
  prob_meta <- fastml_resolve_binary_prob_column(
    prob_cols = prob_cols,
    truth_levels = truth_levels,
    event_class = event_class
  )
  prob_col <- prob_meta$prob_col
  pos_cls <- prob_meta$positive_class
  neg_cls <- setdiff(truth_levels, pos_cls)[1]
  if (is.null(prob_col) || is.null(pos_cls) || is.null(neg_cls) || is.na(neg_cls)) {
    return(list(fold_metrics = fold_metrics, fold_preds = fold_preds))
  }

  metrics_class <- if (is.null(summaryFunction)) {
    yardstick::metric_set(
      yardstick::accuracy,
      yardstick::kap,
      yardstick::sens,
      yardstick::spec,
      yardstick::precision,
      yardstick::f_meas
    )
  } else {
    m_nm <- if (is.null(metric_name) || !nzchar(metric_name)) "custom_metric" else metric_name
    new_cm <- yardstick::new_class_metric(summaryFunction, "maximize")
    assign(m_nm, new_cm, envir = environment())
    yardstick::metric_set(
      yardstick::accuracy,
      yardstick::kap,
      yardstick::sens,
      yardstick::spec,
      yardstick::precision,
      yardstick::f_meas,
      !!rlang::sym(m_nm)
    )
  }

  for (k in non_null_idx) {
    other_idx <- setdiff(non_null_idx, k)
    other_df <- dplyr::bind_rows(fold_preds[other_idx])
    thr_k <- fastml_compute_optimal_threshold(
      truth_vec = factor(other_df$truth, levels = truth_levels),
      prob_vec = other_df[[prob_col]],
      positive_class = pos_cls,
      method = threshold_metric
    )
    if (!is.finite(thr_k)) {
      next
    }
    fk_df <- fold_preds[[k]]
    if (!(prob_col %in% names(fk_df))) {
      next
    }
    p_pos <- as.numeric(fk_df[[prob_col]])
    fk_df$estimate <- factor(
      ifelse(is.finite(p_pos), ifelse(p_pos >= thr_k, pos_cls, neg_cls), NA_character_),
      levels = truth_levels
    )
    fk_df$truth <- factor(fk_df$truth, levels = truth_levels)
    fold_preds[[k]] <- fk_df

    perf_cls <- tryCatch(
      withCallingHandlers(
        metrics_class(fk_df, truth = truth, estimate = estimate, event_level = event_class),
        warning = function(w) {
          if (inherits(w, "yardstick_warning_precision_undefined")) {
            invokeRestart("muffleWarning")
          }
        }
      ),
      error = function(e) NULL
    )
    if (!is.null(perf_cls) && nrow(perf_cls) > 0L) {
      old_perf <- fold_metrics[[k]]
      keep_non_cls <- old_perf[!(old_perf$.metric %in% perf_cls$.metric), , drop = FALSE]
      for (extra_col in setdiff(names(keep_non_cls), names(perf_cls))) {
        perf_cls[[extra_col]] <- if (identical(extra_col, ".n_boot")) 0L else NA_real_
      }
      perf_cls <- perf_cls[, intersect(names(old_perf), names(perf_cls)), drop = FALSE]
      fold_metrics[[k]] <- dplyr::bind_rows(perf_cls, keep_non_cls)
    }
  }

  list(fold_metrics = fold_metrics, fold_preds = fold_preds)
}

fastml_prepare_oof_slice <- function(pred_df, split, fold_label, task) {
  if (is.null(pred_df) || !is.data.frame(pred_df) || nrow(pred_df) == 0L) {
    return(NULL)
  }
  out <- pred_df
  if (identical(task, "survival") && "surv_prob_curve" %in% names(out)) {
    out$surv_prob_curve <- NULL
  }
  row_ids <- tryCatch(as.integer(split, data = "assessment"), error = function(e) NULL)
  if (is.null(row_ids) || length(row_ids) != nrow(out)) {
    row_ids <- rep(NA_integer_, nrow(out))
  } else {
    row_ids <- as.integer(row_ids)
  }
  prefix <- tibble::tibble(
    .fold = rep(as.character(fold_label), nrow(out)),
    .row_id = row_ids
  )
  tibble::as_tibble(dplyr::bind_cols(prefix, tibble::as_tibble(out)))
}

fastml_extract_fold_labels <- function(resamples, n_splits) {
  if (!is.null(resamples) && is.data.frame(resamples)) {
    has_id <- "id" %in% names(resamples)
    has_id2 <- "id2" %in% names(resamples)
    if (has_id && has_id2 && nrow(resamples) == n_splits) {
      return(paste(as.character(resamples$id), as.character(resamples$id2), sep = "_"))
    }
    if (has_id && nrow(resamples) == n_splits) {
      return(as.character(resamples$id))
    }
  }
  paste0("Fold", seq_len(n_splits))
}
