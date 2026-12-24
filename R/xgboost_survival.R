#' Internal helpers for xgboost-based survival models
#'
#' These utilities provide training-time summaries (e.g. baseline hazards)
#' and prediction helpers shared between the Cox and AFT objectives exposed
#' by the native xgboost survival integration.  They are not exported.
#'
#' @noRd
NULL

fastml_prepare_xgb_matrix <- function(predictors, feature_names) {
  if (is.null(predictors)) {
    predictors <- data.frame()
  }
  predictors <- as.data.frame(predictors)
  if (length(feature_names) == 0) {
    return(matrix(numeric(), nrow = nrow(predictors), ncol = 0))
  }
  if (ncol(predictors) == 0) {
    mat <- matrix(0, nrow = nrow(predictors), ncol = length(feature_names))
    colnames(mat) <- feature_names
    return(mat)
  }
  for (nm in names(predictors)) {
    col <- predictors[[nm]]
    if (is.factor(col)) {
      predictors[[nm]] <- as.numeric(col)
    } else if (is.logical(col)) {
      predictors[[nm]] <- as.numeric(col)
    }
  }
  mat <- as.matrix(predictors)
  if (is.null(colnames(mat))) {
    colnames(mat) <- paste0("V", seq_len(ncol(mat)))
  }
  present <- intersect(feature_names, colnames(mat))
  if (length(present) > 0) {
    mat <- mat[, present, drop = FALSE]
  } else {
    mat <- matrix(numeric(), nrow = nrow(mat), ncol = 0)
  }
  missing <- setdiff(feature_names, colnames(mat))
  if (length(missing) > 0) {
    if (nrow(mat) == 0) {
      add_cols <- matrix(numeric(), nrow = 0, ncol = length(missing))
    } else {
      add_cols <- matrix(0, nrow = nrow(mat), ncol = length(missing))
    }
    colnames(add_cols) <- missing
    if (ncol(mat) == 0) {
      mat <- add_cols
    } else {
      mat <- cbind(mat, add_cols)
    }
  }
  mat <- mat[, feature_names, drop = FALSE]
  storage.mode(mat) <- "numeric"
  mat
}

#' Compute Breslow Baseline Hazard and Survival
#'
#' Fits a Cox model with an offset linear predictor to estimate the Breslow
#' baseline cumulative hazard and corresponding survival function.
#'
#' @param time_vec Numeric vector of observed times.
#' @param status_vec Numeric event indicator (1 = event, 0 = censored).
#' @param lp_vec Numeric vector of linear predictors.
#'
#' @return A data frame containing \code{time}, \code{cumhaz}, and \code{surv}.
#' Returns \code{NULL} if fitting fails or no valid data remain.
#'
#' @importFrom survival coxph Surv basehaz
#' @keywords internal
#' @noRd
fastml_compute_breslow_baseline <- function(time_vec, status_vec, lp_vec) {
  df <- data.frame(
    time = as.numeric(time_vec),
    status = ifelse(is.na(status_vec), 0, ifelse(status_vec > 0, 1, 0)),
    lp = as.numeric(lp_vec)
  )
  df <- df[is.finite(df$time) & df$time >= 0, , drop = FALSE]
  if (nrow(df) == 0) {
    return(NULL)
  }
  suppressWarnings({
    fit <- survival::coxph(
      survival::Surv(time, status) ~ offset(lp),
      data = df,
      ties = "breslow"
    )
  })
  bh <- tryCatch(survival::basehaz(fit, centered = FALSE), error = function(e) NULL)
  if (is.null(bh) || nrow(bh) == 0) {
    return(NULL)
  }
  bh <- bh[order(bh$time), , drop = FALSE]
  bh$cumhaz <- as.numeric(bh$hazard)
  bh$surv <- exp(-bh$cumhaz)
  bh <- bh[, c("time", "cumhaz", "surv"), drop = FALSE]
  bh
}

#' Predict Linear Predictor from xgboost Booster
#'
#' Generates linear predictor (log-hazard or log-time) estimates from an
#' xgboost survival model, handling differences between Cox and AFT objectives
#' and ensuring shape consistency across xgboost versions.
#'
#' @param fit_obj A fitted xgboost survival model object containing a
#' \code{booster} and \code{feature_names}.
#' @param predictors A data frame or matrix of predictors for prediction.
#'
#' @return A numeric vector of predicted linear predictors (\code{lp}).
#' Returns \code{NA} if prediction fails or model is invalid.
#'
#' @keywords internal
#' @noRd
fastml_xgb_predict_lp <- function(fit_obj, predictors) {
  booster <- fit_obj$booster
  n_obs <- if (!is.null(predictors)) nrow(predictors) else 0L
  if (is.null(booster)) {
    return(rep(NA_real_, n_obs))
  }
  feature_names <- fit_obj$feature_names
  mat <- fastml_prepare_xgb_matrix(predictors, feature_names)
  # Ensure no non-finite values are passed to xgboost
  if (length(mat) > 0L) {
    mat[!is.finite(mat)] <- 0
  }
  if (nrow(mat) == 0 && length(feature_names) > 0) {
    return(rep(NA_real_, n_obs))
  }

  safe_margin_pred <- function(strict_shape = FALSE) {
    tryCatch(
      predict(
        booster,
        newdata = mat,
        outputmargin = TRUE,
        strict_shape = strict_shape
      ),
      error = function(e) NULL
    )
  }

  pred <- safe_margin_pred()
  if (is.null(pred) || length(pred) == 0 || all(!is.finite(pred))) {
    # Some versions of xgboost require strict_shape = TRUE to return a
    # vector when using the AFT objective. Retry with that flag before
    # falling back to non-margin predictions.
    pred <- safe_margin_pred(strict_shape = TRUE)
  }

  if (is.null(pred) || length(pred) == 0 || all(!is.finite(pred))) {
    # As a last resort, request the default prediction (expected survival
    # time) and convert it back to the location parameter on the log scale.
    pred_raw <- tryCatch(
      predict(booster, newdata = mat, strict_shape = TRUE),
      error = function(e) NULL
    )
    if (!is.null(pred_raw) && length(pred_raw) > 0) {
      pred_raw <- as.numeric(pred_raw)
      pred_raw[!is.finite(pred_raw) | pred_raw <= 0] <- NA_real_
      pred <- log(pred_raw)
    }
  }

  # If still missing, try an explicit DMatrix prediction before giving up.
  if (is.null(pred) || length(pred) == 0 || all(!is.finite(pred))) {
    dmat <- tryCatch(xgboost::xgb.DMatrix(data = mat), error = function(e) NULL)
    pred_raw <- if (!is.null(dmat)) {
      tryCatch(predict(booster, newdata = dmat, strict_shape = TRUE),
               error = function(e) NULL)
    } else NULL
    if (!is.null(pred_raw) && length(pred_raw) > 0) {
      pred_raw <- as.numeric(pred_raw)
      pred_raw[!is.finite(pred_raw) | pred_raw <= 0] <- NA_real_
      pred <- log(pred_raw)
    }
  }

  if (is.null(pred) || length(pred) == 0) {
    return(rep(NA_real_, nrow(mat)))
  }

  pred <- as.numeric(pred)
  if (length(pred) != nrow(mat)) {
    # The prediction output should align with the number of rows. If it
    # does not, coerce by recycling or truncating so downstream metrics are
    # well-defined rather than silently returning a mismatched vector.
    pred <- rep(pred, length.out = nrow(mat))
  }
  pred
}


  #' Compute Survival Matrix for Cox xgboost Model
  #'
  #' Calculates survival probabilities at specified times using the Cox model’s
  #' baseline cumulative hazard and predicted linear predictors from an
  #' xgboost-based survival fit.
  #'
  #' @param fit_obj A fitted xgboost Cox model containing a baseline hazard.
  #' @param lp_vec Numeric vector of linear predictors.
  #' @param times Numeric vector of evaluation times.
  #'
#' @return A numeric matrix of survival probabilities with rows corresponding
#' to observations and columns to times.
#'
#' @keywords internal
#' @noRd
fastml_xgb_survival_matrix_cox <- function(fit_obj, lp_vec, times) {
  baseline <- fit_obj$baseline
  if (is.null(baseline) || nrow(baseline) == 0 || length(times) == 0) {
    return(matrix(NA_real_, nrow = length(lp_vec), ncol = length(times)))
  }
  times <- as.numeric(times)
  times[!is.finite(times) | times < 0] <- NA_real_
  base_time <- baseline$time
  base_cumhaz <- baseline$cumhaz
  lookup <- function(t) {
    if (is.na(t)) {
      return(NA_real_)
    }
    if (t <= base_time[1]) {
      return(0)
    }
    idx <- findInterval(t, base_time)
    if (idx <= 0) {
      return(0)
    }
    if (idx > length(base_time)) {
      idx <- length(base_time)
    }
    base_cumhaz[idx]
  }
  cumhaz_vals <- vapply(times, lookup, numeric(1))
  cumhaz_vals[!is.finite(cumhaz_vals) | cumhaz_vals < 0] <- NA_real_
  if (length(lp_vec) == 0) {
    return(matrix(numeric(), nrow = 0, ncol = length(times)))
  }
  mat <- matrix(NA_real_, nrow = length(lp_vec), ncol = length(times))
  for (j in seq_along(times)) {
    ch <- cumhaz_vals[j]
    if (!is.finite(ch) || ch < 0) {
      next
    }
    mat[, j] <- exp(-ch * exp(lp_vec))
  }
  mat[mat < 0] <- 0
  mat[mat > 1] <- 1
  if (ncol(mat) > 1) {
    ord <- order(times)
    mat_ord <- mat[, ord, drop = FALSE]
    mat_ord <- t(apply(mat_ord, 1, function(row) {
      cummin(pmin(pmax(row, 0), 1))
    }))
    mat[, ord] <- mat_ord
  }
  mat
}

#' Compute Survival Probabilities for AFT Model
#'
#' Calculates survival probabilities for given times, location parameters,
#' and distribution family in accelerated failure time (AFT) models.
#'
#' @param times Numeric vector of evaluation times.
#' @param mu_vec Numeric vector of predicted location parameters.
#' @param dist Character string specifying the AFT distribution
#' (\code{"normal"}, \code{"logistic"}, or \code{"extreme"}).
#' @param scale Numeric scale parameter.
#'
#' @return A numeric matrix of survival probabilities with rows corresponding
#' to observations and columns to evaluation times.
#'
#' @importFrom stats pnorm
#' @keywords internal
#' @noRd
fastml_aft_survival_prob <- function(times, mu_vec, dist, scale) {
  if (length(times) == 0) {
    return(matrix(numeric(), nrow = length(mu_vec), ncol = 0))
  }
  scale <- ifelse(is.finite(scale) && scale > 0, scale, 1)
  times <- as.numeric(times)
  times[times < 0 | !is.finite(times)] <- NA_real_
  if (length(mu_vec) == 0) {
    return(matrix(numeric(), nrow = 0, ncol = length(times)))
  }
  mat <- matrix(NA_real_, nrow = length(mu_vec), ncol = length(times))
  dist <- tolower(dist)
  for (j in seq_along(times)) {
    tval <- times[j]
    if (!is.finite(tval)) {
      next
    }
    if (tval == 0) {
      mat[, j] <- 1
      next
    }
    z <- (log(tval) - mu_vec) / scale
    surv <- switch(dist,
                   "logistic" = 1 / (1 + exp(z)),
                   "extreme" = exp(-exp(z)),
                   "normal" = 1 - stats::pnorm(z),
                   1 - stats::pnorm(z))
    surv[!is.finite(surv)] <- NA_real_
    mat[, j] <- surv
  }
  mat[mat < 0] <- 0
  mat[mat > 1] <- 1
  if (ncol(mat) > 1) {
    ord <- order(times)
    mat_ord <- mat[, ord, drop = FALSE]
    mat_ord <- t(apply(mat_ord, 1, function(row) cummin(pmin(pmax(row, 0), 1))))
    mat[, ord] <- mat_ord
  }
  mat
}

#' Compute Quantile Times for AFT Model
#'
#' Calculates quantile survival times corresponding to specified probabilities
#' for an accelerated failure time (AFT) model with given distribution,
#' location, and scale parameters.
#'
#' @param probs Numeric vector of quantile probabilities (between 0 and 1).
#' @param mu_vec Numeric vector of predicted location parameters.
#' @param dist Character string specifying the AFT distribution
#' (\code{"normal"}, \code{"logistic"}, or \code{"extreme"}).
#' @param scale Numeric scale parameter.
#'
#' @return A numeric matrix of quantile survival times with rows corresponding
#' to observations and columns to probabilities.
#'
#' @importFrom stats qnorm
#' @keywords internal
#' @noRd
fastml_aft_quantile_times <- function(probs, mu_vec, dist, scale) {
  if (length(mu_vec) == 0 || length(probs) == 0) {
    return(matrix(numeric(), nrow = length(mu_vec), ncol = length(probs)))
  }
  scale <- ifelse(is.finite(scale) && scale > 0, scale, 1)
  probs <- as.numeric(probs)
  probs <- probs[is.finite(probs) & probs > 0 & probs < 1]
  if (length(probs) == 0) {
    return(matrix(numeric(), nrow = length(mu_vec), ncol = 0))
  }
  n <- length(mu_vec)
  k <- length(probs)
  z_vals <- switch(tolower(dist),
                   "logistic" = log(probs / (1 - probs)),
                   "extreme" = log(-log(1 - probs)),
                   "normal" = stats::qnorm(probs),
                   stats::qnorm(probs))
  z_vals[!is.finite(z_vals)] <- NA_real_
  log_time <- outer(mu_vec, rep(1, k)) + scale * matrix(z_vals, nrow = n, ncol = k, byrow = TRUE)
  times <- exp(log_time)
  times[!is.finite(times) | times <= 0] <- NA_real_
  colnames(times) <- format(probs, trim = TRUE, scientific = FALSE)
  times
}

#' Compute Survival from Quantile Times
#'
#' Converts quantile-based survival time predictions into survival probability
#' estimates for specified evaluation times.
#'
#' @param times Numeric vector of evaluation times.
#' @param quantile_mat Numeric matrix of quantile survival times (rows = subjects,
#' columns = quantiles).
#' @param probs Numeric vector of quantile probabilities corresponding to
#' columns of \code{quantile_mat}.
#'
#' @return A numeric matrix of survival probabilities with rows corresponding
#' to subjects and columns to evaluation times.
#'
#' @importFrom utils tail
#' @keywords internal
#' @noRd
fastml_aft_survival_from_quantiles <- function(times, quantile_mat, probs) {
  if (length(times) == 0) {
    return(matrix(numeric(), nrow = nrow(quantile_mat), ncol = 0))
  }
  n <- if (is.null(quantile_mat)) 0 else nrow(quantile_mat)
  if (n == 0) {
    return(matrix(numeric(), nrow = 0, ncol = length(times)))
  }
  if (is.null(probs) || length(probs) == 0) {
    return(matrix(NA_real_, nrow = n, ncol = length(times)))
  }
  probs <- as.numeric(probs)
  ord <- order(probs)
  probs_ord <- probs[ord]
  quant_ord <- quantile_mat[, ord, drop = FALSE]
  res <- matrix(NA_real_, nrow = n, ncol = length(times))
  for (i in seq_len(n)) {
    q_row <- as.numeric(quant_ord[i, ])
    valid <- is.finite(q_row)
    if (!any(valid)) {
      next
    }
    q_vals <- q_row[valid]
    p_vals <- probs_ord[valid]
    if (length(q_vals) < 1) {
      next
    }
    if (length(q_vals) > 1) {
      q_vals <- cummax(q_vals)
    }
    for (j in seq_along(times)) {
      tval <- times[j]
      if (!is.finite(tval) || tval <= 0) {
        next
      }
      idx <- findInterval(tval, q_vals)
      if (idx <= 0) {
        surv <- 1
      } else if (idx >= length(q_vals)) {
        surv <- 1 - tail(p_vals, 1)
      } else {
        q_low <- q_vals[idx]
        q_high <- q_vals[idx + 1]
        p_low <- p_vals[idx]
        p_high <- p_vals[idx + 1]
        if (!is.finite(q_low) || !is.finite(q_high) || q_high <= q_low) {
          surv <- 1 - p_high
        } else {
          weight <- (tval - q_low) / (q_high - q_low)
          weight <- min(max(weight, 0), 1)
          p_interp <- p_low + weight * (p_high - p_low)
          surv <- 1 - p_interp
        }
      }
      res[i, j] <- surv
    }
  }
  res[res < 0] <- 0
  res[res > 1] <- 1
  if (ncol(res) > 1) {
    ord <- order(times)
    res_ord <- res[, ord, drop = FALSE]
    res_ord <- t(apply(res_ord, 1, function(row) {
      row[!is.finite(row)] <- NA_real_
      cummin(pmin(pmax(row, 0), 1))
    }))
    res[, ord] <- res_ord
  }
  res
}

#' Predict AFT Survival Quantities from an XGBoost Model
#'
#' Computes location parameters, quantiles, and survival probabilities
#' for an accelerated failure time (AFT) model trained with XGBoost.
#'
#' @param fit_obj A fitted XGBoost AFT model object.
#' @param predictors A data frame or matrix of predictor variables.
#' @param eval_times Optional numeric vector of evaluation times for survival estimation.
#' @param quantile_probs Optional numeric vector of quantile probabilities
#' to compute quantile survival times.
#'
#' @return A list containing:
#' \item{mu}{Vector of location parameters.}
#' \item{quantiles}{Matrix of quantile survival times.}
#' \item{probs}{Vector of quantile probabilities.}
#' \item{surv}{Matrix of survival probabilities (if \code{eval_times} provided).}
#'
#' @keywords internal
#' @noRd
fastml_xgb_aft_predict <- function(fit_obj, predictors, eval_times = NULL, quantile_probs = NULL) {
  if (is.null(fit_obj) || is.null(fit_obj$booster)) {
    return(list(mu = numeric(0), quantiles = NULL, probs = numeric(0), surv = NULL))
  }
  mu_vec <- fastml_xgb_predict_lp(fit_obj, predictors = predictors)
  dist <- tryCatch(fit_obj$aft_distribution, error = function(e) "logistic")
  scale <- tryCatch(as.numeric(fit_obj$aft_scale), error = function(e) 1)
  if (!is.finite(scale) || scale <= 0) {
    scale <- 1
  }
  if (is.null(quantile_probs)) {
    quantile_probs <- tryCatch(fit_obj$aft_quantiles, error = function(e) NULL)
  }
  quantile_probs <- quantile_probs[is.finite(quantile_probs) & quantile_probs > 0 & quantile_probs < 1]
  if (length(quantile_probs) == 0) {
    quantile_probs <- c(0.25, 0.5, 0.75)
  }
  quantile_probs <- sort(unique(as.numeric(quantile_probs)))
  quantile_mat <- fastml_aft_quantile_times(quantile_probs, mu_vec, dist, scale)
  surv_mat <- NULL
  if (!is.null(eval_times)) {
    surv_mat <- fastml_aft_survival_prob(eval_times, mu_vec, dist, scale)
    invalid_surv <- is.null(surv_mat) || ncol(surv_mat) != length(eval_times) ||
      !any(is.finite(surv_mat))
    if (invalid_surv) {
      surv_mat <- fastml_aft_survival_from_quantiles(eval_times, quantile_mat, quantile_probs)
    }
  }
  list(mu = mu_vec, quantiles = quantile_mat, probs = quantile_probs, surv = surv_mat)
}

#' Predict Risk Scores from a Survival Model
#'
#' Provides a consistent interface for computing linear predictors (risk scores)
#' across various survival modeling engines, including native \pkg{fastml} models
#' (e.g., Cox proportional hazards, XGBoost Cox) and \pkg{parsnip}/workflow objects.
#'
#' @param fit A fitted survival model object.
#' @param newdata A data frame containing predictor variables for which to
#' compute risk scores.
#' @param ... Additional arguments passed to specific methods.
#'
#' @return A numeric vector of risk scores, where higher values indicate
#' greater predicted risk.
#'
#' @importFrom stats predict
#' @keywords internal
#' @export
predict_risk <- function(fit, newdata, ...) {
  UseMethod("predict_risk")
}

#' @rdname predict_risk
#' @method predict_risk fastml_native_survival
#' @export
#' @importFrom recipes bake
#' @importFrom stats predict model.matrix median
#' @keywords internal
predict_risk.fastml_native_survival <- function(fit, newdata, ...) {
  if (missing(newdata)) {
    stop("Please supply 'newdata' when calling predict_risk().")
  }
  baked <- fastml_bake_or_abort(fit$recipe, newdata, "predict_risk()")
  predictors <- fastml_prepare_native_survival_predictors(fit, baked, newdata)
  if (inherits(fit$fit, "coxph")) {
    res <- tryCatch(stats::predict(fit$fit, newdata = predictors, type = "lp"), error = function(e) NULL)
    if (is.null(res)) return(NULL)
    return(as.numeric(res))
  }
  if (inherits(fit$fit, "survreg")) {
    # survreg models log-time (AFT), so negate lp so higher values indicate greater risk
    res <- tryCatch(stats::predict(fit$fit, newdata = predictors, type = "lp"), error = function(e) NULL)
    if (is.null(res)) return(NULL)
    return(as.numeric(-res))
  }
  if (inherits(fit$fit, "flexsurvreg")) {
    default_time <- NA_real_
    if (!is.null(fit$train_times)) {
      default_time <- stats::median(as.numeric(fit$train_times), na.rm = TRUE)
    }
    if (!is.finite(default_time) || default_time <= 0) {
      default_time <- 1
    }
    pred_data <- predictors
    if ((is.null(pred_data) || nrow(pred_data) != nrow(newdata)) && nrow(newdata) > 0) {
      pred_data <- data.frame(matrix(nrow = nrow(newdata), ncol = 0))
    }
    surv_mat <- fastml_flexsurv_survival_matrix(fit$fit, pred_data, default_time)
    if (is.null(surv_mat) || nrow(surv_mat) != nrow(newdata) || ncol(surv_mat) == 0) {
      return(rep(NA_real_, nrow(newdata)))
    }
    surv_vals <- as.numeric(surv_mat[, ncol(surv_mat), drop = TRUE])
    return(1 - pmin(pmax(surv_vals, 0), 1))
  }
  if (inherits(fit$fit, "glmnet")) {
    if (!requireNamespace("glmnet", quietly = TRUE)) {
      return(rep(NA_real_, nrow(predictors)))
    }
    feature_names <- fit$feature_names
    x_terms <- fit$x_terms
    x_contrasts <- fit$x_contrasts
    prepare_glmnet_newx <- function(new_data) {
      if (is.null(new_data) || nrow(new_data) == 0) {
        return(matrix(0, nrow = ifelse(is.null(new_data), 0, nrow(new_data)), ncol = length(feature_names)))
      }
      mm <- tryCatch({
        if (!is.null(x_terms)) {
          stats::model.matrix(x_terms, new_data, contrasts.arg = x_contrasts)
        } else {
          stats::model.matrix(~ . - 1, data = new_data)
        }
      }, error = function(e) NULL)
      if (is.null(mm)) {
        mm <- tryCatch(stats::model.matrix(~ . - 1, data = new_data), error = function(e) NULL)
      }
      if (is.null(mm)) {
        mm <- matrix(0, nrow = nrow(new_data), ncol = 0)
      }
      mm <- as.matrix(mm)
      if (!is.null(colnames(mm)) && any(colnames(mm) == "(Intercept)")) {
        keep_cols <- colnames(mm) != "(Intercept)"
        mm <- mm[, keep_cols, drop = FALSE]
      }
      mm_full <- matrix(0, nrow = nrow(mm), ncol = length(feature_names))
      colnames(mm_full) <- feature_names
      overlap <- intersect(feature_names, colnames(mm))
      if (length(overlap) > 0) {
        mm_full[, overlap] <- mm[, overlap, drop = FALSE]
      }
      mm_full
    }
    mm <- prepare_glmnet_newx(predictors)
    penalty <- fit$penalty
    res <- tryCatch(predict(fit$fit, newx = mm, s = penalty, type = "link"), error = function(e) NULL)
    if (!is.null(res) && length(dim(res)) >= 2) {
      res <- as.matrix(res)[, 1, drop = TRUE]
    }
    if (!is.null(res)) {
      return(as.numeric(res))
    }
    coef_mat <- tryCatch(coef(fit$fit, s = penalty), error = function(e) NULL)
    if (is.null(coef_mat)) {
      return(rep(NA_real_, nrow(predictors)))
    }
    coef_dense <- as.matrix(coef_mat)
    intercept <- 0
    if ("(Intercept)" %in% rownames(coef_dense)) {
      intercept <- coef_dense["(Intercept)", 1]
      coef_dense <- coef_dense[setdiff(rownames(coef_dense), "(Intercept)"), , drop = FALSE]
    }
    coef_vec <- numeric(length(feature_names))
    names(coef_vec) <- feature_names
    overlap <- intersect(feature_names, rownames(coef_dense))
    if (length(overlap) > 0) {
      coef_vec[overlap] <- coef_dense[overlap, 1]
    }
    drop(as.numeric(mm %*% coef_vec + intercept))
  } else if (inherits(fit$fit, c("stpm2", "pstpm2"))) {
    if (!requireNamespace("rstpm2", quietly = TRUE)) {
      return(rep(NA_real_, nrow(predictors)))
    }
    base_newdata <- predictors
    time_var <- fit$time_col
    if (!is.null(time_var)) {
      ref_t <- tryCatch({
        t_obs <- stats::median(as.numeric(fit$fit@data[[time_var]]), na.rm = TRUE)
        if (is.finite(t_obs) && t_obs > 0) t_obs else 1
      }, error = function(e) 1)
      base_newdata[[time_var]] <- rep(ref_t, nrow(base_newdata))
    }
    return(withr::with_package("rstpm2", {
      as.numeric(rstpm2::predict(fit$fit, newdata = base_newdata, type = "link"))
    }))
  } else if (inherits(fit$fit, "fastml_xgb_survival")) {
    lp <- fastml_xgb_predict_lp(fit$fit, predictors)
    if (identical(fit$fit$objective, "survival:aft")) {
      return(as.numeric(-lp))
    }
    return(as.numeric(lp))
  }
  rep(NA_real_, nrow(predictors))
}

#' @rdname predict_risk
#' @method predict_risk workflow
#' @export
predict_risk.workflow <- function(fit, newdata, ...) {
  if (missing(newdata)) {
    stop("Please supply 'newdata' when calling predict_risk().")
  }
  used_linear_pred <- FALSE
  pred_lp <- tryCatch(predict(fit, new_data = newdata, type = "linear_pred"), error = function(e) NULL)
  if (!is.null(pred_lp)) {
    used_linear_pred <- TRUE
  }
  if (is.null(pred_lp)) {
    pred_lp <- tryCatch(predict(fit, new_data = newdata, type = "lp"), error = function(e) NULL)
  }
  if (is.null(pred_lp)) {
    pred_lp <- tryCatch(predict(fit, new_data = newdata, type = "risk"), error = function(e) NULL)
  }
  if (is.null(pred_lp)) {
    # Fallback for survival engines without linear_pred (e.g. aorsf / rand_forest):
    # derive monotone cumulative-hazard risk -log(S(t0)) at a reference time.
    ref_time <- tryCatch({
      mold <- workflows::extract_mold(fit)
      y_col <- mold$outcomes[[1]]
      if (inherits(y_col, "Surv")) {
        stats::median(as.numeric(y_col[, 1]), na.rm = TRUE)
      } else {
        NA_real_
      }
    }, error = function(e) NA_real_)
    if (!is.finite(ref_time) || ref_time <= 0) ref_time <- 1
    surv_mat <- tryCatch(
      predict_survival(fit, newdata = newdata, times = ref_time),
      error = function(e) NULL
    )
    if (!is.null(surv_mat) && nrow(surv_mat) == nrow(newdata) && ncol(surv_mat) >= 1L) {
      s_vals <- as.numeric(surv_mat[, ncol(surv_mat)])
      return(-log(pmax(pmin(s_vals, 1), .Machine$double.eps)))
    }
    stop("Unable to compute risk predictions for this workflow. Ensure the engine supports 'linear_pred', 'lp', or 'survival'.")
  }
  vals <- if (is.data.frame(pred_lp)) {
    if (".pred" %in% names(pred_lp)) {
      as.numeric(pred_lp$.pred)
    } else if (".pred_linear_pred" %in% names(pred_lp)) {
      as.numeric(pred_lp$.pred_linear_pred)
    } else {
      as.numeric(pred_lp[[1]])
    }
  } else {
    as.numeric(pred_lp)
  }
  # parsnip/censored proportional_hazards and survival_reg return linear_pred
  # oriented with increasing survival (higher = lower risk); negate so higher
  # values consistently indicate greater risk.
  if (used_linear_pred) {
    parsnip_fit <- tryCatch(workflows::extract_fit_parsnip(fit), error = function(e) NULL)
    if (!is.null(parsnip_fit) &&
        (inherits(parsnip_fit$spec, c("proportional_hazards", "survival_reg")) ||
         inherits(parsnip_fit$fit, c("coxph", "survreg", "coxnet")))) {
      vals <- -vals
    }
  }
  vals
}

#' @rdname predict_risk
#' @method predict_risk default
#' @export
predict_risk.default <- function(fit, newdata, ...) {
  stop("predict_risk() is not implemented for objects of class ", paste(class(fit), collapse = ", "), ".")
}

#' Predict survival probabilities from a survival model
#'
#' @param fit A fitted survival model.
#' @param newdata A data frame of predictors for which to compute survival curves.
#' @param times Numeric vector of evaluation times.
#' @param ... Additional arguments passed to methods.
#'
#' @return A numeric matrix with one row per observation and one column per time.
#'
#' @export
predict_survival <- function(fit, newdata, times, ...) {
  UseMethod("predict_survival")
}

fastml_align_survival_output <- function(pred_obj, times, n) {
  if (is.null(pred_obj)) {
    return(matrix(NA_real_, nrow = n, ncol = length(times)))
  }
  if (is.matrix(pred_obj)) {
    mat <- pred_obj
    if (nrow(mat) != n) {
      stop("Returned matrix has an unexpected number of rows.")
    }
    if (ncol(mat) != length(times)) {
      if (length(times) == 1 && ncol(mat) == 1) {
        colnames(mat) <- NULL
      } else if (!is.null(colnames(mat))) {
        idx <- match(times, suppressWarnings(as.numeric(colnames(mat))))
        if (anyNA(idx)) {
          stop("Could not align survival predictions with requested times.")
        }
        mat <- mat[, idx, drop = FALSE]
      }
    }
    return(as.matrix(mat))
  }
  if (is.data.frame(pred_obj) &&
      (".pred_survival" %in% names(pred_obj) || (".pred" %in% names(pred_obj) && is.list(pred_obj$.pred)))) {
    lst <- if (".pred_survival" %in% names(pred_obj)) pred_obj$.pred_survival else pred_obj$.pred
    res <- matrix(NA_real_, nrow = n, ncol = length(times))
    for (i in seq_along(lst)) {
      entry <- lst[[i]]
      if (is.null(entry) || !is.data.frame(entry)) next
      time_col <- intersect(c(".eval_time", "eval_time", "time"), names(entry))
      surv_col <- intersect(c(".pred_survival", ".pred", ".survival", "survival", "surv"), names(entry))
      if (length(time_col) == 0 || length(surv_col) == 0) next
      et <- as.numeric(entry[[time_col[1]]])
      sv <- as.numeric(entry[[surv_col[1]]])
      valid <- is.finite(et) & is.finite(sv)
      if (!any(valid)) next
      et <- et[valid]
      sv <- sv[valid]
      ord_e <- order(et)
      et <- et[ord_e]
      sv <- sv[ord_e]
      if (length(et) == 1L) {
        res[i, ] <- rep(sv[1], length(times))
      } else {
        res[i, ] <- stats::approx(et, sv, xout = times, method = "constant", rule = 2, f = 0, ties = "ordered")$y
      }
    }
    return(res)
  }
  stop("Unsupported survival prediction output structure.")
}

#' @rdname predict_survival
#' @method predict_survival fastml_native_survival
#' @export
predict_survival.fastml_native_survival <- function(fit, newdata, times, ...) {
  if (missing(newdata)) {
    stop("Please supply 'newdata' when calling predict_survival().")
  }
  if (missing(times)) {
    stop("Please supply 'times' when calling predict_survival().")
  }
  times <- as.numeric(times)
  times <- times[is.finite(times) & times >= 0]
  baked <- fastml_bake_or_abort(fit$recipe, newdata, "predict_survival()")
  predictors <- fastml_prepare_native_survival_predictors(fit, baked, newdata)
  n <- nrow(newdata)
  if (inherits(fit$fit, "coxph")) {
    return(fastml_coxph_survfit_matrix(fit$fit, predictors, times, n))
  }
  if (inherits(fit$fit, "survreg")) {
    mat <- tryCatch(
      compute_survreg_matrix(fit$fit, predictors, times),
      error = function(e) NULL
    )
    if (!is.null(mat) && nrow(mat) == n && ncol(mat) == length(times)) {
      return(mat)
    }
    return(matrix(NA_real_, nrow = n, ncol = length(times)))
  }
  if (inherits(fit$fit, "flexsurvreg")) {
    pred_data <- predictors
    if ((is.null(pred_data) || nrow(pred_data) != nrow(newdata)) && nrow(newdata) > 0) {
      pred_data <- data.frame(matrix(nrow = nrow(newdata), ncol = 0))
    }
    surv_mat <- fastml_flexsurv_survival_matrix(fit$fit, pred_data, times)
    if (is.null(surv_mat) || nrow(surv_mat) != nrow(newdata)) {
      return(matrix(NA_real_, nrow = nrow(newdata), ncol = length(times)))
    }
    return(surv_mat)
  }
  if (inherits(fit$fit, c("stpm2", "pstpm2"))) {
    if (!requireNamespace("rstpm2", quietly = TRUE)) {
      stop("Package 'rstpm2' is required to predict survival from a Royston-Parmar model.")
    }
    n_obs <- nrow(predictors)
    time_var <- fit$time_col
    surv_mat <- withr::with_package("rstpm2", {
      mat <- matrix(NA_real_, nrow = n_obs, ncol = length(times))
      for (j in seq_along(times)) {
        nd <- predictors
        if (!is.null(time_var)) {
          nd[[time_var]] <- rep(times[j], n_obs)
        }
        preds <- tryCatch(
          as.numeric(rstpm2::predict(fit$fit, newdata = nd, type = "surv")),
          error = function(e) rep(NA_real_, n_obs)
        )
        if (length(preds) == n_obs) {
          mat[, j] <- preds
        }
      }
      mat
    })
    surv_mat <- clamp01(surv_mat)
    if (is.matrix(surv_mat) && ncol(surv_mat) > 1L) {
      ord_t <- order(times)
      inv_ord <- order(ord_t)
      mat_ord <- surv_mat[, ord_t, drop = FALSE]
      for (r in seq_len(nrow(mat_ord))) {
        row_vals <- mat_ord[r, ]
        if (all(is.finite(row_vals))) {
          mat_ord[r, ] <- cummin(row_vals)
        }
      }
      surv_mat <- mat_ord[, inv_ord, drop = FALSE]
    }
    return(surv_mat)
  }
  if (inherits(fit$fit, "fastml_xgb_survival")) {
    if (identical(fit$fit$objective, "survival:cox")) {
      stop("XGBoost survival:cox provides risk ranking only; survival curve predictions are unavailable.")
    }
    aft_pred <- fastml_xgb_aft_predict(fit$fit, predictors, eval_times = times)
    if (is.null(aft_pred$surv)) {
      n_obs <- if (is.null(predictors)) 0L else nrow(predictors)
      return(matrix(NA_real_, nrow = n_obs, ncol = length(times)))
    }
    return(aft_pred$surv)
  }
  stop("Survival prediction not implemented for this native engine.")
}

#' @rdname predict_survival
#' @method predict_survival workflow
#' @export
predict_survival.workflow <- function(fit, newdata, times, ...) {
  if (missing(newdata)) {
    stop("Please supply 'newdata' when calling predict_survival().")
  }
  if (missing(times)) {
    stop("Please supply 'times' when calling predict_survival().")
  }
  times <- as.numeric(times)
  times <- times[is.finite(times) & times >= 0]
  if (length(times) == 0) {
    stop("No valid evaluation times supplied.")
  }

  # Engines differ on the argument name for evaluation times (eval_time, time, times).
  # Try a small cascade of signatures, capturing the last error for debugging.
  extra_args <- list(...)
  last_err <- NULL
  attempt_predict <- function(arg_list) {
    do.call(predict, c(list(fit), arg_list, extra_args))
  }
  try_sig <- function(arg_list) {
    tryCatch(attempt_predict(arg_list), error = function(e) {
      last_err <<- e$message
      NULL
    })
  }

  pred <- NULL
  arg_variants <- list(
    list(new_data = newdata, type = "survival", eval_time = times),
    list(new_data = newdata, type = "survival", time = times),
    list(new_data = newdata, type = "survival", times = times),
    list(new_data = newdata, eval_time = times),
    list(new_data = newdata, time = times),
    list(new_data = newdata, times = times),
    list(newdata = newdata, type = "survival", eval_time = times), # some engines still use `newdata`
    list(newdata = newdata, type = "survival", time = times)
  )

  for (args in arg_variants) {
    pred <- try_sig(args)
    if (!is.null(pred)) break
  }

  # Single-time fallback for engines that only accept scalar time input
  if (is.null(pred) && length(times) == 1) {
    scalar_variants <- list(
      list(new_data = newdata, type = "survival", eval_time = times[1]),
      list(new_data = newdata, type = "survival", time = times[1]),
      list(new_data = newdata, eval_time = times[1]),
      list(newdata = newdata, type = "survival", eval_time = times[1])
    )
    for (args in scalar_variants) {
      pred <- try_sig(args)
      if (!is.null(pred)) break
    }
  }

  if (is.null(pred)) {
    msg <- "Underlying engine does not provide survival curve predictions."
    if (is.character(last_err) && nzchar(last_err)) {
      msg <- paste0(msg, " Last error: ", last_err)
    }
    stop(msg)
  }

  fastml_align_survival_output(pred, times, nrow(newdata))
}

#' @rdname predict_survival
#' @method predict_survival default
#' @export
predict_survival.default <- function(fit, newdata, times, ...) {
  stop("predict_survival() is not implemented for objects of class ", paste(class(fit), collapse = ", "), ".")
}
