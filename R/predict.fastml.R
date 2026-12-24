#' Predict method for fastml objects
#'
#' Generates predictions from a trained \code{fastml} object on new data.
#' Supports both single-model and multi-model workflows across classification,
#' regression, and survival tasks with optional post-processing and verbosity.
#'
#' @param object A fitted \code{fastml} object created by \code{\link{fastml}}.
#' @param newdata A data frame or tibble containing new predictor data for which to generate predictions.
#' @param type Type of prediction to return. One of \code{"auto"} (default), \code{"class"}, \code{"prob"}, \code{"numeric"},
#'   \code{"survival"}, or \code{"risk"}.
#'   \itemize{
#'     \item \code{"auto"}: chooses \code{"class"} for classification, \code{"numeric"} for regression, and \code{"survival"} for survival.
#'     \item \code{"prob"}: returns class probabilities (only for classification).
#'     \item \code{"class"}: returns predicted class labels. When a binary model was fitted with \code{calibrate_probs} or a tuned/custom \code{class_threshold}, probabilities are calibrated (when \code{calibrated = TRUE}) and thresholded using the stored out-of-fold or fixed cutoff.
#'     \item \code{"numeric"}: returns predicted numeric values (for regression).
#'     \item \code{"survival"}: returns survival probabilities at the supplied \code{eval_time} horizons (for survival tasks).
#'     \item \code{"risk"}: returns risk scores where higher values indicate higher hazard / worse survival (for survival tasks).
#'   }
#' @param model_name (Optional) Name(s) of specific model(s) to use (exact display
#'   name, canonical algorithm name, or \code{"best"}). When omitted, predicts
#'   with \code{object$best_model}.
#' @param verbose Logical; if \code{TRUE}, prints progress messages showing which models are used during prediction.
#' @param postprocess_fn (Optional) A function to apply to the final predictions (e.g., inverse transforms, thresholding).
#' @param eval_time Optional numeric vector of time points (on the original time
#'   scale) at which to return survival probabilities when \code{type = "survival"}.
#'   Required for survival tasks when requesting survival curves.
#' @param calibrated Logical; if \code{TRUE} (default) and the \code{fastml} object was
#'   fitted with \code{calibrate_probs} (\code{"platt"} or \code{"isotonic"}), applies the
#'   stored out-of-fold probability calibrator before returning probabilities
#'   or thresholded class predictions. Set to \code{FALSE} to obtain raw uncalibrated
#'   probabilities (and, for \code{type = "class"} with a tuned threshold, apply the
#'   corresponding uncalibrated threshold rather than the calibrated cutoff).
#' @param ... Additional arguments (currently unused).
#'
#' @return A vector of predictions, or a named list of predictions (if multiple models are used).
#'         If `postprocess_fn` is supplied, its output will be returned instead.
#'
#' @method predict fastml
#' @importFrom stats predict
#' @importFrom tibble is_tibble
#' @export
predict.fastml <- function(object, newdata,
                           type = "auto",
                           model_name = NULL,
                           verbose = FALSE,
                           postprocess_fn = NULL,
                           eval_time = NULL,
                           calibrated = TRUE,
                           ...) {
  # 1. input checks -------------------------------------------------------
  if (missing(newdata)) {
    stop("Please provide newdata for prediction.")
  }

  # --- FIX 1: Cast integers to numeric to prevent recipe imputation errors ---
  # Recipes are strict about type. If training data was integer but imputation
  # adds decimals (median/mean), applying it to integer test data crashes.
  if (is.data.frame(newdata)) {
    newdata[] <- lapply(newdata, function(x) {
      if (is.integer(x)) as.numeric(x) else x
    })
  }

  # 2. preprocessing via recipe -------------------------------------------
  if (is.null(object$preprocessor)) {
    stop("No preprocessing recipe found in fastml object.")
  }

  # Grouping and ordering columns only shaped the resamples and are never
  # predictors, so new data may omit them; drop them when present.
  if (is.data.frame(newdata)) {
    structural_cols <- intersect(fastml_recipe_structural_cols(object$preprocessor), names(newdata))
    if (length(structural_cols) > 0) {
      newdata <- newdata[, setdiff(names(newdata), structural_cols), drop = FALSE]
    }
  }

  # Pass full data to bake; the recipe handles label removal via step_rm
  new_proc <- recipes::bake(object$preprocessor, new_data = newdata)

  if (!is.null(object$feature_names)) {
    miss <- setdiff(object$feature_names, names(new_proc))
    if (length(miss)) {
      stop("Missing features after preprocessing: ", paste(miss, collapse = ", "))
    }
  }

  # 3. pick prediction type ------------------------------------------------
  predict_type <- switch(type,
                         auto = if (object$task == "classification") "class" else if (object$task == "survival") "survival" else "numeric",
                         prob = {
                           if (object$task != "classification") {
                             warning("Probabilities only for classification; using numeric.")
                             "numeric"
                           } else "prob"
                         },
                         survival = "survival",
                         risk = "risk",
                         type
  )

  # Helper: standardized risk/linear predictor extraction -----------------
  fastml_predict_risk <- function(model, new_data, ...) {
    if (inherits(model, "fastml_native_survival")) {
      native_lp <- tryCatch(
        predict_risk(model, newdata = new_data, ...),
        error = function(e) NULL
      )
      if (!is.null(native_lp)) {
        return(as.numeric(native_lp))
      }
      stop("Risk prediction for this native survival model is not available.", call. = FALSE)
    }

    lp <- tryCatch(
      predict(model, new_data = new_data, type = "linear_pred", ...),
      error = function(e) NULL
    )

    if (is.null(lp)) {
      # Fallback for survival engines without linear_pred (e.g. aorsf / rand_forest):
      # derive cumulative-hazard risk -log(S(t0)) at a training reference time.
      ref_time <- NA_real_
      if (!is.null(object$survival_brier_times) && length(object$survival_brier_times) > 0L) {
        bt_vals <- as.numeric(object$survival_brier_times)
        bt_vals <- bt_vals[is.finite(bt_vals) & bt_vals > 0]
        if (length(bt_vals) > 0L) {
          ref_time <- stats::median(bt_vals)
        }
      }
      if (!is.finite(ref_time) || ref_time <= 0) {
        ref_time <- tryCatch({
          y_col <- workflows::extract_mold(model)$outcomes[[1]]
          if (inherits(y_col, "Surv")) stats::median(as.numeric(y_col[, 1]), na.rm = TRUE) else NA_real_
        }, error = function(e) NA_real_)
      }
      if (!is.finite(ref_time) || ref_time <= 0) ref_time <- 1
      surv_mat <- tryCatch(
        predict_survival(model, newdata = new_data, times = ref_time),
        error = function(e) NULL
      )
      if (!is.null(surv_mat) && nrow(surv_mat) == nrow(new_data) && ncol(surv_mat) >= 1L) {
        s_vals <- as.numeric(surv_mat[, ncol(surv_mat)])
        return(-log(pmax(pmin(s_vals, 1), .Machine$double.eps)))
      }
      stop("This model does not support risk/linear predictor scores.", call. = FALSE)
    }

    vals <- if (is.data.frame(lp) || tibble::is_tibble(lp)) {
      if (".pred" %in% names(lp)) {
        as.numeric(lp$.pred)
      } else if (".pred_lp" %in% names(lp)) {
        as.numeric(lp$.pred_lp)
      } else {
        as.numeric(lp[[1]])
      }
    } else {
      as.numeric(lp)
    }

    # parsnip/censored proportional_hazards and survival_reg default to
    # increasing = TRUE on linear_pred (higher = longer survival / lower risk);
    # negate so higher risk consistently implies worse survival.
    parsnip_fit <- tryCatch(
      workflows::extract_fit_parsnip(model),
      error = function(e) NULL
    )
    if (!is.null(parsnip_fit) &&
        (inherits(parsnip_fit$spec, c("proportional_hazards", "survival_reg")) ||
         inherits(parsnip_fit$fit, c("coxph", "survreg", "coxnet")))) {
      vals <- -vals
    }

    vals
  }

  # Helper: normalize nested model lists into a flat, named list ----------
  normalize_models <- function(mods, engine_names = NULL) {
    if (!is.list(mods)) return(list())
    if (all(vapply(mods, valid_model, logical(1)))) return(mods)

    out <- list()
    for (algo in names(mods)) {
      entry <- mods[[algo]]
      if (inherits(entry, "workflow") || inherits(entry, "fastml_native_survival") || inherits(entry, "fastml_royston")) {
        eng <- tryCatch(engine_names[[algo]], error = function(e) NULL)
        eng <- if (is.null(eng) || length(eng) == 0 || is.na(eng[1])) NULL else eng[1]
        nm  <- if (!is.null(eng)) paste0(algo, " (", eng, ")") else algo
        out[[nm]] <- entry
        next
      }
      if (is.list(entry)) {
        inner_names <- names(entry)
        for (j in seq_along(entry)) {
          wf <- entry[[j]]
          if (!(inherits(wf, "workflow") || inherits(wf, "fastml_native_survival") || inherits(wf, "fastml_royston"))) next
          eng <- if (!is.null(inner_names) && !is.na(inner_names[j]) && nzchar(inner_names[j])) inner_names[j] else NULL
          nm <- if (!is.null(eng)) paste0(algo, " (", eng, ")") else algo
          out[[nm]] <- wf
        }
      }
    }
    out
  }

  resolve_model_names <- function(requested, available) {
    if (length(requested) == 0) return(character())
    avail_set <- unique(available)
    base_map <- stats::setNames(avail_set, sub(" \\(.*\\)$", "", avail_set))
    vapply(requested, function(nm) {
      if (nm %in% avail_set) nm else if (nm %in% names(base_map)) base_map[[nm]] else NA_character_
    }, character(1))
  }

  # Helper: check if object is a valid model type for prediction

  valid_model <- function(x) {
    inherits(x, "workflow") ||
      inherits(x, "fastml_native_survival") ||
      inherits(x, "fastml_royston")
  }

  # 4. choose which workflows to use ---------------------------------------
  all_mods <- normalize_models(object$models, object$engine_names)
  if (!length(all_mods) || !all(vapply(all_mods, valid_model, logical(1)))) {
    stop("No valid `models` slot in fastml object.")
  }

  if (!is.null(model_name)) {
    resolved <- fastml_filter_model_names(
      available = names(all_mods),
      requested = model_name,
      best_names = fastml_best_model_keys(object)
    )
    to_predict <- all_mods[resolved]
  } else {
    bm <- object$best_model
    if (inherits(bm, "workflow") || inherits(bm, "fastml_native_survival") || inherits(bm, "fastml_royston")) {
      to_predict <- list(bm)
      best_keys_fallback <- fastml_best_model_keys(object)
      names(to_predict) <- if (length(best_keys_fallback) == 1L) best_keys_fallback else "best_model"
    } else if (is.list(bm) && all(sapply(bm, valid_model))) {
      to_predict <- bm
    } else {
      to_predict <- all_mods
    }
  }

  # 5. run predictions ------------------------------------------------------
  preds <- lapply(names(to_predict), function(nm) {
    wf <- to_predict[[nm]]
    if (verbose) message("Predicting with: ", nm)

    # Workflows and native survival models expect raw data; native handlers bake internally.
    new_data_for_predict <- if (inherits(wf, "fastml_native_survival") || inherits(wf, "workflow")) {
      newdata
    } else {
      new_proc
    }

    if (object$task == "survival") {
      if (identical(predict_type, "survival")) {
        times <- eval_time
        if (is.null(times)) {
          stop("Please supply 'eval_time' when requesting survival probabilities.")
        }
        times <- as.numeric(times)
        times <- sort(unique(times[is.finite(times) & times >= 0]))
        if (length(times) == 0) {
          stop("No valid evaluation times supplied in 'eval_time'.")
        }

        surv_pred <- tryCatch({
          # --- FIX 2: Handle Native vs Workflow Separately ---
          if (inherits(wf, "fastml_native_survival")) {
            # Native helper needs 'newdata'
            predict_survival(wf, newdata = new_data_for_predict, times = times, ...)
          } else {
            # Workflows use standard predict with 'new_data'
            # 1. Get nested tibble prediction
            raw_pred <- predict(wf, new_data = new_data_for_predict, type = "survival", eval_time = times)
            # 2. Convert nested list column to Matrix (Rows=Obs, Cols=Time)
            probs_list <- lapply(raw_pred$.pred, function(x) x$.pred_survival)
            do.call(rbind, probs_list)
          }
        }, error = function(e) {
          stop(sprintf("Failed to obtain survival predictions for model '%s': %s", nm, e$message), call. = FALSE)
        })

        if (is.matrix(surv_pred) && ncol(surv_pred) == length(times)) {
          colnames(surv_pred) <- format(times, trim = TRUE, scientific = FALSE)
        }
        if (!is.null(postprocess_fn)) {
          surv_pred <- postprocess_fn(surv_pred)
        }
        return(surv_pred)
      }

      if (identical(predict_type, "risk")) {
        risk_pred <- tryCatch({
          # --- FIX 3: Map user-facing newdata to internal new_data requirement ---
          fastml_predict_risk(wf, new_data = new_data_for_predict, ...)
        }, error = function(e) {
          stop(sprintf("Failed to obtain risk predictions for model '%s': %s", nm, e$message), call. = FALSE)
        })
        if (!is.null(postprocess_fn)) {
          risk_pred <- postprocess_fn(risk_pred)
        }
        return(as.numeric(risk_pred))
      }

      stop("Unsupported prediction type for survival task: ", predict_type)
    }

    # Standard predictions (Classification / Regression)
    cal <- NULL
    if (isTRUE(calibrated) && !is.null(object$calibrators) && is.list(object$calibrators)) {
      if (!is.null(object$calibrators[[nm]])) {
        cal <- object$calibrators[[nm]]
      } else if (identical(nm, "best_model") && length(object$calibrators) == 1L) {
        cal <- object$calibrators[[1L]]
      }
    }

    thr_entry <- NULL
    if (!is.null(object$class_thresholds) && is.list(object$class_thresholds)) {
      if (!is.null(object$class_thresholds[[nm]])) {
        thr_entry <- object$class_thresholds[[nm]]
      } else if (identical(nm, "best_model") && length(object$class_thresholds) == 1L) {
        thr_entry <- object$class_thresholds[[1L]]
      }
    }

    if (identical(object$task, "classification") && identical(predict_type, "prob")) {
      p <- predict(wf, new_data = new_data_for_predict, type = "prob", ...)
      if (!is.data.frame(p) && !tibble::is_tibble(p)) {
        stop("Unsupported model type for prediction.")
      }
      if (!is.null(cal) && inherits(cal, "fastml_calibrator")) {
        p <- fastml_apply_calibrator(cal, p)
      }
    } else if (identical(object$task, "classification") && identical(predict_type, "class")) {
      was_calibrated_fit <- !identical(object$calibrate_probs %||% "none", "none")
      thr_is_tuned <- !is.null(thr_entry) && is.list(thr_entry) &&
        thr_entry$source %in% c("oof", "in_sample")
      thr_is_nondefault_fixed <- !is.null(thr_entry) && is.list(thr_entry) &&
        identical(thr_entry$source, "fixed") &&
        !is.null(thr_entry$value) && is.finite(thr_entry$value) &&
        abs(thr_entry$value - 0.5) > 1e-12

      # Choose the threshold on the same probability scale as `p_prob`:
      # when calibrated = FALSE on a calibrated fit with a tuned threshold,
      # never apply a calibrated cutoff to raw probabilities.
      active_thr_val <- NA_real_
      use_prob_threshold <- FALSE
      if (isTRUE(calibrated)) {
        use_prob_threshold <- (!is.null(cal) && inherits(cal, "fastml_calibrator")) ||
          (thr_is_tuned && !is.null(thr_entry$value) && is.finite(thr_entry$value)) ||
          thr_is_nondefault_fixed
        if (use_prob_threshold) {
          active_thr_val <- if (!is.null(thr_entry) && is.list(thr_entry) &&
                                !is.null(thr_entry$value) && is.finite(thr_entry$value)) {
            as.numeric(thr_entry$value)
          } else {
            0.5
          }
        }
      } else if (was_calibrated_fit && thr_is_tuned) {
        raw_thr <- thr_entry$raw_value
        if (!is.null(raw_thr) && is.finite(raw_thr)) {
          use_prob_threshold <- TRUE
          active_thr_val <- as.numeric(raw_thr)
        } else {
          warning(
            sprintf(
              paste(
                "No uncalibrated threshold was stored for '%s'; falling back to default",
                "model class predictions because calibrated = FALSE."
              ),
              nm
            ),
            call. = FALSE
          )
          use_prob_threshold <- FALSE
        }
      } else if ((thr_is_tuned && !is.null(thr_entry$value) && is.finite(thr_entry$value)) ||
                 thr_is_nondefault_fixed) {
        use_prob_threshold <- TRUE
        active_thr_val <- as.numeric(thr_entry$value)
      }

      p <- NULL
      if (isTRUE(use_prob_threshold) && is.finite(active_thr_val)) {
        p_prob <- tryCatch(
          predict(wf, new_data = new_data_for_predict, type = "prob", ...),
          error = function(e) NULL
        )
        if (!is.null(p_prob) && is.data.frame(p_prob) && ncol(p_prob) >= 2L) {
          if (!is.null(cal) && inherits(cal, "fastml_calibrator")) {
            p_prob <- fastml_apply_calibrator(cal, p_prob)
          }
          truth_levels <- NULL
          if (!is.null(cal) && !is.null(cal$truth_levels)) {
            truth_levels <- cal$truth_levels
          } else if (!is.null(object$raw_train_data) && !is.null(object$label) &&
                     object$label %in% names(object$raw_train_data) &&
                     is.factor(object$raw_train_data[[object$label]])) {
            truth_levels <- levels(object$raw_train_data[[object$label]])
          }
          prob_cols <- fastml_extract_prob_columns(p_prob)
          if (!is.null(truth_levels) && length(truth_levels) == 2L && length(prob_cols) >= 2L) {
            prob_meta <- fastml_resolve_binary_prob_column(
              prob_cols = prob_cols,
              truth_levels = truth_levels,
              event_class = object$event_class %||% "first"
            )
            prob_col <- prob_meta$prob_col
            pos_cls <- prob_meta$positive_class
            neg_cls <- setdiff(truth_levels, pos_cls)[1]
            if (!is.null(prob_col) && prob_col %in% names(p_prob) &&
                !is.null(pos_cls) && !is.null(neg_cls) && !is.na(neg_cls)) {
              probs_pos <- as.numeric(p_prob[[prob_col]])
              p <- factor(
                ifelse(is.finite(probs_pos),
                       ifelse(probs_pos >= active_thr_val, pos_cls, neg_cls),
                       NA_character_),
                levels = truth_levels
              )
            }
          }
        }
      }

      if (is.null(p)) {
        p_raw <- predict(wf, new_data = new_data_for_predict, type = "class", ...)
        if (is.data.frame(p_raw) || tibble::is_tibble(p_raw)) {
          p <- p_raw$.pred_class
        } else {
          stop("Unsupported model type for prediction.")
        }
      }
    } else {
      p <- predict(wf, new_data = new_data_for_predict, type = predict_type, ...)
      if (is.data.frame(p) || tibble::is_tibble(p)) {
        p <- switch(predict_type,
                    class   = p$.pred_class,
                    numeric = p$.pred,
                    prob    = p
        )
      } else {
        stop("Unsupported model type for prediction.")
      }
    }
    if (!is.null(postprocess_fn)) {
      p <- postprocess_fn(p)
    }
    p
  })
  names(preds) <- names(to_predict)

  # 6. return simple vs. list ---------------------------------------------
  if (length(preds) == 1) {
    return(preds[[1]])
  }
  class(preds) <- "fastml_prediction"
  preds
}
