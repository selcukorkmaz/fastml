# Internal helper to estimate the Nadeau-Bengio fold-overlap ratio
# r = mean(n_assess / n_analysis) from the resampling plan.
fastml_estimate_nb_rho <- function(object) {
  plan <- object$resampling_plan
  if (!is.null(plan)) {
    plan_method <- tryCatch(fastml_resample_method(plan), error = function(e) NULL)
    splits_obj <- tryCatch(fastml_resample_splits(plan), error = function(e) NULL)
    if (!is.null(splits_obj) && is.data.frame(splits_obj) && "splits" %in% names(splits_obj)) {
      ratios <- vapply(splits_obj$splits, function(sp) {
        n_an <- if (identical(plan_method, "boot")) {
          tryCatch(length(unique(as.integer(sp, data = "analysis"))), error = function(e) NA_real_)
        } else {
          tryCatch(nrow(rsample::analysis(sp)), error = function(e) NA_real_)
        }
        n_as <- tryCatch(nrow(rsample::assessment(sp)), error = function(e) NA_real_)
        if (is.finite(n_an) && n_an > 0 && is.finite(n_as) && n_as > 0) {
          n_as / n_an
        } else {
          NA_real_
        }
      }, numeric(1))
      ratios <- ratios[is.finite(ratios)]
      if (length(ratios) > 0L) {
        return(mean(ratios))
      }
    }
    params <- tryCatch(fastml_resample_params(plan), error = function(e) list())
    v_val <- params$v %||% params$outer_folds
    if (!is.null(v_val) && is.numeric(v_val) && is.finite(v_val) && v_val > 1) {
      return(1 / (as.numeric(v_val) - 1))
    }
  }
  0
}

fastml_format_conf_pct <- function(conf_level) {
  pct <- conf_level * 100
  if (abs(pct - round(pct)) < 1e-6) {
    sprintf("%d%%", as.integer(round(pct)))
  } else {
    paste0(sub("\\.?0+$", "", sprintf("%.2f", pct)), "%")
  }
}

#' Paired Statistical Comparison of Resampled Models
#'
#' Compares models trained inside a single \code{\link{fastml}} call using
#' paired fold-level performance metrics. Because cross-validation folds share
#' training observations, a naive paired \emph{t}-test underestimates variance
#' and inflates false-positive rates; by default \code{compare_models()} uses
#' the Nadeau and Bengio (2003) variance-corrected resampled \emph{t}-test
#' (\eqn{\widehat{\mathrm{Var}}(\bar{d}) = (1/J + r) s_d^2}{Var(d_bar) = (1/J + r) * s_d^2},
#' where \eqn{r = \overline{n_{\mathrm{assess}} / n_{\mathrm{analysis}}}}{r = mean(n_assess / n_analysis)}
#' approximates \eqn{\rho / (1 - \rho)}{rho / (1 - rho)}). A paired Wilcoxon
#' signed-rank test (with Hodges-Lehmann location estimate) is also available.
#'
#' @param object A fitted \code{fastml} object trained with resampling enabled
#'   (at least two models with fold-level metrics).
#' @param metric Character string naming the metric to compare. Defaults to the
#'   primary selection metric stored in \code{object$metric}.
#' @param reference Controls which model pairs are tested:
#'   \describe{
#'     \item{\code{"best"}}{(Default) Compares the selected best model against
#'       every other trained model.}
#'     \item{\code{"all"}}{Performs all pairwise comparisons among trained models.}
#'     \item{Model name}{A specific \code{"algorithm (engine)"} key or unique
#'       base algorithm name to use as the reference model.}
#'   }
#' @param method Statistical test to apply to paired fold differences
#'   (\code{model_a - model_b}): \code{"nadeau_bengio"} (default) or
#'   \code{"wilcoxon"}.
#' @param conf_level Confidence level for the difference interval, strictly
#'   between 0 and 1. Default is \code{0.95}.
#' @param p_adjust Method for multiple-testing p-value adjustment passed to
#'   \code{\link[stats]{p.adjust}}. Default is \code{"holm"}.
#' @param ... Additional arguments (currently unused).
#'
#' @return A tibble of class \code{"fastml_comparison"} with one row per tested
#'   model pair and columns \code{model_a}, \code{model_b}, \code{metric},
#'   \code{n_folds}, \code{mean_a}, \code{mean_b}, \code{mean_diff},
#'   \code{estimate} (equal to \code{mean_diff} for \code{"nadeau_bengio"} and
#'   the Hodges-Lehmann pseudomedian for \code{"wilcoxon"}), \code{se_diff}
#'   (\code{NA} for \code{"wilcoxon"}), \code{conf_low}, \code{conf_high},
#'   \code{statistic}, \code{df}, \code{p_value}, \code{p_adj}, and
#'   \code{favors}.
#'
#' @references
#' Nadeau, C., & Bengio, Y. (2003). Inference for the generalization error.
#' \emph{Machine Learning}, 52(3), 239--281.
#'
#' Bouckaert, R. R., & Frank, E. (2004). Evaluating the replicability of
#' significance tests for comparing learning algorithms. \emph{PAKDD 2004},
#' Lecture Notes in Computer Science, 3056, 3--12.
#'
#' @examples
#' fit <- fastml(
#'   data = mtcars,
#'   label = "mpg",
#'   algorithms = c("linear_reg", "xgboost"),
#'   resampling_method = "cv",
#'   folds = 4,
#'   seed = 42
#' )
#' cmp <- compare_models(fit)
#' print(cmp)
#'
#' @importFrom stats pt qt var sd median p.adjust wilcox.test
#' @export
compare_models <- function(object,
                           metric = NULL,
                           reference = "best",
                           method = c("nadeau_bengio", "wilcoxon"),
                           conf_level = 0.95,
                           p_adjust = "holm",
                           ...) {
  if (!inherits(object, "fastml")) {
    stop("The input must be a 'fastml' object.", call. = FALSE)
  }
  method <- match.arg(method)
  if (!is.numeric(conf_level) || length(conf_level) != 1L || !is.finite(conf_level) ||
      conf_level <= 0 || conf_level >= 1) {
    stop("'conf_level' must be a single numeric value strictly between 0 and 1.", call. = FALSE)
  }
  p_adjust <- match.arg(p_adjust, stats::p.adjust.methods)

  metric_use <- if (is.null(metric)) object$metric else as.character(metric)[1]
  folds_all <- collect_metrics(object, source = "folds")
  avail_metrics <- unique(folds_all$.metric)
  if (!(metric_use %in% avail_metrics)) {
    stop(
      sprintf(
        "Metric '%s' not found in fold-level resampling metrics. Available: %s.",
        metric_use,
        paste(avail_metrics, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  folds_df <- folds_all[folds_all$.metric == metric_use, , drop = FALSE]
  avail_models <- unique(folds_df$model)
  if (length(avail_models) < 2L) {
    stop(
      "compare_models() requires at least two models with fold-level resampling metrics.",
      call. = FALSE
    )
  }

  plan_method <- if (!is.null(object$resampling_plan)) {
    tryCatch(fastml_resample_method(object$resampling_plan), error = function(e) NULL)
  } else {
    NULL
  }
  plan_params <- if (!is.null(object$resampling_plan)) {
    tryCatch(fastml_resample_params(object$resampling_plan), error = function(e) list())
  } else {
    list()
  }

  if (identical(method, "nadeau_bengio")) {
    if (identical(plan_method, "boot")) {
      warning(
        paste(
          "Nadeau-Bengio variance correction is approximate for bootstrap resampling",
          "because out-of-bag assessment sets also overlap across replicates."
        ),
        call. = FALSE
      )
    } else if (identical(plan_method, "rolling_origin")) {
      assess_w <- plan_params$assess_window %||% NA_real_
      skip_w <- plan_params$skip %||% 0
      if (is.finite(assess_w) && is.finite(skip_w) && skip_w < (assess_w - 1)) {
        warning(
          paste(
            "Rolling-origin assessment windows overlap (skip < assess_window - 1);",
            "the Nadeau-Bengio variance correction assumes non-overlapping assessment",
            "splits and may underestimate variance."
          ),
          call. = FALSE
        )
      } else {
        warning(
          paste(
            "Nadeau-Bengio variance correction is approximate for rolling-origin",
            "resampling because expanding training windows are non-exchangeable."
          ),
          call. = FALSE
        )
      }
    }
  } else if (identical(method, "wilcoxon")) {
    if (plan_method %in% c("repeatedcv", "boot", "rolling_origin")) {
      warning(
        sprintf(
          paste(
            "Paired Wilcoxon signed-rank test does not adjust for fold overlap under",
            "resampling method '%s'; p-values may be anti-conservative. Consider",
            "method = \"nadeau_bengio\"."
          ),
          plan_method
        ),
        call. = FALSE
      )
    }
  }

  lower_is_better <- fastml_metric_lower_is_better(metric_use)
  rho <- if (identical(method, "nadeau_bengio")) fastml_estimate_nb_rho(object) else NA_real_
  best_keys <- fastml_best_model_keys(object)

  # Rank models by mean fold score for deterministic pair ordering
  model_means <- vapply(avail_models, function(m) {
    mean(folds_df$.estimate[folds_df$model == m], na.rm = TRUE)
  }, numeric(1))
  ord_idx <- if (lower_is_better) order(model_means, na.last = TRUE) else order(-model_means, na.last = TRUE)
  ranked_models <- avail_models[ord_idx]

  pairs <- list()
  if (identical(reference, "all")) {
    for (i in seq_len(length(ranked_models) - 1L)) {
      for (j in seq.int(i + 1L, length(ranked_models))) {
        pairs[[length(pairs) + 1L]] <- c(ranked_models[i], ranked_models[j])
      }
    }
    ref_label <- "all"
  } else {
    if (identical(reference, "best")) {
      ref_candidates <- intersect(best_keys, avail_models)
      if (length(ref_candidates) == 0L) {
        ref_model <- ranked_models[1]
      } else {
        if (length(ref_candidates) > 1L) {
          message(sprintf(
            "Multiple models tied for best (%s); using '%s' as the reference model.",
            paste(ref_candidates, collapse = ", "),
            ref_candidates[1]
          ))
        }
        ref_model <- ref_candidates[1]
      }
    } else {
      ref_candidates <- fastml_filter_model_names(avail_models, reference, best_keys)
      if (length(ref_candidates) > 1L) {
        stop(
          sprintf(
            "Ambiguous 'reference' (%s) matches multiple models: %s. Specify the full 'algorithm (engine)' name.",
            paste(as.character(reference), collapse = ", "),
            paste(ref_candidates, collapse = ", ")
          ),
          call. = FALSE
        )
      }
      ref_model <- ref_candidates[1]
    }
    others <- setdiff(ranked_models, ref_model)
    for (other in others) {
      pairs[[length(pairs) + 1L]] <- c(ref_model, other)
    }
    ref_label <- ref_model
  }

  alpha <- 1 - conf_level
  compare_pair <- function(m_a, m_b) {
    sub_a <- folds_df[folds_df$model == m_a, c("fold", ".estimate"), drop = FALSE]
    sub_b <- folds_df[folds_df$model == m_b, c("fold", ".estimate"), drop = FALSE]
    if (anyDuplicated(sub_a$fold) || anyDuplicated(sub_b$fold)) {
      stop(
        sprintf(
          paste(
            "Duplicate fold labels detected when pairing '%s' and '%s';",
            "cannot align folds unambiguously."
          ),
          m_a, m_b
        ),
        call. = FALSE
      )
    }
    merged <- merge(sub_a, sub_b, by = "fold", suffixes = c("_a", "_b"))
    valid <- is.finite(merged$.estimate_a) & is.finite(merged$.estimate_b)
    merged <- merged[valid, , drop = FALSE]

    n_folds <- nrow(merged)
    if (n_folds == 0L) {
      return(tibble::tibble(
        model_a = m_a, model_b = m_b, metric = metric_use, n_folds = 0L,
        mean_a = NA_real_, mean_b = NA_real_, mean_diff = NA_real_,
        estimate = NA_real_,
        se_diff = NA_real_, conf_low = NA_real_, conf_high = NA_real_,
        statistic = NA_real_, df = NA_real_, p_value = NA_real_,
        favors = NA_character_
      ))
    }

    s_a <- as.numeric(merged$.estimate_a)
    s_b <- as.numeric(merged$.estimate_b)
    d <- s_a - s_b
    mean_a <- mean(s_a)
    mean_b <- mean(s_b)
    mean_d <- mean(d)

    favors_from_est <- function(est_val) {
      if (!is.finite(est_val)) {
        return(NA_character_)
      }
      if (abs(est_val) <= .Machine$double.eps * 100) {
        "tie"
      } else if ((lower_is_better && est_val < 0) || (!lower_is_better && est_val > 0)) {
        m_a
      } else {
        m_b
      }
    }

    if (n_folds < 2L) {
      warning(
        sprintf("Fewer than 2 shared folds between '%s' and '%s'; statistical test skipped.", m_a, m_b),
        call. = FALSE
      )
      return(tibble::tibble(
        model_a = m_a, model_b = m_b, metric = metric_use, n_folds = as.integer(n_folds),
        mean_a = mean_a, mean_b = mean_b, mean_diff = mean_d,
        estimate = mean_d,
        se_diff = NA_real_, conf_low = NA_real_, conf_high = NA_real_,
        statistic = NA_real_, df = NA_real_, p_value = NA_real_,
        favors = favors_from_est(mean_d)
      ))
    }

    if (identical(method, "nadeau_bengio")) {
      df_val <- as.numeric(n_folds - 1L)
      var_d <- stats::var(d)
      se_val <- sqrt((1 / n_folds + rho) * var_d)
      if (!is.finite(se_val) || se_val <= 0) {
        if (abs(mean_d) <= .Machine$double.eps * 100) {
          stat_val <- 0
          p_val <- 1
          ci_lo <- 0
          ci_hi <- 0
        } else {
          stat_val <- sign(mean_d) * Inf
          p_val <- 0
          ci_lo <- mean_d
          ci_hi <- mean_d
        }
      } else {
        stat_val <- mean_d / se_val
        p_val <- 2 * stats::pt(-abs(stat_val), df = df_val)
        crit <- stats::qt(1 - alpha / 2, df = df_val)
        ci_lo <- mean_d - crit * se_val
        ci_hi <- mean_d + crit * se_val
      }
      return(tibble::tibble(
        model_a = m_a, model_b = m_b, metric = metric_use, n_folds = as.integer(n_folds),
        mean_a = mean_a, mean_b = mean_b, mean_diff = mean_d,
        estimate = mean_d,
        se_diff = se_val, conf_low = ci_lo, conf_high = ci_hi,
        statistic = stat_val, df = df_val, p_value = p_val,
        favors = favors_from_est(mean_d)
      ))
    }

    # Paired Wilcoxon signed-rank test (Hodges-Lehmann pseudomedian estimand)
    if (all(abs(d) <= .Machine$double.eps * 100)) {
      est_val <- 0
      stat_val <- 0
      p_val <- 1
      ci_lo <- 0
      ci_hi <- 0
    } else {
      wt <- tryCatch(
        suppressWarnings(stats::wilcox.test(
          s_a, s_b,
          paired = TRUE,
          exact = FALSE,
          conf.int = TRUE,
          conf.level = conf_level
        )),
        error = function(e) NULL
      )
      if (is.null(wt)) {
        # Retry without CI so statistic and p-value are still reported when CI fails.
        wt <- tryCatch(
          suppressWarnings(stats::wilcox.test(
            s_a, s_b,
            paired = TRUE,
            exact = FALSE,
            conf.int = FALSE
          )),
          error = function(e) NULL
        )
      }
      if (is.null(wt)) {
        est_val <- stats::median(d)
        stat_val <- NA_real_
        p_val <- NA_real_
        ci_lo <- NA_real_
        ci_hi <- NA_real_
      } else {
        stat_val <- as.numeric(wt$statistic)[1]
        p_val <- as.numeric(wt$p.value)[1]
        est_val <- if (!is.null(wt$estimate) && length(wt$estimate) >= 1L && is.finite(wt$estimate[1])) {
          as.numeric(wt$estimate)[1]
        } else {
          stats::median(d)
        }
        ci_ok <- !is.null(wt$conf.int) && length(wt$conf.int) >= 2L && all(is.finite(wt$conf.int[1:2]))
        ach_conf <- if (ci_ok) attr(wt$conf.int, "conf.level") else NULL
        if (ci_ok && !is.null(ach_conf) && is.finite(ach_conf) && ach_conf >= (conf_level - 1e-6)) {
          ci_lo <- as.numeric(wt$conf.int[1])
          ci_hi <- as.numeric(wt$conf.int[2])
        } else {
          if (ci_ok && !is.null(ach_conf) && is.finite(ach_conf) && ach_conf < (conf_level - 1e-6)) {
            warning(
              sprintf(
                paste(
                  "Wilcoxon signed-rank interval for '%s' vs '%s' (n_folds = %d) could only",
                  "achieve %.1f%% coverage (< %s requested); setting confidence interval to NA."
                ),
                m_a, m_b, n_folds, ach_conf * 100, fastml_format_conf_pct(conf_level)
              ),
              call. = FALSE
            )
          }
          ci_lo <- NA_real_
          ci_hi <- NA_real_
        }
      }
    }
    tibble::tibble(
      model_a = m_a, model_b = m_b, metric = metric_use, n_folds = as.integer(n_folds),
      mean_a = mean_a, mean_b = mean_b, mean_diff = mean_d,
      estimate = est_val,
      se_diff = NA_real_, conf_low = ci_lo, conf_high = ci_hi,
      statistic = stat_val, df = NA_real_, p_value = p_val,
      favors = favors_from_est(est_val)
    )
  }

  out <- dplyr::bind_rows(lapply(pairs, function(pr) compare_pair(pr[1], pr[2])))
  out$p_adj <- stats::p.adjust(out$p_value, method = p_adjust)
  out <- out[, c(
    "model_a", "model_b", "metric", "n_folds",
    "mean_a", "mean_b", "mean_diff", "estimate", "se_diff",
    "conf_low", "conf_high", "statistic", "df",
    "p_value", "p_adj", "favors"
  )]

  class(out) <- c("fastml_comparison", class(out))
  attr(out, "method") <- method
  attr(out, "metric") <- metric_use
  attr(out, "rho") <- rho
  attr(out, "conf_level") <- conf_level
  attr(out, "p_adjust") <- p_adjust
  attr(out, "lower_is_better") <- lower_is_better
  attr(out, "reference") <- ref_label
  attr(out, "resampling_desc") <- fastml_describe_resampling(object$resampling_plan)
  out
}

#' Print Method for \code{fastml_comparison} Objects
#'
#' @param x A \code{fastml_comparison} object returned by \code{\link{compare_models}}.
#' @param digits Integer number of decimal places for formatted numeric columns.
#'   Default is \code{4}.
#' @param ... Additional arguments passed to \code{print.data.frame}.
#'
#' @return Invisibly returns \code{x}.
#'
#' @examples
#' fit <- fastml(
#'   data = mtcars,
#'   label = "mpg",
#'   algorithms = c("linear_reg", "xgboost"),
#'   resampling_method = "cv",
#'   folds = 4,
#'   seed = 42
#' )
#' cmp <- compare_models(fit)
#' print(cmp, digits = 3)
#'
#' @method print fastml_comparison
#' @export
print.fastml_comparison <- function(x, digits = 4, ...) {
  req_cols <- c("model_a", "model_b", "n_folds", "mean_diff", "conf_low", "conf_high", "p_value", "p_adj", "favors")
  if (!is.data.frame(x) || !all(req_cols %in% names(x))) {
    return(NextMethod())
  }

  method <- attr(x, "method") %||% "nadeau_bengio"
  metric <- attr(x, "metric") %||% ""
  rho <- attr(x, "rho")
  conf_level <- attr(x, "conf_level") %||% 0.95
  p_adjust <- attr(x, "p_adjust") %||% "holm"
  lower_is_better <- isTRUE(attr(x, "lower_is_better"))
  resamp_desc <- attr(x, "resampling_desc") %||% ""

  rho_txt <- if (is.numeric(rho) && length(rho) == 1L && is.finite(rho)) {
    sprintf("%.3f", rho)
  } else {
    "NA"
  }
  method_label <- if (identical(method, "nadeau_bengio")) {
    sprintf("Nadeau-Bengio corrected resampled t-test (r = %s)", rho_txt)
  } else {
    "Paired Wilcoxon signed-rank test (Hodges-Lehmann estimate)"
  }
  dir_label <- if (lower_is_better) "lower is better" else "higher is better"

  cat("fastml Model Comparison\n")
  cat("  Method:     ", method_label, "\n", sep = "")
  cat(sprintf("  Metric:     %s (%s; diff = model_a - model_b)\n", metric, dir_label))
  if (nzchar(resamp_desc)) {
    cat("  Resampling: ", resamp_desc, "\n", sep = "")
  }
  cat(sprintf("  Intervals:  %s CI | p-adjustment: %s\n\n",
              fastml_format_conf_pct(conf_level), p_adjust))

  est_vec <- if ("estimate" %in% names(x)) x$estimate else x$mean_diff
  display_df <- data.frame(
    model_a = x$model_a,
    model_b = x$model_b,
    folds = x$n_folds,
    estimate = round(est_vec, digits),
    ci = ifelse(
      is.finite(x$conf_low) & is.finite(x$conf_high),
      sprintf("[%.*f, %.*f]", digits, x$conf_low, digits, x$conf_high),
      "NA"
    ),
    p_value = format.pval(x$p_value, digits = max(2L, digits - 1L), eps = 1e-4),
    p_adj = format.pval(x$p_adj, digits = max(2L, digits - 1L), eps = 1e-4),
    favors = x$favors,
    stringsAsFactors = FALSE
  )
  if (identical(method, "nadeau_bengio")) {
    names(display_df)[names(display_df) == "estimate"] <- "mean_diff"
  } else {
    names(display_df)[names(display_df) == "estimate"] <- "hl_diff"
  }
  print(display_df, row.names = FALSE, right = FALSE, ...)
  invisible(x)
}

#' Plot Method for \code{fastml_comparison} Objects
#'
#' Produces a horizontal forest plot of paired fold-level metric differences
#' (\code{model_a - model_b}) with confidence intervals from
#' \code{\link{compare_models}}.
#'
#' @param x A \code{fastml_comparison} object returned by \code{\link{compare_models}}.
#' @param ... Additional arguments (currently unused).
#'
#' @return A \code{\link[ggplot2]{ggplot}} object.
#'
#' @examples
#' fit <- fastml(
#'   data = mtcars,
#'   label = "mpg",
#'   algorithms = c("linear_reg", "xgboost"),
#'   resampling_method = "cv",
#'   folds = 4,
#'   seed = 42
#' )
#' cmp <- compare_models(fit)
#' p <- plot(cmp)
#'
#' @method plot fastml_comparison
#' @importFrom ggplot2 ggplot aes geom_vline geom_errorbar geom_point labs theme_minimal theme element_text
#' @export
plot.fastml_comparison <- function(x, ...) {
  if (!inherits(x, "fastml_comparison")) {
    stop("The input must be a 'fastml_comparison' object.", call. = FALSE)
  }
  metric <- attr(x, "metric") %||% x$metric[1]
  method <- attr(x, "method") %||% "nadeau_bengio"
  conf_level <- attr(x, "conf_level") %||% 0.95
  lower_is_better <- isTRUE(attr(x, "lower_is_better"))
  alpha <- 1 - conf_level

  plot_df <- as.data.frame(x)
  if (!("estimate" %in% names(plot_df))) {
    plot_df$estimate <- plot_df$mean_diff
  }
  raw_labels <- paste0(plot_df$model_a, " vs. ", plot_df$model_b)
  wrapped_labels <- stringr::str_wrap(raw_labels, width = 38)
  plot_df$pair_label <- factor(wrapped_labels, levels = rev(unique(wrapped_labels)))
  sig_lbl <- sprintf("Adjusted p < %s", format(signif(alpha, 3), trim = TRUE))
  plot_df$significant <- ifelse(
    !is.finite(plot_df$p_adj),
    "Not tested",
    ifelse(plot_df$p_adj < alpha, sig_lbl, "Not significant")
  )

  method_txt <- if (identical(method, "nadeau_bengio")) {
    "Nadeau-Bengio corrected t-test"
  } else {
    "Paired Wilcoxon test (Hodges-Lehmann)"
  }
  dir_txt <- if (lower_is_better) "negative favors first model" else "positive favors first model"
  x_lbl <- if (identical(method, "nadeau_bengio")) {
    sprintf("Mean fold difference in %s (model_a - model_b)", metric)
  } else {
    sprintf("Hodges-Lehmann difference in %s (model_a - model_b)", metric)
  }

  ggplot2::ggplot(
    plot_df,
    ggplot2::aes(
      x = .data$estimate,
      y = .data$pair_label,
      color = .data$significant
    )
  ) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
    ggplot2::geom_errorbar(
      ggplot2::aes(xmin = .data$conf_low, xmax = .data$conf_high),
      width = 0.2,
      linewidth = 0.8,
      na.rm = TRUE
    ) +
    ggplot2::geom_point(size = 2.8, na.rm = TRUE) +
    ggplot2::labs(
      title = sprintf("Paired Model Comparison (%s)", metric),
      subtitle = sprintf("%s | %s CI (%s)", method_txt, fastml_format_conf_pct(conf_level), dir_txt),
      x = x_lbl,
      y = NULL,
      color = NULL
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom")
}
