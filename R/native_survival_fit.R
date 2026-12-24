# Internal fold-local fitting engine for native survival models.
# Used both inside fastml_guarded_resample_fit() (prepping the recipe and
# fitting strictly on each split's analysis set) and for the final fit on
# train_data.

fastml_create_native_survival_spec <- function(algo_name,
                                               engine_name,
                                               fit_obj,
                                               recipe_obj,
                                               response_col,
                                               label_cols,
                                               time_col,
                                               status_col,
                                               start_col = NULL,
                                               extras = list()) {
  spec <- c(list(
    algo = algo_name,
    engine = if (!is.null(engine_name)) engine_name else NA_character_,
    fit = fit_obj,
    recipe = recipe_obj,
    response = response_col,
    label_cols = label_cols,
    time_col = time_col,
    status_col = status_col,
    start_col = start_col
  ), extras)
  class(spec) <- c("fastml_native_survival", "fastml_model")
  spec
}

fastml_fit_native_survival <- function(algo,
                                       engine,
                                       recipe,
                                       data,
                                       response_col,
                                       label_cols,
                                       time_col,
                                       status_col,
                                       start_col = NULL,
                                       strata_cols = NULL,
                                       engine_args = list(),
                                       seed = 123,
                                       engine_threads = 1L,
                                       label = response_col,
                                       tune_override = NULL) {
  rec_prep <- recipes::prep(recipe, training = data, retain = TRUE)
  baked_train <- recipes::bake(rec_prep, new_data = NULL)
  args_local <- if (is.list(engine_args)) engine_args else list()

  if (identical(algo, "cox_ph")) {
    fit <- call_with_engine_params(
      survival::coxph,
      list(
        formula = stats::as.formula(paste(response_col, "~ .")),
        data = baked_train,
        ties = "efron"
      ),
      args_local
    )
    return(fastml_create_native_survival_spec(
      algo_name = "cox_ph",
      engine_name = engine,
      fit_obj = fit,
      recipe_obj = rec_prep,
      response_col = response_col,
      label_cols = label_cols,
      time_col = time_col,
      status_col = status_col,
      start_col = start_col
    ))
  }

  if (algo %in% c("xgboost", "xgboost_aft")) {
    predictor_cols <- setdiff(names(baked_train), response_col)
    if (length(predictor_cols) == 0L) {
      stop("No predictors available after preprocessing for xgboost survival model.", call. = FALSE)
    }
    predictors <- baked_train[, predictor_cols, drop = FALSE]
    design_mat <- fastml_prepare_xgb_matrix(predictors, predictor_cols)
    if (ncol(design_mat) == 0L) {
      stop("Unable to construct a feature matrix for xgboost survival model.", call. = FALSE)
    }

    time_vec <- as.numeric(data[[time_col]])
    status_vec <- as.numeric(data[[status_col]])
    valid_idx <- is.finite(time_vec) & time_vec > 0 & is.finite(status_vec)
    if (!any(valid_idx)) {
      stop("No valid survival outcomes available for xgboost survival model.", call. = FALSE)
    }
    if (!all(valid_idx)) {
      design_mat <- design_mat[valid_idx, , drop = FALSE]
      time_vec <- time_vec[valid_idx]
      status_vec <- status_vec[valid_idx]
    }
    if (!any(status_vec > 0, na.rm = TRUE)) {
      stop("XGBoost AFT requires at least one observed event.", call. = FALSE)
    }
    if (any(!is.finite(time_vec) | time_vec <= 0)) {
      stop(
        "XGBoost AFT requires strictly positive, finite survival times. Remove or correct invalid times before fitting.",
        call. = FALSE
      )
    }

    # XGBoost's AFT objective models log(Y) = T(x) + sigma * Z and applies
    # the logarithm to the interval bounds internally, so the bounds are
    # supplied on the ORIGINAL time scale.
    lower_bounds <- time_vec
    upper_bounds <- time_vec
    upper_bounds[status_vec <= 0 | !is.finite(status_vec)] <- Inf

    dtrain <- xgboost::xgb.DMatrix(data = design_mat, label = time_vec)
    xgboost::setinfo(dtrain, "label_lower_bound", lower_bounds)
    xgboost::setinfo(dtrain, "label_upper_bound", upper_bounds)

    defaults <- get_default_params(
      "xgboost",
      "survival",
      num_predictors = ncol(design_mat),
      engine = "xgboost"
    )

    max_depth <- defaults$tree_depth
    if (is.null(max_depth) || !is.finite(max_depth)) max_depth <- 6
    max_depth <- as.integer(max(1, round(max_depth)))

    eta <- defaults$learn_rate
    if (is.null(eta) || !is.finite(eta)) eta <- 0.1

    gamma <- defaults$loss_reduction
    if (is.null(gamma) || !is.finite(gamma)) gamma <- 0

    min_child_weight <- defaults$min_n
    if (is.null(min_child_weight) || !is.finite(min_child_weight)) min_child_weight <- 2

    subsample <- defaults$sample_size
    if (is.null(subsample) || !is.finite(subsample)) subsample <- 0.5

    mtry <- defaults$mtry
    if (is.null(mtry) || !is.finite(mtry)) {
      colsample <- 1
    } else {
      colsample <- min(1, max(1, mtry) / max(1, ncol(design_mat)))
    }

    nrounds <- defaults$trees
    if (is.null(nrounds) || !is.finite(nrounds) || nrounds <= 0) nrounds <- 50
    nrounds <- as.integer(max(1, round(nrounds)))

    params <- list(
      objective = "survival:aft",
      eval_metric = "aft-nloglik",
      max_depth = max_depth,
      eta = eta,
      gamma = gamma,
      min_child_weight = min_child_weight,
      subsample = subsample,
      colsample_bytree = colsample,
      aft_loss_distribution = "logistic",
      aft_loss_distribution_scale = 1,
      verbosity = 0
    )

    # Anchor base_score at the median observed time on THIS fold's data so
    # logistic AFT gradients do not underflow while remaining strictly fold-local.
    base_score <- suppressWarnings(stats::median(time_vec, na.rm = TRUE))
    if (is.finite(base_score) && base_score > 0) {
      params$base_score <- base_score
    }

    seed_val <- fastml_normalize_seed(seed)
    if (!is.null(args_local$seed)) {
      seed_val <- args_local$seed[[1]]
      args_local$seed <- NULL
    }

    threads_val <- engine_threads
    if (!is.null(args_local$nthread)) {
      threads_val <- as.integer(args_local$nthread[[1]])
      args_local$nthread <- NULL
    }
    if (!is.null(threads_val) && is.null(params$nthread)) {
      params$nthread <- threads_val
    }

    aft_quantiles <- c(0.25, 0.5, 0.75)
    early_stop <- defaults$stop_iter
    if (!is.null(early_stop) && is.finite(early_stop) && early_stop <= 0) {
      early_stop <- NULL
    }

    extra_args <- list()
    if (length(args_local) > 0L) {
      if (!is.null(args_local$params)) {
        if (!is.list(args_local$params)) {
          stop("Engine parameters for xgboost must provide 'params' as a list.", call. = FALSE)
        }
        params <- merge_engine_args(params, args_local$params)
        args_local$params <- NULL
      }
      if (!is.null(args_local$nrounds)) {
        nrounds <- as.integer(args_local$nrounds[1])
        args_local$nrounds <- NULL
      }
      if (!is.null(args_local$trees)) {
        nrounds <- as.integer(max(1, round(as.numeric(args_local$trees)[1])))
        args_local$trees <- NULL
      }
      if (!is.null(args_local$early_stopping_rounds)) {
        early_stop <- as.integer(args_local$early_stopping_rounds[1])
        args_local$early_stopping_rounds <- NULL
      }
      if (!is.null(args_local$quantiles)) {
        aft_quantiles <- args_local$quantiles
        args_local$quantiles <- NULL
      }
      if (!is.null(args_local$aft_quantiles)) {
        aft_quantiles <- args_local$aft_quantiles
        args_local$aft_quantiles <- NULL
      }
      # Route parsnip aliases and XGBoost booster params into `params` so
      # xgboost >= 3.0 never errors on duplicate top-level vs `params` entries.
      alias_to_param <- c(
        tree_depth = "max_depth",
        learn_rate = "eta",
        loss_reduction = "gamma",
        min_n = "min_child_weight",
        sample_size = "subsample"
      )
      for (anm in names(alias_to_param)) {
        if (!is.null(args_local[[anm]])) {
          params[[alias_to_param[[anm]]]] <- args_local[[anm]]
          args_local[[anm]] <- NULL
        }
      }
      if (!is.null(args_local$mtry)) {
        params$colsample_bytree <- min(1, max(1, as.numeric(args_local$mtry)[1]) / max(1, ncol(design_mat)))
        args_local$mtry <- NULL
      }
      xgb_param_keys <- c(
        "objective", "eval_metric", "max_depth", "eta", "gamma",
        "min_child_weight", "subsample", "colsample_bytree",
        "colsample_bylevel", "colsample_bynode", "lambda", "alpha",
        "max_delta_step", "base_score", "verbosity", "tree_method",
        "aft_loss_distribution", "aft_loss_distribution_scale"
      )
      for (pk in intersect(names(args_local), xgb_param_keys)) {
        params[[pk]] <- args_local[[pk]]
        args_local[[pk]] <- NULL
      }
      extra_args <- merge_engine_args(extra_args, args_local)
    }

    # Apply candidate hyperparameters AFTER engine_params so tune_params always
    # takes precedence over fixed engine defaults/overrides.
    if (!is.null(tune_override) && length(tune_override) > 0L) {
      ov <- as.list(tune_override)
      if (!is.null(ov$trees)) nrounds <- as.integer(max(1, round(as.numeric(ov$trees)[1])))
      if (!is.null(ov$nrounds)) nrounds <- as.integer(max(1, round(as.numeric(ov$nrounds)[1])))
      if (!is.null(ov$tree_depth)) params$max_depth <- as.integer(max(1, round(as.numeric(ov$tree_depth)[1])))
      if (!is.null(ov$max_depth)) params$max_depth <- as.integer(max(1, round(as.numeric(ov$max_depth)[1])))
      if (!is.null(ov$learn_rate)) params$eta <- as.numeric(ov$learn_rate)[1]
      if (!is.null(ov$eta)) params$eta <- as.numeric(ov$eta)[1]
      if (!is.null(ov$loss_reduction)) params$gamma <- as.numeric(ov$loss_reduction)[1]
      if (!is.null(ov$gamma)) params$gamma <- as.numeric(ov$gamma)[1]
      if (!is.null(ov$min_n)) params$min_child_weight <- as.numeric(ov$min_n)[1]
      if (!is.null(ov$min_child_weight)) params$min_child_weight <- as.numeric(ov$min_child_weight)[1]
      if (!is.null(ov$sample_size)) params$subsample <- as.numeric(ov$sample_size)[1]
      if (!is.null(ov$subsample)) params$subsample <- as.numeric(ov$subsample)[1]
      if (!is.null(ov$mtry)) {
        params$colsample_bytree <- min(1, max(1, as.numeric(ov$mtry)[1]) / max(1, ncol(design_mat)))
      }
      if (!is.null(ov$colsample_bytree)) params$colsample_bytree <- as.numeric(ov$colsample_bytree)[1]
      if (!is.null(ov$aft_loss_distribution)) params$aft_loss_distribution <- as.character(ov$aft_loss_distribution)[1]
      if (!is.null(ov$aft_loss_distribution_scale)) params$aft_loss_distribution_scale <- as.numeric(ov$aft_loss_distribution_scale)[1]
    }

    aft_quantiles <- as.numeric(aft_quantiles)
    aft_quantiles <- aft_quantiles[is.finite(aft_quantiles) & aft_quantiles > 0 & aft_quantiles < 1]
    aft_quantiles <- sort(unique(aft_quantiles))
    if (length(aft_quantiles) == 0L) {
      aft_quantiles <- c(0.25, 0.5, 0.75)
    }
    if (!is.finite(nrounds) || nrounds <= 0) {
      stop("xgboost survival requires 'nrounds' > 0.", call. = FALSE)
    }

    train_args <- c(
      list(
        params = params,
        data = dtrain,
        nrounds = nrounds
      ),
      extra_args
    )
    if (!is.null(early_stop) && is.finite(early_stop) && early_stop > 0) {
      has_eval_set <- (!is.null(train_args$evals) && length(train_args$evals) > 0L) ||
        (!is.null(train_args$watchlist) && length(train_args$watchlist) > 0L)
      if (has_eval_set) {
        train_args$early_stopping_rounds <- as.integer(early_stop)
      } else {
        warning(
          "Ignoring 'early_stopping_rounds' for native xgboost_aft because no 'evals' or 'watchlist' was supplied.",
          call. = FALSE
        )
      }
    }

    booster <- fastml_with_seed(seed_val, function() {
      do.call(xgboost::xgb.train, train_args)
    })

    aft_distribution <- params$aft_loss_distribution
    if (is.null(aft_distribution) || !nzchar(as.character(aft_distribution)[1])) {
      aft_distribution <- "logistic"
    }
    aft_scale <- params$aft_loss_distribution_scale
    if (is.null(aft_scale) || !is.finite(aft_scale) || aft_scale <= 0) {
      aft_scale <- 1
    }

    fit <- list(
      booster = booster,
      objective = "survival:aft",
      feature_names = colnames(design_mat),
      aft_distribution = as.character(aft_distribution)[1],
      aft_scale = as.numeric(aft_scale)[1],
      aft_quantiles = aft_quantiles
    )
    class(fit) <- "fastml_xgb_survival"

    extras <- if (!is.null(tune_override)) list(tuned_params = as.list(tune_override)) else list()
    return(fastml_create_native_survival_spec(
      algo_name = "xgboost",
      engine_name = engine,
      fit_obj = fit,
      recipe_obj = rec_prep,
      response_col = response_col,
      label_cols = label_cols,
      time_col = time_col,
      status_col = status_col,
      start_col = start_col,
      extras = extras
    ))
  }

  if (identical(algo, "stratified_cox")) {
    strata_cols_present <- character()
    strata_base_cols <- character()
    strata_info <- list()
    for (sc in strata_cols) {
      source_vals <- NULL
      if (sc %in% names(data)) {
        if (nrow(baked_train) != nrow(data)) {
          stop(
            sprintf(
              paste(
                "Stratification column '%s' cannot be aligned with the training",
                "data because preprocessing changed the number of rows (%d to %d).",
                "Remove the row-altering step or supply the stratifier as a column",
                "that survives preprocessing."
              ),
              sc, nrow(data), nrow(baked_train)
            ),
            call. = FALSE
          )
        }
        source_vals <- data[[sc]]
      } else if (sc %in% names(baked_train)) {
        source_vals <- baked_train[[sc]]
      } else {
        next
      }
      desired_levels <- if (is.factor(source_vals)) {
        levels(droplevels(source_vals))
      } else {
        sort(unique(source_vals))
      }
      desired_levels <- desired_levels[!is.na(desired_levels)]
      if (length(desired_levels) == 0L) {
        next
      }
      strata_factor <- factor(source_vals, levels = desired_levels)
      if (sum(!is.na(strata_factor)) == 0L) {
        stop(sprintf("Stratification column '%s' carries no usable values.", sc), call. = FALSE)
      }
      baked_train[[sc]] <- strata_factor
      strata_cols_present <- c(strata_cols_present, sc)
      base_candidate <- gsub("^strata[._]*", "", sc)
      base_candidate <- gsub("^[._]+", "", base_candidate)
      display_name <- if (nzchar(base_candidate)) base_candidate else sc
      strata_info[[sc]] <- list(
        column = sc,
        display = display_name,
        levels = as.character(desired_levels)
      )
      if (nzchar(base_candidate) && base_candidate %in% names(baked_train)) {
        strata_base_cols <- c(strata_base_cols, base_candidate)
      }
    }
    strata_cols_present <- unique(strata_cols_present)
    strata_base_cols <- unique(strata_base_cols)
    if (length(strata_cols_present) == 0L) {
      stop("Unable to identify usable strata columns after preprocessing for stratified Cox.", call. = FALSE)
    }
    strata_dummy_cols <- character(0)
    for (sc in strata_cols_present) {
      prefix_underscore <- paste0(sc, "_")
      prefix_dot <- paste0(sc, ".")
      matches <- names(baked_train)[startsWith(names(baked_train), prefix_underscore) |
                                      startsWith(names(baked_train), prefix_dot)]
      if (length(matches) > 0L) {
        strata_dummy_cols <- c(strata_dummy_cols, matches)
      }
    }
    strata_dummy_cols <- unique(strata_dummy_cols)
    predictor_cols <- setdiff(
      names(baked_train),
      c(response_col, strata_cols_present, strata_dummy_cols, strata_base_cols)
    )
    rhs_terms <- c(predictor_cols, paste0("strata(", strata_cols_present, ")"))
    formula_rhs <- if (length(rhs_terms) == 0L) "1" else paste(rhs_terms, collapse = " + ")
    f <- stats::as.formula(paste(response_col, "~", formula_rhs))
    fit <- call_with_engine_params(
      survival::coxph,
      list(
        formula = f,
        data = baked_train,
        ties = "efron"
      ),
      args_local
    )
    return(fastml_create_native_survival_spec(
      algo_name = "stratified_cox",
      engine_name = engine,
      fit_obj = fit,
      recipe_obj = rec_prep,
      response_col = response_col,
      label_cols = label_cols,
      time_col = time_col,
      status_col = status_col,
      start_col = start_col,
      extras = list(
        strata_cols = strata_cols_present,
        strata_dummy_cols = strata_dummy_cols,
        strata_info = strata_info,
        strata_base_cols = strata_base_cols
      )
    ))
  }

  if (identical(algo, "survreg")) {
    dist_val <- "weibull"
    if (!is.null(args_local$dist)) {
      dist_val <- args_local$dist
      args_local$dist <- NULL
    }
    fit <- call_with_engine_params(
      survival::survreg,
      list(
        formula = stats::as.formula(paste(response_col, "~ .")),
        data = baked_train,
        dist = dist_val
      ),
      args_local
    )
    return(fastml_create_native_survival_spec(
      algo_name = "survreg",
      engine_name = engine,
      fit_obj = fit,
      recipe_obj = rec_prep,
      response_col = response_col,
      label_cols = label_cols,
      time_col = time_col,
      status_col = status_col,
      start_col = start_col,
      extras = list(distribution = dist_val)
    ))
  }

  if (identical(algo, "parametric_surv")) {
    dist_arg <- args_local$dist
    if (!is.null(dist_arg)) {
      args_local$dist <- NULL
    }
    if (is.null(dist_arg)) {
      dist_arg <- "weibull"
    }
    dist_arg <- tolower(as.character(dist_arg)[1])
    dist_map <- c(
      weibull = "weibull",
      loglogistic = "llogis",
      llogis = "llogis",
      lognormal = "lognormal",
      exponential = "exp",
      exp = "exp"
    )
    label_map <- c(
      weibull = "weibull",
      loglogistic = "loglogistic",
      llogis = "loglogistic",
      lognormal = "lognormal",
      exponential = "exponential",
      exp = "exponential"
    )
    if (!(dist_arg %in% names(dist_map))) {
      stop("Unsupported distribution for parametric_surv. Choose one of 'weibull', 'loglogistic', 'lognormal', or 'exponential'.", call. = FALSE)
    }
    dist_flex <- dist_map[[dist_arg]]
    dist_label <- label_map[[dist_arg]]
    base_args <- list(
      formula = stats::as.formula(paste(response_col, "~ .")),
      data = baked_train,
      dist = dist_flex
    )
    fit <- fastml_fit_flexsurvreg(base_args, args_local)
    extras <- list(
      distribution = dist_flex,
      distribution_label = dist_label
    )
    if (!is.null(time_col) && time_col %in% names(data)) {
      extras$train_times <- data[[time_col]]
    }
    if (!is.null(status_col) && status_col %in% names(data)) {
      extras$train_status <- data[[status_col]]
    }
    extras$train_size <- nrow(baked_train)
    return(fastml_create_native_survival_spec(
      algo_name = "parametric_surv",
      engine_name = engine,
      fit_obj = fit,
      recipe_obj = rec_prep,
      response_col = response_col,
      label_cols = label_cols,
      time_col = time_col,
      status_col = status_col,
      start_col = start_col,
      extras = extras
    ))
  }

  if (identical(algo, "piecewise_exp")) {
    breaks_val <- NULL
    if ("breaks" %in% names(args_local)) {
      breaks_val <- args_local$breaks
      args_local$breaks <- NULL
    }
    if ("cuts" %in% names(args_local) && is.null(breaks_val)) {
      breaks_val <- args_local$cuts
      args_local$cuts <- NULL
    }
    if ("knots" %in% names(args_local) && is.null(breaks_val)) {
      breaks_val <- args_local$knots
      args_local$knots <- NULL
    }
    breaks_val <- fastml_piecewise_normalize_breaks(breaks_val)
    if (length(breaks_val) == 0L) breaks_val <- NULL

    if (is.null(breaks_val)) {
      event_times <- NULL
      if (!is.null(status_col) && status_col %in% names(data) &&
          !is.null(time_col) && time_col %in% names(data)) {
        status_vals <- data[[status_col]]
        time_vals <- data[[time_col]]
        event_idx <- which(is.finite(status_vals) & status_vals == 1)
        if (length(event_idx) > 0L) {
          event_times <- as.numeric(time_vals[event_idx])
          event_times <- event_times[is.finite(event_times) & event_times > 0]
        }
      }
      if (!is.null(event_times) && length(event_times) >= 2L) {
        quantiles <- stats::quantile(
          event_times,
          probs = c(1 / 3, 2 / 3),
          names = FALSE,
          type = 7
        )
        breaks_val <- fastml_piecewise_normalize_breaks(quantiles)
      }
    }

    pw_spec <- fastml_piecewise_make_distribution(breaks_val)
    base_args <- list(
      formula = stats::as.formula(paste(response_col, "~ .")),
      data = baked_train,
      dist = pw_spec$dlist,
      dfns = pw_spec$dfns
    )
    if (length(pw_spec$aux) > 0L) {
      base_args$aux <- pw_spec$aux
    }
    fit <- fastml_fit_flexsurvreg(base_args, args_local)

    extras <- list(
      distribution = "fastml_piecewise_exponential",
      distribution_label = "piecewise exponential",
      breaks = breaks_val
    )
    if (!is.null(time_col) && time_col %in% names(data)) {
      extras$train_times <- data[[time_col]]
    }
    if (!is.null(status_col) && status_col %in% names(data)) {
      extras$train_status <- data[[status_col]]
    }
    spec <- fastml_create_native_survival_spec(
      algo_name = "piecewise_exp",
      engine_name = engine,
      fit_obj = fit,
      recipe_obj = rec_prep,
      response_col = response_col,
      label_cols = label_cols,
      time_col = time_col,
      status_col = status_col,
      start_col = start_col,
      extras = extras
    )
    spec$extras <- extras
    return(spec)
  }

  if (identical(algo, "royston_parmar")) {
    if (!requireNamespace("rstpm2", quietly = TRUE)) {
      stop("Package 'rstpm2' is required for royston_parmar.", call. = FALSE)
    }
    rp_train <- as.data.frame(baked_train)
    if (nrow(rp_train) != nrow(data)) {
      stop(
        sprintf(
          "royston_parmar cannot align survival outcomes because preprocessing changed the number of rows (%d to %d).",
          nrow(data), nrow(rp_train)
        ),
        call. = FALSE
      )
    }
    if (!(response_col %in% names(rp_train)) && response_col %in% names(data)) {
      rp_train[[response_col]] <- data[[response_col]]
    }
    if (length(label_cols) < 2L) {
      stop("royston_parmar requires time and status columns.", call. = FALSE)
    }
    for (lc in label_cols) {
      if (lc %in% names(data)) {
        rp_train[[lc]] <- data[[lc]]
      }
    }
    predictor_cols <- setdiff(names(rp_train), c(response_col, label_cols))
    predictor_terms <- if (length(predictor_cols) == 0L) {
      "1"
    } else {
      paste(paste0("`", predictor_cols, "`"), collapse = " + ")
    }
    label_terms <- paste0("`", label_cols, "`")
    surv_lhs <- if (length(label_cols) == 3L) {
      paste0("survival::Surv(", paste(label_terms, collapse = ", "), ")")
    } else {
      paste0("survival::Surv(", paste(label_terms[1:2], collapse = ", "), ")")
    }
    rp_formula <- stats::as.formula(paste(surv_lhs, "~", predictor_terms))
    df_val <- if (!is.null(args_local$df)) args_local$df else 3

    # rstpm2::stpm2() resolves an internal helper (gsm) from the search path,
    # so attach rstpm2 only for the duration of the fit and restore afterwards.
    fit <- withr::with_package("rstpm2", {
      stpm2_fn <- get("stpm2", envir = asNamespace("rstpm2"))
      base_args <- list(
        formula = rp_formula,
        data = rp_train,
        df = 3,
        penalised = FALSE
      )
      call_with_engine_params(stpm2_fn, base_args, args_local)
    })
    if (!inherits(fit, c("stpm2", "pstpm2"))) {
      stop("rstpm2::stpm2 did not return an 'stpm2' compatible object.", call. = FALSE)
    }
    safe_stat_val <- function(expr) {
      val <- tryCatch(expr, error = function(e) NA_real_)
      if (length(val) == 0L) return(NA_real_)
      as.numeric(val[1])
    }
    return(fastml_create_native_survival_spec(
      algo_name = "royston_parmar",
      engine_name = engine,
      fit_obj = fit,
      recipe_obj = rec_prep,
      response_col = response_col,
      label_cols = label_cols,
      time_col = time_col,
      status_col = status_col,
      start_col = start_col,
      extras = list(
        spline_df = df_val,
        loglik = safe_stat_val(stats::logLik(fit)),
        aic = safe_stat_val(stats::AIC(fit)),
        bic = safe_stat_val(stats::BIC(fit))
      )
    ))
  }

  stop(sprintf("Unsupported native survival algorithm '%s'.", algo), call. = FALSE)
}
