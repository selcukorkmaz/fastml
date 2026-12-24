#' Internal helpers for piecewise exponential survival models
#'
#' These utilities construct a custom piecewise exponential distribution for
#' flexsurv::flexsurvreg() along with supporting density, distribution,
#' quantile, hazard, and simulation routines. They are internal to fastml.
#'
#' @noRd

fastml_piecewise_make_distribution <- function(breaks = NULL) {
  cuts <- fastml_piecewise_normalize_breaks(breaks)
  n_intervals <- length(cuts) + 1L
  param_names <- c("log_rate", if (n_intervals > 1L) {
    paste0("log_ratio_", seq_len(n_intervals - 1L))
  })
  transforms <- replicate(length(param_names), identity, simplify = FALSE)
  inv_transforms <- transforms

  inits_fun <- function(t) {
    tt <- as.numeric(t)
    tt <- tt[is.finite(tt) & tt > 0]
    base_log_rate <- if (length(tt) == 0L) 0 else log(1 / mean(tt))
    c(base_log_rate, rep(0, length(param_names) - 1L))
  }

  dlist <- list(
    name = "fastml_piecewise_exponential",
    pars = param_names,
    location = "log_rate",
    transforms = transforms,
    inv.transforms = inv_transforms,
    inits = inits_fun
  )

  dfns <- fastml_piecewise_dfns_factory(cuts, param_names)

  aux <- if (length(cuts) > 0L) list(cuts = cuts) else list()

  list(dlist = dlist, dfns = dfns, aux = aux)
}

fastml_piecewise_normalize_breaks <- function(breaks) {
  if (is.null(breaks) || length(breaks) == 0L) {
    return(numeric(0))
  }
  vals <- as.numeric(breaks)
  vals <- vals[is.finite(vals) & vals > 0]
  vals <- sort(unique(vals))
  vals
}

fastml_piecewise_dfns_factory <- function(cuts, param_names) {
  delta_names <- if (length(param_names) > 1L) param_names[-1L] else character(0)

  list(
    d = fastml_piecewise_density_fn(cuts, delta_names),
    p = fastml_piecewise_cdf_fn(cuts, delta_names),
    q = fastml_piecewise_quantile_fn(cuts, delta_names),
    r = fastml_piecewise_random_fn(cuts, delta_names),
    h = fastml_piecewise_hazard_fn(cuts, delta_names),
    H = fastml_piecewise_cumhaz_fn(cuts, delta_names)
  )
}

fastml_piecewise_extract_deltas_list <- function(extra, delta_names) {
  if (length(delta_names) == 0L) {
    return(list())
  }
  lapply(delta_names, function(nm) {
    val <- extra[[nm]]
    if (is.null(val) || length(val) == 0L) {
      0
    } else {
      as.numeric(val)
    }
  })
}

# Scalar helper retained for compatibility with direct unit tests
fastml_piecewise_rates <- function(log_rate, log_ratios) {
  log_rate <- as.numeric(log_rate)
  log_ratios <- as.numeric(log_ratios)

  if (length(log_rate) > 1L) {
    log_ratios <- c(log_rate[-1L], log_ratios)
    log_rate <- log_rate[1L]
  }

  pars <- c(log_rate, log_ratios)
  if (any(!is.finite(pars))) {
    return(rep(NA_real_, length(log_ratios) + 1L))
  }

  base_rate <- exp(log_rate)
  c(base_rate, base_rate * exp(log_ratios))
}

# Build an n x M matrix of per-observation interval log-rates and rates,
# properly vectorizing across observation-level parameters passed by flexsurv.
fastml_piecewise_prepare_vectorized <- function(primary, log_rate, delta_list, cuts) {
  primary <- as.numeric(primary)
  log_rate <- as.numeric(log_rate)
  n_intervals <- length(cuts) + 1L

  all_lens <- c(length(primary), length(log_rate), vapply(delta_list, length, integer(1)))
  if (any(all_lens == 0L)) {
    return(list(
      n = 0L,
      primary = numeric(0),
      log_rates = matrix(numeric(0), nrow = 0L, ncol = n_intervals),
      rates = matrix(numeric(0), nrow = 0L, ncol = n_intervals)
    ))
  }
  n <- max(all_lens)
  primary_vec <- rep_len(primary, n)
  lr_vec <- rep_len(log_rate, n)

  log_rates <- matrix(NA_real_, nrow = n, ncol = n_intervals)
  log_rates[, 1L] <- lr_vec
  if (n_intervals > 1L) {
    for (k in seq_len(n_intervals - 1L)) {
      dk <- if (k <= length(delta_list)) rep_len(delta_list[[k]], n) else rep(0, n)
      log_rates[, k + 1L] <- lr_vec + dk
    }
  }
  bad_row <- apply(log_rates, 1L, function(row) any(!is.finite(row)))
  rates <- exp(log_rates)
  if (any(bad_row)) {
    log_rates[bad_row, ] <- NA_real_
    rates[bad_row, ] <- NA_real_
  }
  list(n = n, primary = primary_vec, log_rates = log_rates, rates = rates)
}

fastml_piecewise_interval_starts <- function(cuts) {
  if (length(cuts) == 0L) {
    return(0)
  }
  c(0, cuts)
}

fastml_piecewise_cumhaz_starts_mat <- function(rates_mat, cuts) {
  n <- nrow(rates_mat)
  n_int <- ncol(rates_mat)
  cumhaz_starts <- matrix(0, nrow = n, ncol = n_int)
  if (n == 0L || n_int <= 1L || length(cuts) == 0L) {
    return(cumhaz_starts)
  }
  seg_lengths <- diff(c(0, cuts))
  m_seg <- min(length(seg_lengths), n_int - 1L)
  for (m in seq_len(m_seg)) {
    cumhaz_starts[, m + 1L] <- cumhaz_starts[, m] + rates_mat[, m] * seg_lengths[m]
  }
  cumhaz_starts
}

fastml_piecewise_cumhaz_vec <- function(times, rates_mat, cuts) {
  n <- length(times)
  res <- rep(NA_real_, n)
  if (n == 0L) {
    return(res)
  }
  row_ok <- !is.na(rates_mat[, 1L])
  idx_valid <- which(row_ok & is.finite(times) & times >= 0)
  if (length(idx_valid) > 0L) {
    tvals <- times[idx_valid]
    interval_idx <- findInterval(tvals, cuts) + 1L
    starts <- fastml_piecewise_interval_starts(cuts)
    cumhaz_starts <- fastml_piecewise_cumhaz_starts_mat(rates_mat[idx_valid, , drop = FALSE], cuts)
    sel <- cbind(seq_along(idx_valid), interval_idx)
    active_rates <- rates_mat[cbind(idx_valid, interval_idx)]
    res[idx_valid] <- cumhaz_starts[sel] + active_rates * (tvals - starts[interval_idx])
  }
  res[row_ok & is.finite(times) & times < 0] <- 0
  res
}

fastml_piecewise_quantile_vec <- function(probs, rates_mat, cuts) {
  n <- length(probs)
  res <- rep(NA_real_, n)
  if (n == 0L) {
    return(res)
  }
  row_ok <- !is.na(rates_mat[, 1L])
  invalid <- row_ok & (!is.finite(probs) | probs < 0 | probs > 1)
  res[invalid] <- NaN
  res[row_ok & is.finite(probs) & probs == 0] <- 0
  res[row_ok & is.finite(probs) & probs == 1] <- Inf

  idx <- which(row_ok & is.finite(probs) & probs > 0 & probs < 1)
  if (length(idx) > 0L) {
    targets <- -log1p(-probs[idx])
    r_sub <- rates_mat[idx, , drop = FALSE]
    cumhaz_starts <- fastml_piecewise_cumhaz_starts_mat(r_sub, cuts)
    starts <- fastml_piecewise_interval_starts(cuts)
    n_int <- ncol(r_sub)
    for (k in seq_along(idx)) {
      tgt <- targets[k]
      ch_ends <- if (n_int > 1L) cumhaz_starts[k, -1L] else numeric(0)
      int_k <- findInterval(tgt, c(ch_ends, Inf)) + 1L
      res[idx[k]] <- starts[int_k] + (tgt - cumhaz_starts[k, int_k]) / r_sub[k, int_k]
    }
  }
  res
}

fastml_piecewise_density_fn <- function(cuts, delta_names) {
  function(x, log_rate, ..., log = FALSE) {
    delta_list <- fastml_piecewise_extract_deltas_list(list(...), delta_names)
    prep <- fastml_piecewise_prepare_vectorized(x, log_rate, delta_list, cuts)
    if (prep$n == 0L) return(numeric(0))
    H <- fastml_piecewise_cumhaz_vec(prep$primary, prep$rates, cuts)
    row_ok <- !is.na(prep$rates[, 1L])
    idx_valid <- which(row_ok & is.finite(prep$primary) & prep$primary >= 0)
    if (isTRUE(log)) {
      out <- rep(NA_real_, prep$n)
      if (length(idx_valid) > 0L) {
        interval_idx <- findInterval(prep$primary[idx_valid], cuts) + 1L
        active_lr <- prep$log_rates[cbind(idx_valid, interval_idx)]
        out[idx_valid] <- active_lr - pmax(H[idx_valid], 0)
      }
      out[row_ok & is.finite(prep$primary) & prep$primary < 0] <- -Inf
      return(out)
    }
    out <- rep(NA_real_, prep$n)
    if (length(idx_valid) > 0L) {
      interval_idx <- findInterval(prep$primary[idx_valid], cuts) + 1L
      active_rates <- prep$rates[cbind(idx_valid, interval_idx)]
      out[idx_valid] <- active_rates * exp(-pmax(H[idx_valid], 0))
    }
    out[row_ok & is.finite(prep$primary) & prep$primary < 0] <- 0
    out
  }
}

fastml_piecewise_cdf_fn <- function(cuts, delta_names) {
  function(q, log_rate, ..., lower.tail = TRUE, log.p = FALSE) {
    delta_list <- fastml_piecewise_extract_deltas_list(list(...), delta_names)
    prep <- fastml_piecewise_prepare_vectorized(q, log_rate, delta_list, cuts)
    if (prep$n == 0L) return(numeric(0))
    H <- fastml_piecewise_cumhaz_vec(prep$primary, prep$rates, cuts)
    if (!isTRUE(lower.tail)) {
      if (isTRUE(log.p)) {
        return(ifelse(is.na(H), NA_real_, -pmax(H, 0)))
      }
      surv <- ifelse(is.na(H), NA_real_, exp(-pmax(H, 0)))
      return(pmin(pmax(surv, 0), 1))
    }
    cdf <- ifelse(is.na(H), NA_real_, -expm1(-pmax(H, 0)))
    cdf <- pmin(pmax(cdf, 0), 1)
    if (isTRUE(log.p)) log(cdf) else cdf
  }
}

fastml_piecewise_quantile_fn <- function(cuts, delta_names) {
  function(p, log_rate, ..., lower.tail = TRUE, log.p = FALSE) {
    delta_list <- fastml_piecewise_extract_deltas_list(list(...), delta_names)
    probs <- as.numeric(p)
    if (isTRUE(log.p)) probs <- exp(probs)
    if (!isTRUE(lower.tail)) probs <- 1 - probs
    prep <- fastml_piecewise_prepare_vectorized(probs, log_rate, delta_list, cuts)
    if (prep$n == 0L) return(numeric(0))
    fastml_piecewise_quantile_vec(prep$primary, prep$rates, cuts)
  }
}

fastml_piecewise_random_fn <- function(cuts, delta_names) {
  function(n, log_rate, ...) {
    n_val <- as.integer(n[1])
    if (is.na(n_val) || n_val <= 0L) {
      return(numeric(0))
    }
    delta_list <- fastml_piecewise_extract_deltas_list(list(...), delta_names)
    u <- stats::runif(n_val)
    prep <- fastml_piecewise_prepare_vectorized(u, log_rate, delta_list, cuts)
    if (prep$n == 0L) return(numeric(0))
    fastml_piecewise_quantile_vec(prep$primary, prep$rates, cuts)
  }
}

fastml_piecewise_hazard_fn <- function(cuts, delta_names) {
  function(x, log_rate, ...) {
    delta_list <- fastml_piecewise_extract_deltas_list(list(...), delta_names)
    prep <- fastml_piecewise_prepare_vectorized(x, log_rate, delta_list, cuts)
    if (prep$n == 0L) return(numeric(0))
    out <- rep(NA_real_, prep$n)
    row_ok <- !is.na(prep$rates[, 1L])
    idx_valid <- which(row_ok & is.finite(prep$primary) & prep$primary >= 0)
    if (length(idx_valid) > 0L) {
      interval_idx <- findInterval(prep$primary[idx_valid], cuts) + 1L
      out[idx_valid] <- prep$rates[cbind(idx_valid, interval_idx)]
    }
    out[row_ok & is.finite(prep$primary) & prep$primary < 0] <- 0
    out
  }
}

fastml_piecewise_cumhaz_fn <- function(cuts, delta_names) {
  function(x, log_rate, ...) {
    delta_list <- fastml_piecewise_extract_deltas_list(list(...), delta_names)
    prep <- fastml_piecewise_prepare_vectorized(x, log_rate, delta_list, cuts)
    if (prep$n == 0L) return(numeric(0))
    fastml_piecewise_cumhaz_vec(prep$primary, prep$rates, cuts)
  }
}
