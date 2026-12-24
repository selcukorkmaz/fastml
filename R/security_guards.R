fastml_init_audit_env <- function(enabled = FALSE) {
  env <- new.env(parent = emptyenv())
  env$enabled <- isTRUE(enabled)
  env$log <- list()
  env$unsafe <- FALSE
  env$warnings_emitted <- character()
  env
}

fastml_register_audit <- function(env, message, severity = c("info", "warning"), context = NULL) {
  if (is.null(env) || !is.environment(env)) {
    return(invisible(NULL))
  }
  severity <- match.arg(severity)
  entry <- list(message = message, severity = severity, context = context)
  env$log <- c(env$log, list(entry))
  if (identical(severity, "warning")) {
    env$unsafe <- TRUE
  }
  invisible(entry)
}

fastml_audit_emit_warning <- function(env, message) {
  if (is.null(env) || !is.environment(env) || !isTRUE(env$enabled)) {
    return(invisible(NULL))
  }
  if (message %in% env$warnings_emitted) {
    return(invisible(NULL))
  }
  env$warnings_emitted <- c(env$warnings_emitted, message)
  warning(message, call. = FALSE)
  invisible(NULL)
}

fastml_env_inherits_global <- function(env) {
  if (is.null(env) || !is.environment(env)) {
    return(FALSE)
  }
  current <- env
  while (!identical(current, emptyenv())) {
    if (identical(current, .GlobalEnv)) {
      return(TRUE)
    }
    # Stop before crossing into package namespaces or base: in R every
    # namespace's import chain eventually reaches baseNamespace -> .GlobalEnv,
    # which would falsely flag ordinary package functions like stats::median.
    if (isNamespace(current) ||
        identical(current, baseenv()) ||
        identical(current, .BaseNamespaceEnv)) {
      return(FALSE)
    }
    env_name <- attr(current, "name", exact = TRUE)
    if (is.character(env_name) && length(env_name) == 1L &&
        (grepl("^package:", env_name) || grepl("^imports:", env_name))) {
      return(FALSE)
    }
    parent <- tryCatch(parent.env(current), error = function(...) NULL)
    if (is.null(parent) || identical(parent, current)) {
      break
    }
    current <- parent
  }
  FALSE
}

fastml_global_env_helper_names <- function() {
  c("globalenv", "parent.frame", "sys.frame", "sys.frames", "parent.env")
}

fastml_language_invokes_global_env <- function(expr) {
  if (!is.language(expr)) {
    return(FALSE)
  }

  if (is.symbol(expr)) {
    sym <- as.character(expr)
    return(identical(sym, ".GlobalEnv") || sym %in% fastml_global_env_helper_names())
  }

  if (!is.call(expr)) {
    return(FALSE)
  }

  fn <- expr[[1]]
  helper_names <- fastml_global_env_helper_names()

  if (is.symbol(fn)) {
    fn_name <- as.character(fn)
    if (fn_name %in% helper_names) {
      return(TRUE)
    }
  } else if (is.call(fn)) {
    fn_head <- as.character(fn[[1]])
    if (fn_head %in% c("::", ":::")) {
      ns_symbol <- fn[[3]]
      if (is.symbol(ns_symbol) && as.character(ns_symbol) %in% helper_names) {
        return(TRUE)
      }
    }
  }

  args <- as.list(expr)[-1]
  for (arg in args) {
    if (fastml_language_invokes_global_env(arg)) {
      return(TRUE)
    }
  }

  FALSE
}

fastml_recipe_step_contains_external_reference <- function(step,
                                                           depth = 0,
                                                           max_depth = 6,
                                                           recipe_vars = character()) {
  if (depth > max_depth) {
    return(FALSE)
  }

  if (is.environment(step)) {
    return(fastml_env_inherits_global(step))
  }

  if (is.function(step)) {
    if (fastml_env_inherits_global(environment(step))) {
      return(TRUE)
    }
    return(fastml_recipe_step_contains_external_reference(
      body(step), depth + 1, max_depth, recipe_vars = recipe_vars
    ))
  }

  # Checked before the generic list branch below: data frames and tibbles are
  # themselves lists, so recursing into their columns would report FALSE and the
  # embedded-data pattern this guard targets would never be flagged. Only nested
  # components count as embedded data; the step object handed in at depth 0 is not
  # itself expected to be a data frame.
  if (depth > 0 && (is.data.frame(step) || inherits(step, "tbl_df"))) {
    return(TRUE)
  }

  if (is.list(step)) {
    for (element in step) {
      if (fastml_recipe_step_contains_external_reference(
        element, depth + 1, max_depth, recipe_vars = recipe_vars
      )) {
        return(TRUE)
      }
    }
    return(FALSE)
  }

  if (inherits(step, "quosure")) {
    expr <- tryCatch(rlang::quo_get_expr(step), error = function(...) NULL)
    q_env <- tryCatch(rlang::quo_get_env(step), error = function(...) NULL)
    if (!is.null(expr)) {
      if (fastml_recipe_step_contains_external_reference(
        expr, depth + 1, max_depth, recipe_vars = recipe_vars
      )) {
        return(TRUE)
      }
      # Detect user-authored quosures that dynamically fetch objects by name
      # (e.g. get("global_df")) or reference an external data frame, tibble,
      # matrix, or global numeric summary vector stored in the quosure's environment.
      expr_calls <- tryCatch(all.names(expr, functions = TRUE), error = function(...) character())
      if (any(expr_calls %in% c("get", "mget", "get0", "dynGet"))) {
        return(TRUE)
      }
      if (is.environment(q_env) && !identical(q_env, emptyenv()) &&
          !isNamespace(q_env) && !identical(q_env, baseenv()) &&
          !identical(q_env, .BaseNamespaceEnv)) {
        sym_vars <- setdiff(all.vars(expr), recipe_vars)
        for (sv in sym_vars) {
          if (exists(sv, envir = q_env, inherits = TRUE)) {
            val <- tryCatch(get(sv, envir = q_env, inherits = TRUE), error = function(...) NULL)
            if (is.data.frame(val) || inherits(val, "tbl_df") || is.matrix(val)) {
              return(TRUE)
            }
            if (exists(sv, envir = .GlobalEnv, inherits = FALSE) &&
                is.numeric(val) && length(val) > 1L) {
              return(TRUE)
            }
          }
        }
      }
    }
    return(FALSE)
  }

  if (is.symbol(step)) {
    sym <- as.character(step)
    return(identical(sym, ".GlobalEnv") || sym %in% fastml_global_env_helper_names())
  }

  if (is.character(step)) {
    return(any(step %in% c(".GlobalEnv", fastml_global_env_helper_names())))
  }

  if (is.language(step)) {
    if (fastml_language_invokes_global_env(step)) {
      return(TRUE)
    }
    components <- as.list(step)
    for (component in components) {
      if (fastml_recipe_step_contains_external_reference(
        component, depth + 1, max_depth, recipe_vars = recipe_vars
      )) {
        return(TRUE)
      }
    }
    return(FALSE)
  }

  FALSE
}

fastml_detect_leaky_recipe_steps <- function(recipe) {
  flagged <- character()
  if (is.null(recipe$steps) || length(recipe$steps) == 0) {
    return(flagged)
  }
  recipe_vars <- if (!is.null(recipe$var_info) && "variable" %in% names(recipe$var_info)) {
    as.character(recipe$var_info$variable)
  } else {
    character()
  }
  safe_classes <- c(
    "step_dummy", "step_novel", "step_unknown", "step_zv",
    "step_normalize", "step_center", "step_scale",
    "step_impute_median", "step_impute_knn", "step_impute_bag", "step_naomit",
    "step_upsample", "step_downsample"
  )
  for (idx in seq_along(recipe$steps)) {
    step <- recipe$steps[[idx]]
    label <- if (!is.null(step$id)) step$id else paste0("step_", idx)
    if (inherits(step, safe_classes)) {
      next
    }
    if (fastml_recipe_step_contains_external_reference(step, recipe_vars = recipe_vars)) {
      flagged <- c(flagged, label)
    }
  }
  unique(flagged)
}

# A prepped recipe carries no `trained` flag of its own, so testing
# `recipe$trained` never fires. Trained state is read from the step flags via
# recipes::fully_trained(), with the training-set record `tr_info` as a fallback
# for a prepped recipe that has no steps.
fastml_recipe_is_trained <- function(recipe) {
  if (isTRUE(recipe$trained)) {
    return(TRUE)
  }
  if (!is.null(recipe$tr_info)) {
    return(TRUE)
  }
  isTRUE(tryCatch(recipes::fully_trained(recipe), error = function(...) FALSE))
}

fastml_validate_user_recipe <- function(recipe, audit_env = NULL) {
  if (!inherits(recipe, "recipe")) {
    stop("`recipe` must be a recipes::recipe object.")
  }
  if (fastml_recipe_is_trained(recipe)) {
    stop("Pretrained recipes are not allowed; provide an untrained recipe.")
  }
  leaky_steps <- fastml_detect_leaky_recipe_steps(recipe)
  if (length(leaky_steps) > 0) {
    msg <- paste0(
      "The supplied recipe contains steps that depend on external data: ",
      paste(leaky_steps, collapse = ", "),
      ". Remove or rewrite these steps to avoid leakage."
    )
    stop(msg)
  }
  fastml_register_audit(
    audit_env,
    "Recipe validation completed with no detected leakage references.",
    severity = "info",
    context = "recipe"
  )
  invisible(recipe)
}

# A user-supplied recipe records the class of every column it was built on,
# and prep() refuses training data whose classes differ. fastml coerces
# character columns to factors and integers to doubles before splitting, so a
# recipe built on the caller's own data would be rejected. Undo exactly those
# two coercions for the predictors the recipe covers; any other mismatch is
# the caller's and is left for recipes to report.
fastml_align_to_recipe_ptype <- function(df, recipe, label, task) {
  ptype <- tryCatch(recipes::recipes_ptype(recipe, stage = "prep"), error = function(e) NULL)
  if (is.null(ptype) || is.null(df)) {
    return(df)
  }

  if (task == "classification" && length(label) == 1 &&
      label %in% names(ptype) && !is.factor(ptype[[label]])) {
    stop(
      sprintf(
        paste(
          "The supplied recipe records the outcome '%s' as <%s>, but classification requires a factor outcome.",
          "Convert '%s' to a factor in the data before building the recipe."
        ),
        label, paste(class(ptype[[label]]), collapse = "/"), label
      ),
      call. = FALSE
    )
  }

  cols <- intersect(names(ptype), names(df))
  if (task != "regression") {
    cols <- setdiff(cols, label)
  }
  for (col in cols) {
    recorded <- ptype[[col]]
    current <- df[[col]]
    if (is.character(recorded) && is.factor(current)) {
      df[[col]] <- as.character(current)
    } else if (is.integer(recorded) && is.double(current)) {
      df[[col]] <- as.integer(current)
    }
  }
  df
}

fastml_audit_io_functions <- function() {
  c(
    "read.csv", "read.csv2", "read.table", "readRDS", "load", "scan",
    "source", "file", "gzfile", "bzfile", "xzfile", "unz", "url",
    "readLines", "write.csv", "write.table", "save", "saveRDS"
  )
}

fastml_sandbox_default_packages <- function() {
  c("stats", "utils", "graphics", "grDevices", "methods", "datasets")
}

fastml_populate_sandbox_defaults <- function(env) {
  for (pkg in fastml_sandbox_default_packages()) {
    if (!base::requireNamespace(pkg, quietly = TRUE)) {
      next
    }
    exports <- base::getNamespaceExports(pkg)
    for (nm in exports) {
      if (identical(nm, ".GlobalEnv")) {
        next
      }
      if (!exists(nm, envir = env, inherits = FALSE)) {
        env[[nm]] <- base::getExportedValue(pkg, nm)
      }
    }
  }
}

fastml_fetch_sandbox_function <- function(name) {
  if (exists(name, envir = baseenv(), inherits = FALSE)) {
    return(get(name, envir = baseenv(), inherits = FALSE))
  }
  for (pkg in fastml_sandbox_default_packages()) {
    if (!base::requireNamespace(pkg, quietly = TRUE)) {
      next
    }
    if (name %in% base::getNamespaceExports(pkg)) {
      return(base::getExportedValue(pkg, name))
    }
  }
  NULL
}

fastml_build_sandbox_env <- function(audit_env, context) {
  env <- new.env(parent = baseenv())
  guard_env <- new.env(parent = baseenv())
  guard_env$context <- context

  makeActiveBinding(
    ".GlobalEnv",
    local({
      function(value) {
        stop(sprintf("Sandboxed %s cannot access .GlobalEnv.", context), call. = FALSE)
      }
    }, envir = guard_env),
    env
  )

  env$assign <- function(x, value, pos = -1, envir = as.environment(pos), inherits = FALSE, immediate = TRUE) {
    target <- if (!missing(envir)) envir else as.environment(pos)
    if (identical(target, .GlobalEnv)) {
      stop(sprintf("Sandboxed %s cannot assign into .GlobalEnv.", context), call. = FALSE)
    }
    base::assign(x, value, pos = pos, envir = envir, inherits = inherits, immediate = immediate)
  }
  environment(env$assign) <- guard_env

  env$rm <- function(..., list = character(), pos = -1, envir = as.environment(pos), inherits = FALSE) {
    target <- if (!missing(envir)) envir else as.environment(pos)
    if (identical(target, .GlobalEnv)) {
      stop(sprintf("Sandboxed %s cannot remove objects from .GlobalEnv.", context), call. = FALSE)
    }
    base::rm(..., list = list, pos = pos, envir = envir, inherits = inherits)
  }
  environment(env$rm) <- guard_env

  env$get <- function(x, pos = -1, envir = as.environment(pos), inherits = FALSE) {
    target <- if (!missing(envir)) envir else as.environment(pos)
    if (identical(target, .GlobalEnv)) {
      stop(sprintf("Sandboxed %s cannot read from .GlobalEnv.", context), call. = FALSE)
    }
    base::get(x, pos = pos, envir = envir, inherits = inherits)
  }
  environment(env$get) <- guard_env

  env[["<<-"]] <- function(x, value) {
    stop(sprintf("Sandboxed %s cannot use super-assignment '<<-'.", context), call. = FALSE)
  }
  environment(env[["<<-"]]) <- guard_env

  env[["->>"]] <- function(value, x) {
    stop(sprintf("Sandboxed %s cannot use super-assignment '->>'.", context), call. = FALSE)
  }
  environment(env[["->>"]]) <- guard_env

  fastml_populate_sandbox_defaults(env)

  if (!is.null(audit_env) && isTRUE(audit_env$enabled)) {
    make_audit_wrapper <- function(fun, name, ctx, a_env, register_fn, emit_fn) {
      force(fun)
      force(name)
      force(ctx)
      force(a_env)
      force(register_fn)
      force(emit_fn)
      function(...) {
        msg <- sprintf("fastml audit: %s attempted to call %s(), which may access external resources.", ctx, name)
        register_fn(a_env, msg, severity = "warning", context = ctx)
        emit_fn(a_env, msg)
        fun(...)
      }
    }
    environment(make_audit_wrapper) <- baseenv()

    for (fn_name in fastml_audit_io_functions()) {
      base_fun <- fastml_fetch_sandbox_function(fn_name)
      if (is.null(base_fun)) {
        next
      }
      env[[fn_name]] <- make_audit_wrapper(
        fun = base_fun,
        name = fn_name,
        ctx = context,
        a_env = audit_env,
        register_fn = fastml_register_audit,
        emit_fn = fastml_audit_emit_warning
      )
    }
  }

  env
}

fastml_prepare_sandboxed_function <- function(fn, audit_env, context) {
  if (!is.function(fn)) {
    stop(sprintf("%s must be a function.", context), call. = FALSE)
  }
  if (is.primitive(fn)) {
    stop(sprintf("%s must not be a primitive function.", context), call. = FALSE)
  }
  # Reject explicit namespace-qualified bypasses such as base::`<<-` or base::assign
  disallowed_ns_calls <- c("<<-", "->>", "assign", "rm", "remove", "globalenv")
  has_ns_bypass <- function(expr) {
    if (!is.call(expr)) return(FALSE)
    fn_head <- expr[[1]]
    if (is.call(fn_head) && as.character(fn_head[[1]]) %in% c("::", ":::")) {
      if (length(fn_head) >= 3L && is.symbol(fn_head[[3]]) &&
          as.character(fn_head[[3]]) %in% disallowed_ns_calls) {
        return(TRUE)
      }
    }
    any(vapply(as.list(expr), has_ns_bypass, logical(1)))
  }
  if (has_ns_bypass(body(fn))) {
    stop(
      sprintf("Sandboxed %s cannot invoke namespace-qualified global assignment or removal helpers.", context),
      call. = FALSE
    )
  }
  sandbox_env <- fastml_build_sandbox_env(audit_env, context)
  fn_copy <- fn
  environment(fn_copy) <- sandbox_env
  fn_copy
}

fastml_audit_function_signature <- function(fn, context, audit_env) {
  if (is.null(audit_env) || !isTRUE(audit_env$enabled)) {
    return(invisible(NULL))
  }
  fn_env <- tryCatch(environment(fn), error = function(...) NULL)
  if (fastml_env_inherits_global(fn_env)) {
    msg <- sprintf("fastml audit: %s retains a reference to .GlobalEnv.", context)
    fastml_register_audit(audit_env, msg, severity = "warning", context = context)
    fastml_audit_emit_warning(audit_env, msg)
  }
  if (!is.primitive(fn)) {
    body_symbols <- tryCatch(all.names(body(fn), functions = TRUE), error = function(...) character())
    if (".GlobalEnv" %in% body_symbols) {
      msg <- sprintf("fastml audit: %s references .GlobalEnv, which is disallowed.", context)
      fastml_register_audit(audit_env, msg, severity = "warning", context = context)
      fastml_audit_emit_warning(audit_env, msg)
    }
    io_hits <- intersect(body_symbols, fastml_audit_io_functions())
    if (length(io_hits) > 0) {
      msg <- sprintf(
        "fastml audit: %s references I/O helper(s): %s. External access voids leakage guarantees.",
        context,
        paste(unique(io_hits), collapse = ", ")
      )
      fastml_register_audit(audit_env, msg, severity = "warning", context = context)
      fastml_audit_emit_warning(audit_env, msg)
    }
  }
  invisible(NULL)
}

fastml_run_user_hook <- function(fn, data, context, audit_env, extra_args = list()) {
  fn_prepared <- fastml_prepare_sandboxed_function(fn, audit_env, context)
  fastml_audit_function_signature(fn, context, audit_env)

  data_copy <- if (is.data.frame(data)) {
    data[ , , drop = FALSE]
  } else {
    data
  }

  args <- c(list(data_copy), extra_args)

  pre_globals <- ls(.GlobalEnv, all.names = TRUE)
  pre_vals <- if (length(pre_globals) > 0L) {
    lapply(stats::setNames(pre_globals, pre_globals), function(nm) {
      tryCatch(get(nm, envir = .GlobalEnv, inherits = FALSE), error = function(e) NULL)
    })
  } else {
    list()
  }
  result <- tryCatch({
    do.call(fn_prepared, args)
  }, error = function(e) {
    stop(sprintf("Custom preprocessing step failed while executing %s: %s", context, e$message), call. = FALSE)
  })
  post_globals <- ls(.GlobalEnv, all.names = TRUE)
  added <- setdiff(post_globals, pre_globals)
  removed <- setdiff(pre_globals, post_globals)
  modified <- character(0)
  for (nm in intersect(pre_globals, post_globals)) {
    if (identical(nm, ".Random.seed")) next
    post_val <- tryCatch(get(nm, envir = .GlobalEnv, inherits = FALSE), error = function(e) NULL)
    if (!identical(post_val, pre_vals[[nm]])) {
      modified <- c(modified, nm)
    }
  }
  if (length(added) > 0) {
    rm(list = added, envir = .GlobalEnv)
  }
  if (length(added) > 0 || length(removed) > 0 || length(modified) > 0) {
    msg <- sprintf("Sandboxed %s attempted to modify the global environment.", context)
    fastml_register_audit(audit_env, msg, severity = "warning", context = context)
    stop(msg, call. = FALSE)
  }
  result
}

fastml_validate_custom_hook <- function(hook, context) {
  if (is.list(hook) || is.environment(hook)) {
    fit <- hook$fit
    transform <- hook$transform
  } else {
    fit <- NULL
    transform <- NULL
  }
  if (!is.function(fit) || !is.function(transform)) {
    stop(sprintf("%s must supply both 'fit' and 'transform' functions.", context), call. = FALSE)
  }
  list(fit = fit, transform = transform)
}

fastml_validate_transformed_data <- function(data, context) {
  if (!is.data.frame(data)) {
    stop(sprintf("%s must return a data.frame.", context), call. = FALSE)
  }
  data
}

fastml_process_custom_fit_result <- function(result, context) {
  if (!is.list(result) || is.null(result$state)) {
    stop(sprintf("%s fit must return a list with a 'state' element.", context), call. = FALSE)
  }
  list(
    state = result$state,
    transformed = result$transformed
  )
}
