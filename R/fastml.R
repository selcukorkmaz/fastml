#' Fast Machine Learning Function
#'
#' Trains and evaluates multiple classification, regression, or survival models.
#' The function automatically detects the task based on the target variable type,
#' prevents preprocessing data leakage via guarded resampling, and supports
#' hyperparameter tuning, out-of-fold probability calibration, and threshold
#' optimization.
#'
#' @param data A data frame containing the complete dataset. If both `train_data` and `test_data` are `NULL`, `fastml()` will split this into training and testing sets according to `test_size` and `stratify`. When `group_cols` is supplied, the holdout keeps groups intact; when `block_col` is supplied, the holdout uses the last rows in time order; when both are supplied, the holdout is cut at the latest point that keeps every group intact, so both guarantees hold at once. Defaults to `NULL`.
#' @param train_data A data frame pre-split for model training. If provided, `test_data` must also be supplied, and no internal splitting will occur. Defaults to `NULL`.
#' @param test_data A data frame pre-split for model evaluation. If provided, `train_data` must also be supplied, and no internal splitting will occur. Defaults to `NULL`.
#' @param label A string specifying the name of the target variable. For
#'   survival analysis, supply a character vector with the names of the time and
#'   status columns.
#' @param algorithms A vector of algorithm names to use. Default is \code{"all"} to run all supported algorithms.
#' @param task Character string specifying model type selection. Use "auto" to
#'   let the function detect whether the target is for classification, regression,
#'   or survival based on the data. Survival is detected when `label` is a
#'   character vector of length 2 that matches time and status columns in the data.
#'   You may also explicitly set to "classification", "regression", or "survival".
#' @param test_size A numeric value between 0 and 1 indicating the proportion of the data to use for testing. For grouped holdout, this is applied to the number of groups rather than rows, so the share of rows in the test set depends on the sizes of the groups drawn (for example 0.175 rather than 0.2 when the sampled groups are smaller than average), with a warning when it differs from \code{test_size} by more than \code{test_size_tolerance}; for time-ordered holdout, it selects the final proportion of rows; for grouped time-ordered holdout it is a target that is met as closely as an intact-group cut allows, with a warning when the realized proportion differs from it by more than \code{test_size_tolerance}. Default is \code{0.2}.
#' @param test_size_tolerance A numeric value giving how far the realized test
#'   proportion may fall from \code{test_size} before a warning is issued. This
#'   applies only to the grouped holdouts (with or without \code{block_col}),
#'   where the cut must fall between whole groups and the requested proportion
#'   is therefore a target rather than a constraint. There is no principled value for it, since how
#'   much departure matters depends on the sample size and on how the test
#'   estimate will be used, so it is exposed rather than fixed. The default of
#'   \code{0.05} is a reporting threshold chosen to be small enough to catch a
#'   materially different split while not warning on the rounding that whole
#'   group boundaries inevitably produce. Set it to \code{0} to be told the
#'   realized proportion whenever it differs at all.
#' @param resampling_method A string specifying the resampling method for model evaluation. Default is \code{"cv"}
#'   (cross-validation) for classification/regression. Other options include \code{"none"}, \code{"boot"},
#'   \code{"repeatedcv"}, \code{"validation_split"}, \code{"grouped_cv"}, \code{"blocked_cv"}, \code{"rolling_origin"}, and \code{"nested_cv"}.
#'   For survival tasks, guarded fold-local resampling (\code{"cv"}, \code{"repeatedcv"},
#'   \code{"boot"}, \code{"grouped_cv"}, \code{"blocked_cv"}, \code{"rolling_origin"},
#'   \code{"validation_split"}, or custom \code{resamples}) is supported for both
#'   parsnip-compatible and native survival engines (\code{cox_ph}, \code{stratified_cox},
#'   \code{survreg}, \code{parametric_surv}, \code{piecewise_exp}, \code{royston_parmar},
#'   and \code{xgboost_aft}); \code{"nested_cv"} is not yet supported for survival tasks.
#'   When \code{task} is (or auto-detects as) \code{"survival"} and \code{resampling_method}
#'   is omitted, it defaults to \code{"none"} for backward compatibility; set
#'   \code{resampling_method} explicitly to enable guarded resampling for survival models.
#'   When \code{group_cols} is supplied (without \code{block_col}) and \code{resampling_method} is omitted, it
#'   defaults to \code{"grouped_cv"}, with a message, so that the folds keep groups intact as the holdout does.
#'   Combining \code{group_cols} or \code{block_col} with a method that builds folds from rows (\code{"cv"},
#'   \code{"repeatedcv"}, \code{"boot"}, \code{"validation_split"}, or, for \code{block_col}, \code{"nested_cv"})
#'   issues a warning, because those folds ignore the grouping or the time order.
#' @param folds An integer specifying the number of folds for cross-validation
#'   (default \code{10} for methods containing "cv", \code{25} otherwise).
#'   When \code{resampling_method = "boot"}, this controls the number of
#'   bootstrap resamples.  When \code{resampling_method = "validation_split"},
#'   the proportion held out for validation is derived as \code{1 - 1/folds}.
#' @param repeats Number of times to repeat cross-validation (only applicable for methods like "repeatedcv").
#' @param group_cols Character vector naming one or more grouping columns used when
#'   \code{resampling_method = "grouped_cv"} or when grouped nested cross-validation is desired.
#'   All rows that share the same combination of values remain together in every fold. When
#'   \code{resampling_method} is omitted, supplying \code{group_cols} switches the default from
#'   \code{"cv"} to \code{"grouped_cv"} (announced with a message); if \code{folds} is also omitted
#'   and the training set has fewer groups than the default of 10 folds, one fold per group is used.
#'   An explicit row-wise method such as \code{"cv"} is honoured but warns that its folds share groups
#'   between analysis and assessment sets. The holdout split also keeps groups intact, with
#'   \code{test_size} applied to the number of groups (see \code{test_size}). Columns must exist
#'   in the training data and cannot contain missing values. The default recipe gives these columns the
#'   non-predictor role \code{"grouping"} and removes them before preprocessing, so group identity is never
#'   used as a feature; they are not required in the data passed to \code{predict()}. A user-supplied
#'   \code{recipe} controls roles itself, and \code{fastml()} warns when it leaves a grouping column as a predictor.
#' @param strata_cols Optional character vector naming the columns that define
#'   strata for \code{stratified_cox}. When \code{NULL} (the default), columns whose
#'   names begin with \code{"strata"} are used, which is the historical behaviour.
#' @param block_col Single column name that defines the ordering variable for
#'   \code{resampling_method = "blocked_cv"} or \code{"rolling_origin"}. Data must already be sorted in
#'   ascending order by this column to avoid leakage from future observations. Supplying
#'   \code{block_col} does not change \code{resampling_method}, because blocked and rolling folds need
#'   \code{block_size} or \code{initial_window} and \code{assess_window}; with the default \code{"cv"}
#'   (or another row-wise method) \code{fastml()} warns that every fold trains on rows later than some it
#'   assesses. Under \code{"rolling_origin"}, rows that share a \code{block_col} value with the first
#'   assessment row are moved from the analysis set into the assessment set, so that every analysis row
#'   strictly precedes every assessment row. The default recipe
#'   gives this column the non-predictor role \code{"ordering"} and removes it before preprocessing,
#'   so it is not required in the data passed to \code{predict()}; to model a time trend, supply a
#'   \code{recipe} that derives the features you want. When
#'   \code{group_cols} is also supplied, the holdout split is cut at the admissible point
#'   nearest the requested \code{test_size} at which no group spans the cut, so that every
#'   training row precedes every test row and no group appears on both sides; if the groups
#'   are interleaved in time so that no such point exists, \code{fastml()} stops rather than
#'   relaxing either guarantee.
#' @param block_size Positive integer specifying the block size for \code{"blocked_cv"}.
#' @param initial_window Positive integer giving the number of observations in the initial training
#'   window for \code{"rolling_origin"} resampling.
#' @param assess_window Positive integer giving the number of observations in each assessment window for
#'   \code{"rolling_origin"} resampling.
#' @param skip Non-negative integer specifying how many potential rolling windows to skip between
#'   successive resamples when \code{resampling_method = "rolling_origin"}.
#' @param outer_folds Positive integer giving the number of outer folds to use when
#'   \code{resampling_method = "nested_cv"} and no custom \code{resamples} object is supplied.
#' @param event_class A single string. Either "first" or "second" to specify which
#'   level of the binary outcome factor to treat as the positive class (the "event").
#'   For binary classification, "first" treats the first factor level as the positive
#'   class, "second" treats the second level as positive. Use
#'   \code{levels(your_data$outcome)} to check level order before training. Default is "first".
#' @param multiclass_auc For multiclass ROC AUC, the averaging method to use:
#'   `"macro"` (default, tidymodels) or `"macro_weighted"`. Macro weights each
#'   class equally, while macro_weighted weights by class prevalence and can
#'   change model rankings on imbalanced data.
#' @param exclude A character vector specifying the names of the columns to be excluded from the training process.
#'   Exclusion is applied to \code{data} before it is split, or to both \code{train_data} and
#'   \code{test_data} when pre-split data are supplied. Naming a column that is absent from the data
#'   warns, and naming the label is an error. Columns also named in \code{group_cols} or
#'   \code{block_col} are retained, with a message, because splitting and resampling need them; they are
#'   already kept out of the default recipe's predictors.
#' @param recipe A user-defined \code{recipe} object for custom preprocessing. If provided, internal recipe steps (imputation, encoding, scaling) are skipped. The column types the recipe recorded are preserved: character and integer columns the recipe covers are not converted to factors or doubles. A classification outcome must already be a factor when the recipe is built.
#' @param tune_params A named list of candidate tuning values for each algorithm
#'   and engine pair. Example:
#'   \code{list(rand_forest = list(ranger = list(mtry = c(1, 3))))} searches
#'   \code{mtry} at 1 and 3 for the ranger engine.
#'
#'   Every value supplied here is treated as a candidate to be searched, not as
#'   the endpoint of an interval, whatever the number of values given. Writing
#'   \code{min_n = c(20, 50)} searches exactly 20 and 50, and does not
#'   interpolate between them. The grid is widened where necessary so that each
#'   requested value is used, even when it lies outside the package default
#'   range for that parameter.
#'
#'   Values are given on the parameter's natural scale. A learning rate of
#'   \code{0.05} means 0.05, and a penalty of \code{0.01} means 0.01, even
#'   though \pkg{dials} stores these parameters logarithmically. The grid that
#'   was actually searched is recorded in the \code{tuning_grid} component of
#'   the returned object and printed by \code{summary()}, so the specification
#'   supplied here can be checked against the one that was used.
#'
#'   Default is \code{NULL}, in which case the package defaults documented in
#'   \code{\link{availableMethods}} and \code{\link{get_default_params}} are used.
#' @param engine_params A named list of engine-level arguments to pass directly
#'   to the underlying model fitting functions. Use this for fixed settings that
#'   should apply whenever an engine is fitted (for example,
#'   \code{list(royston_parmar = list(rstpm2 = list(link = "PO")))},
#'   \code{list(cox_ph = list(survival = list(ties = "breslow")))}, or
#'   \code{list(rand_forest = list(ranger = list(importance = "impurity")))}).
#'   These arguments are distinct from \code{tune_params}, which define ranges of
#'   hyperparameters to explore during tuning. Default is an empty list.
#' @param metric The performance metric to optimize during training. For
#'   classification, options include \code{"accuracy"}, \code{"roc_auc"},
#'   \code{"logloss"}, \code{"brier_score"}, and \code{"ece"} (plus other class metrics).
#' @param class_threshold For binary classification, controls how class probabilities
#'   are converted into hard class predictions during holdout evaluation and in
#'   \code{\link{predict.fastml}}. The default is \code{0.5} (standard threshold).
#'   Numeric values in (0, 1) set a fixed threshold. Use \code{"auto"} to tune a
#'   threshold to maximize F1 (or the selected class metric), or specify a metric
#'   name (e.g., \code{"sens"}, \code{"spec"}, \code{"precision"}, \code{"f_meas"},
#'   \code{"accuracy"}, \code{"youden"}) to optimize for that metric. When
#'   resampling is enabled, threshold tuning is performed strictly on out-of-fold
#'   predictions to avoid in-sample overfitting; when resampling is disabled
#'   (\code{resampling_method = "none"}), it falls back to in-sample training
#'   predictions with a warning. Use \code{"model"} to keep the model's default
#'   predictions.
#' @param calibrate_probs Character string controlling post-hoc out-of-fold
#'   probability calibration for binary classification models. One of
#'   \code{"none"} (default), \code{"platt"} (logistic / Platt scaling), or
#'   \code{"isotonic"} (isotonic regression via pool-adjacent-violators).
#'   Calibrators are fitted strictly on out-of-fold predictions from guarded
#'   resampling, evaluated on the holdout set, and applied automatically in
#'   \code{\link{predict.fastml}}. Requires binary classification and resampling
#'   (\code{resampling_method != "none"} or supplied \code{resamples}).
#' @param algorithm_engines A named list specifying the engine to use for each algorithm.
#' @param use_parsnip_defaults Logical. If \code{TRUE}, fastml uses parsnip's default
#'   engines instead of fastml's optimized defaults. This provides compatibility with
#'   standard tidymodels behavior. If \code{FALSE} (default), fastml uses its own
#'   curated engine defaults which may differ from parsnip. When engines differ,
#'   a warning is issued unless \code{algorithm_engines} explicitly specifies the engine.
#'   Use \code{print_default_differences()} to see all differences.
#' @param warn_engine_defaults Logical. If \code{TRUE} (default), warns when fastml's
#'   default engine differs from parsnip's default. Set to \code{FALSE} to suppress
#'   these warnings. Warnings are only shown once per algorithm per session.
#' @param n_cores An integer specifying the number of parallel worker processes used to
#'   evaluate resamples and tuning candidates. Default is \code{1} (sequential). This sizes
#'   the worker pool only; it does not change how many threads an individual engine uses,
#'   which is controlled by \code{engine_threads}.
#' @param engine_threads An integer specifying the number of threads passed to engines that
#'   accept a thread count (for example \code{num.threads} for \pkg{ranger},
#'   \code{num_threads} for \pkg{lightgbm}, \code{nthread} for \pkg{xgboost}). Default is
#'   \code{1}. Total CPU demand is approximately \code{n_cores * engine_threads}, so raising
#'   both above the number of available cores will oversubscribe the machine and can be
#'   slower than either alone. Values greater than \code{1} may also make some engines
#'   nondeterministic; a warning is issued where that applies.
#' @param stratify Logical indicating whether to use stratified sampling when splitting the data. Only applied to random holdout splitting. Default is \code{TRUE} for classification and \code{FALSE} for regression.
#' @param impute_method Method for handling missing values. Options include:
#'   \describe{
#'     \item{\code{"medianImpute"}}{Impute missing values using median imputation (recipe-based).}
#'     \item{\code{"knnImpute"}}{Impute missing values using k-nearest neighbors (recipe-based).}
#'     \item{\code{"bagImpute"}}{Impute missing values using bagging (recipe-based).}
#'     \item{\code{"remove"}}{Remove rows with missing values from the data (recipe-based).}
#'     \item{\code{"error"}}{Do not perform imputation; if missing values are detected, stop execution with an error.}
#'     \item{\code{NULL}}{Equivalent to \code{"error"}. No imputation is performed, and the function will stop if missing values are present.}
#'   }
#'   All imputation occurs inside the recipe so the same trained preprocessing
#'   can be applied at prediction time. Default is \code{"error"}.
#' @param encode_categoricals Logical indicating whether to encode categorical variables. Default is \code{TRUE}.
#' @param scaling_methods Vector of scaling methods to apply. Default is \code{c("center", "scale")}.
#' @param balance_method Method to handle class imbalance. One of \code{"none"},
#'   \code{"upsample"}, or \code{"downsample"}. Applied inside the preprocessing
#'   recipe so each resampling split is balanced independently (requires the
#'   \code{themis} package when enabled). Default is \code{"none"}.
#' @param resamples Optional rsample object providing custom resampling splits.
#'   If supplied, \code{resampling_method}, \code{folds}, and \code{repeats} are
#'   ignored.
#' @param summaryFunction A custom classification metric function (passed to
#'   \code{yardstick::new_class_metric()}) for model evaluation. Only supported
#'   for classification tasks. Default is \code{NULL}.
#' @param use_default_tuning Logical. Tuning only runs when resamples are supplied and
#'   \code{tuning_strategy} is not \code{"none"}. If \code{TRUE} and
#'   \code{tune_params} is \code{NULL}, default grids are used; if
#'   \code{tune_params} is provided, those values override/extend defaults. When
#'   \code{FALSE} and no custom parameters are given, models are fitted once with
#'   default settings. If no resamples are available or \code{tuning_strategy =
#'   "none"}, tuning requests are ignored with a warning. Default is \code{FALSE}.
#' @param tuning_strategy A string specifying the tuning strategy. Must be one of
#'   \code{"grid"}, \code{"bayes"}, or \code{"none"}. Default is \code{"grid"}.
#'   If custom \code{tune_params} are provided while \code{tuning_strategy = "none"},
#'   they will be ignored with a warning.
#' @param tuning_iterations Number of iterations for Bayesian tuning. Ignored when
#'   \code{tuning_strategy} is not \code{"bayes"}. Validation of this argument only
#'   occurs for the Bayesian strategy. Default is \code{10}.
#' @param tuning_complexity Character string specifying a tuning complexity preset
#'   that controls grid density and parameter range width. One of:
#'   \describe{
#'     \item{\code{"quick"}}{Minimal tuning (2 levels/param, ~32 combinations for 5 params).
#'       Best for: prototyping, debugging, time-constrained scenarios.}
#'     \item{\code{"balanced"}}{Standard tuning (3 levels/param, ~243 combinations).
#'       Best for: most production use cases. This is the default.}
#'     \item{\code{"thorough"}}{Comprehensive tuning (5 levels/param, ~3,125 combinations).
#'       Best for: final model selection, publications.}
#'     \item{\code{"exhaustive"}}{Maximum coverage (7 levels/param, ~16,807 combinations).
#'       Best for: research, competitions. Consider Bayesian tuning instead.}
#'   }
#'   See \code{\link{print_tuning_presets}} for detailed comparison.
#'   Ignored if \code{grid_levels} is explicitly set.
#' @param grid_levels Integer specifying the number of levels per parameter for
#'   grid search. Higher values create denser grids but increase computation time
#'   exponentially (grid size = levels^n_params). Typical values:
#'   \itemize{
#'     \item 2: Very fast, minimal coverage
#'     \item 3: Balanced (default via \code{tuning_complexity = "balanced"})
#'     \item 5: Thorough coverage
#'     \item 7+: Exhaustive (consider Bayesian tuning instead)
#'   }
#'   If \code{NULL} (default), determined by \code{tuning_complexity}.
#' @param early_stopping Logical indicating whether to use early stopping in Bayesian tuning methods (if supported). Default is \code{FALSE}.
#' @param adaptive Logical indicating whether to use adaptive/racing methods for tuning. Default is \code{FALSE}.
#' @param learning_curve Logical. If TRUE, generate learning curves (performance vs. training size).
#' @param seed An integer value specifying the random seed for reproducibility.
#'   fastml also configures parallel backends for deterministic RNG streams when
#'   possible; some external engines (e.g., h2o, spark, keras) may still be
#'   nondeterministic and will emit a warning.
#' @param verbose Logical; if TRUE, prints progress messages during the training
#'   and evaluation process.
#' @param eval_times Optional numeric vector of evaluation horizons for survival
#'   models. When \code{NULL}, defaults to the median and 75th percentile of the
#'   observed follow-up times (rounded to the dataset's time unit).
#' @param survival_metric_convention Character string specifying which survival
#'   metric conventions to follow. `"fastml"` (default) uses fastml's internal
#'   defaults for evaluation horizons and t_max. `"tidymodels"` uses
#'   `eval_times` as the explicit evaluation grid and applies yardstick-style
#'   Brier/IBS normalization; when `eval_times` is `NULL`, time-dependent Brier
#'   metrics are omitted.
#' @param bootstrap_ci Logical indicating whether bootstrap confidence intervals
#'   should be computed for performance metrics. Applies to all task types.
#'   Defaults to \code{FALSE}.
#'
#'   The estimand is narrow. The model is fitted once and the bootstrap resamples
#'   the fixed vector of held-out predictions, so the interval describes
#'   uncertainty from the evaluation sample \emph{conditional on that fitted
#'   model}. It does not propagate uncertainty from training-data variability,
#'   from tuning, or from any other part of model development, and it is
#'   therefore narrower than an interval that refitted the whole pipeline within
#'   each replicate. Read as ordinary uncertainty about model performance it
#'   overstates precision, which is why it is not computed unless requested.
#'   Computing it also dominates run time, accounting for about 85 percent of
#'   elapsed time on a Cox fit to the \code{rotterdam} data, which falls from
#'   roughly 19 seconds to roughly 2.9 seconds with it disabled.
#' @param bootstrap_samples Integer giving the number of bootstrap resamples to
#'   use when \code{bootstrap_ci = TRUE}. Defaults to 500.
#' @param bootstrap_seed Optional seed passed to the bootstrap procedure used to
#'   estimate confidence intervals. When omitted, defaults to `seed` for
#'   reproducible intervals; set to `NULL` to allow random bootstrap draws.
#' @param at_risk_threshold Numeric value between 0 and 1 used for survival
#'   metrics to determine the last follow-up time (\eqn{t_{max}}). The maximum
#'   time is set to the largest observed time where at least this proportion of
#'   subjects remain at risk.
#' @param audit_mode Logical; if \code{TRUE}, enables runtime auditing of custom
#'   preprocessing hooks and records potentially unsafe behaviour (such as global
#'   environment access or file I/O) while flagging the run as potentially
#'   unsafe.
#' @param store_fold_models Logical. If \code{TRUE}, stores the models trained
#'   on each cross-validation fold (memory intensive). This enables
#'   \code{\link{explain_stability}} to compute feature importance across folds
#'   and assess explanation stability. Default is \code{FALSE}.
#' @importFrom magrittr %>%
#' @importFrom rsample initial_split training testing
#' @importFrom recipes recipe step_impute_median step_impute_knn step_impute_bag step_naomit step_dummy step_center step_scale prep bake all_numeric_predictors all_predictors all_nominal_predictors all_outcomes step_zv step_rm step_novel step_unknown
#' @importFrom dplyr filter pull rename_with mutate across where select all_of
#' @importFrom rlang sym .data
#' @importFrom stats as.formula complete.cases
#' @importFrom janitor make_clean_names
#' @importFrom stringr str_detect
#' @importFrom purrr flatten
#' @details
#' Model selection is based exclusively on resampling metrics (cross-validation
#' or nested CV). The holdout split is reserved for final performance
#' estimation and is never used to choose the best model, mirroring
#' \code{tidymodels::last_fit()} semantics.
#'
#' For multiclass ROC AUC, fastml defaults to macro averaging (tidymodels).
#' Macro treats each class equally, while macro_weighted weights by class
#' prevalence and can change model rankings on imbalanced data. Keep the same
#' setting when comparing runs.
#'
#' \subsection{Tuning: Speed vs Robustness Trade-offs}{
#'
#' Hyperparameter tuning involves a fundamental trade-off between computational
#' cost and the likelihood of finding optimal hyperparameters. fastml provides
#' presets via \code{tuning_complexity} to make this trade-off explicit:
#'
#' \tabular{lllll}{
#'   \strong{Level} \tab \strong{Grid Size*} \tab \strong{Time} \tab \strong{Quality} \tab \strong{Use Case} \cr
#'   quick \tab ~32 \tab ~1x \tab Low \tab Prototyping, debugging \cr
#'   balanced \tab ~243 \tab ~10x \tab Medium \tab Most production use \cr
#'   thorough \tab ~3,125 \tab ~100x \tab High \tab Final models, papers \cr
#'   exhaustive \tab ~16,807 \tab ~1000x \tab Very High \tab Research, competitions \cr
#' }
#' *Grid size shown for 5 tunable parameters (levels^5)
#'
#' \strong{Recommendations:}
#' \itemize{
#'   \item Start with \code{tuning_complexity = "quick"} during development
#'   \item Use \code{"balanced"} (default) for most production pipelines
#'   \item Switch to \code{"thorough"} for final model selection
#'   \item Consider \code{tuning_strategy = "bayes"} instead of exhaustive grid search
#'   \item Enable \code{adaptive = TRUE} for early stopping of poor configurations
#' }
#'
#' Use \code{\link{print_tuning_presets}} to see all presets and
#' \code{\link{estimate_tuning_time}} to estimate runtime before starting.
#' }
#'
#' @section Factor Level Warning:
#' For binary classification, the interpretation of metrics like sensitivity, specificity,
#' and ROC AUC depends on which factor level is treated as the "positive" class (the event
#' of interest). The \code{event_class} parameter controls this:
#' \itemize{
#'   \item \code{"first"} (default): The first factor level is treated as positive
#'   \item \code{"second"}: The second factor level is treated as positive
#' }
#'
#' \strong{Important:} Recipe preprocessing steps like \code{step_other()} or
#' \code{step_unknown()} can modify factor levels, potentially changing which level
#' is "first" or "second". Always verify factor levels after preprocessing.
#'
#' To ensure consistent behavior, explicitly set factor levels before calling fastml:
#' \preformatted{
#' # Ensure "positive" is the second level (event_class = "second")
#' data$outcome <- factor(data$outcome, levels = c("negative", "positive"))
#'
#' # Or ensure "positive" is the first level (event_class = "first")
#' data$outcome <- factor(data$outcome, levels = c("positive", "negative"))
#' }
#'
#' @return An object of class \code{fastml} containing the best model,
#'   performance metrics, and other information. Among its components,
#'   \code{resampling_plan} records the resampling design that was used,
#'   \code{preprocessor} the preprocessing specification,
#'   \code{oof_predictions} the out-of-fold assessment predictions per model
#'   (when resampling is enabled),
#'   \code{calibrators} any fitted out-of-fold probability calibrators,
#'   \code{class_thresholds} the resolved binary classification thresholds per
#'   model, and
#'   \code{tuning_grid} the tuning grid that was actually searched, listed per
#'   algorithm and engine with each parameter marked as coming from the user or
#'   from the package defaults.
#' @examples
#' # Quick binary classification example using only core Imports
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
#' \donttest{
#' # Example with custom tuning for the ranger engine (Suggests)
#' if (requireNamespace("ranger", quietly = TRUE)) {
#'   tune <- list(
#'     rand_forest = list(
#'       ranger = list(mtry = c(1, 3))
#'     )
#'   )
#'   model <- fastml(
#'     data = iris_bin,
#'     label = "Species",
#'     algorithms = "rand_forest",
#'     tune_params = tune,
#'     use_default_tuning = TRUE,
#'     folds = 3,
#'     seed = 42
#'   )
#'   summary(model)
#' }
#' }
#'
#' @export
fastml <- function(data = NULL,
                   train_data = NULL,
                   test_data = NULL,
                   label,
                   algorithms = "all",
                   task = "auto",
                   test_size = 0.2,
                   test_size_tolerance = 0.05,
                   resampling_method = if (identical(task, "survival")) "none" else "cv",
                   folds = ifelse(grepl("cv", resampling_method), 10, 25),
                   repeats = NULL,
                   group_cols = NULL,
                   block_col = NULL,
                   strata_cols = NULL,
                   block_size = NULL,
                   initial_window = NULL,
                   assess_window = NULL,
                   skip = 0,
                   outer_folds = NULL,
                   event_class = "first",
                   exclude = NULL,
                   recipe = NULL,
                   tune_params = NULL,
                   engine_params = list(),
                   metric = NULL,
                   class_threshold = 0.5,
                   calibrate_probs = "none",
                   algorithm_engines = NULL,
                   use_parsnip_defaults = FALSE,
                   warn_engine_defaults = TRUE,
                   n_cores = 1,
                   engine_threads = 1,
                   stratify = TRUE,
                   impute_method = "error",
                   encode_categoricals = TRUE,
                   scaling_methods = c("center", "scale"),
                   balance_method = "none",
                   resamples = NULL,
                   summaryFunction = NULL,
                   use_default_tuning = FALSE,
                   tuning_strategy = "grid",
                   tuning_iterations = 10,
                   tuning_complexity = "balanced",
                   grid_levels = NULL,
                   early_stopping = FALSE,
                   adaptive = FALSE,
                   learning_curve = FALSE,
                   seed = 123,
                   verbose = FALSE,
                   eval_times = NULL,
                   survival_metric_convention = "fastml",
                   bootstrap_ci = FALSE,
                   bootstrap_samples = 500,
                   bootstrap_seed = NULL,
                   at_risk_threshold = 0.1,
                   audit_mode = FALSE,
                   multiclass_auc = "macro",
                   store_fold_models = FALSE) {

  resampling_method_missing <- missing(resampling_method)
  folds_missing <- missing(folds)
  bootstrap_seed_missing <- missing(bootstrap_seed)
  stratify_missing <- missing(stratify)
  audit_env <- fastml_init_audit_env(audit_mode)

  .fastml_old_seed <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
    get(".Random.seed", envir = .GlobalEnv, inherits = FALSE) else NULL
  .fastml_had_seed <- !is.null(.fastml_old_seed)
  on.exit({
    if (.fastml_had_seed) {
      assign(".Random.seed", .fastml_old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  set.seed(seed)
  if (bootstrap_seed_missing) {
    bootstrap_seed <- seed
  }

  task <- match.arg(task, c("auto", "classification", "regression", "survival"))
  # Recorded before match.arg() forces the argument, since missing() reports
  # FALSE once the formal has been assigned.
  missing_event_class <- missing(event_class)
  event_class <- match.arg(event_class, c("first", "second"))
  calibrate_probs <- fastml_normalize_calibrate_probs(calibrate_probs)
  tuning_strategy <- match.arg(tuning_strategy, c("grid", "bayes", "none"))
  tuning_complexity <- match.arg(tuning_complexity, c("balanced", "quick", "thorough", "exhaustive"))

  # Resolve grid_levels from tuning_complexity if not explicitly set
  if (is.null(grid_levels)) {
    tuning_config <- get_tuning_complexity(tuning_complexity)
    grid_levels <- tuning_config$grid_levels
    # Also update tuning_iterations for Bayesian if using complexity preset
    if (tuning_strategy == "bayes" && missing(tuning_iterations)) {
      tuning_iterations <- tuning_config$bayes_iterations
    }
    if (verbose) {
      message(sprintf("Using '%s' tuning complexity: %d grid levels, %d Bayesian iterations",
                      tuning_complexity, grid_levels, tuning_config$bayes_iterations))
    }
  } else {
    # Validate user-provided grid_levels
    if (!is.numeric(grid_levels) || length(grid_levels) != 1 ||
        grid_levels < 2 || grid_levels != as.integer(grid_levels)) {
      stop("'grid_levels' must be an integer >= 2.", call. = FALSE)
    }
    grid_levels <- as.integer(grid_levels)
    if (verbose) {
      message(sprintf("Using custom grid_levels: %d", grid_levels))
    }
  }

  survival_metric_convention <- fastml_normalize_survival_convention(survival_metric_convention)
  if (is.null(resampling_method)) {
    resampling_method <- "none"
  } else {
    resampling_method <- tolower(resampling_method)
  }
  if (task == "survival" && resampling_method_missing && !identical(resampling_method, "none")) {
    resampling_method <- "none"
  }
  custom_resamples <- !is.null(resamples)

  unsupported_imputers <- c("mice", "missforest", "custom")
  if (!is.null(impute_method) &&
      is.character(impute_method) &&
      tolower(impute_method) %in% unsupported_imputers) {
    stop(
      paste0(
        "Advanced imputation methods ('mice', 'missForest', 'custom') are no longer supported. ",
        "For leak-free predictions, specify a recipe-based imputation step such as ",
        "'medianImpute', 'knnImpute', 'bagImpute', or use `impute_method = \"remove\"`."
      ),
      call. = FALSE
    )
  }

  coerce_count <- function(value, name, allow_zero = FALSE) {
    if (is.null(value)) {
      return(NULL)
    }
    if (!is.numeric(value) || length(value) != 1 || is.na(value)) {
      stop(
        sprintf(
          "'%s' must be a %s integer.",
          name,
          if (allow_zero) "non-negative" else "positive"
        ),
        call. = FALSE
      )
    }
    if (!isTRUE(all.equal(value, round(value)))) {
      stop(
        sprintf(
          "'%s' must be supplied as a whole number.",
          name
        ),
        call. = FALSE
      )
    }
    if (!allow_zero && value <= 0) {
      stop(sprintf("'%s' must be a positive integer.", name), call. = FALSE)
    }
    if (allow_zero && value < 0) {
      stop(sprintf("'%s' must be a non-negative integer.", name), call. = FALSE)
    }
    as.integer(round(value))
  }

  ensure_columns_present <- function(df, cols, arg_label) {
    if (is.null(cols) || length(cols) == 0) {
      return(invisible(NULL))
    }
    missing_cols <- setdiff(cols, colnames(df))
    if (length(missing_cols) > 0) {
      stop(
        sprintf(
          "Column(s) %s required by %s were not found in the training data.",
          paste(missing_cols, collapse = ", "),
          arg_label
        ),
        call. = FALSE
      )
    }
    invisible(NULL)
  }

  if (!is.null(group_cols)) {
    group_cols <- unique(as.character(group_cols))
    group_cols <- group_cols[nzchar(group_cols)]
    if (length(group_cols) == 0) {
      group_cols <- NULL
    }
  }

  if (!is.null(block_col)) {
    block_col <- as.character(block_col)
    block_col <- block_col[nzchar(block_col)]
    if (length(block_col) == 0) {
      block_col <- NULL
    } else if (length(block_col) > 1) {
      stop("'block_col' must be a single column name.", call. = FALSE)
    } else {
      block_col <- block_col[1]
    }
  }

  if (!is.null(repeats) && length(repeats) == 1 && is.na(repeats)) {
    repeats <- NULL
  }
  repeats <- coerce_count(repeats, "repeats")
  block_size <- coerce_count(block_size, "block_size")
  initial_window <- coerce_count(initial_window, "initial_window")
  assess_window <- coerce_count(assess_window, "assess_window")
  outer_folds <- coerce_count(outer_folds, "outer_folds")
  skip <- coerce_count(skip, "skip", allow_zero = TRUE)
  if (is.null(skip)) {
    skip <- 0L
  }

  if (!custom_resamples && identical(resampling_method, "grouped_cv") && is.null(group_cols)) {
    stop("`group_cols` must be provided when `resampling_method = \"grouped_cv\"`.", call. = FALSE)
  }
  if (!custom_resamples && resampling_method %in% c("blocked_cv", "rolling_origin") && is.null(block_col)) {
    stop("`block_col` must be provided for blocked or rolling resampling.", call. = FALSE)
  }
  if (!custom_resamples && identical(resampling_method, "blocked_cv") && is.null(block_size)) {
    stop("`block_size` must be provided when `resampling_method = \"blocked_cv\"`.", call. = FALSE)
  }
  if (!custom_resamples && identical(resampling_method, "rolling_origin") &&
      (is.null(initial_window) || is.null(assess_window))) {
    stop("`initial_window` and `assess_window` must be provided when `resampling_method = \"rolling_origin\"`.", call. = FALSE)
  }
  if (!custom_resamples && identical(resampling_method, "nested_cv") && is.null(outer_folds)) {
    stop("`outer_folds` must be provided when `resampling_method = \"nested_cv\"` unless custom resamples are supplied.", call. = FALSE)
  }
  if (is.null(repeats) && identical(resampling_method, "repeatedcv") && !custom_resamples) {
    repeats <- 1L
  }

  # If explicit train/test provided, ensure both are given
  if (!is.null(train_data) || !is.null(test_data)) {
    if (is.null(train_data) || is.null(test_data)) {
      stop("Both 'train_data' and 'test_data' must be provided together.")
    }
    # use provided splits; require label in both
    data <- NULL  # skip full-data splitting
  } else {
    # require data for splitting
    if (is.null(data)) stop("Either 'data' or both 'train_data' and 'test_data' must be provided.")
  }


  # Determine source for target variable and track whether task detection is pending
  source_data <- if (!is.null(data)) data else train_data
  target_var <- NULL
  pending_auto_detection <- FALSE

  # Auto-detect task if requested, including survival when label has two columns
  if (task == "auto") {
    # survival detection: label is c(time_col, status_col)
    if (is.character(label) && length(label) %in% c(2, 3)) {
      if (!all(label %in% names(source_data))) {
        missing_vars <- setdiff(label, names(source_data))
        stop(paste0(
          "When task='auto' and 'label' has length ",
          length(label),
          ", the specified columns must exist in the data for survival detection. Missing: ",
          paste(missing_vars, collapse = ", ")
        ))
      }
      time_cols <- if (length(label) == 3) label[1:2] else label[1]
      status_col <- label[length(label)]
      time_ok <- all(vapply(time_cols, function(col) is.numeric(source_data[[col]]), logical(1)))
      status_vec <- source_data[[status_col]]
      uniq_status <- unique(status_vec[!is.na(status_vec)])
      status_ok <- is.logical(status_vec) || length(uniq_status) == 2
      if (time_ok && status_ok) {
        task <- "survival"
        target_var <- NULL
      } else {
        stop("Unable to detect survival task automatically: ensure time/start/stop are numeric and status has two unique values.")
      }
    } else {
      if (!(label %in% names(source_data))) {
        stop("Label variable must exist in the data source.")
      }
      pending_auto_detection <- TRUE
    }
  } else {
    # Non-auto: validate label(s) exist and set target_var when applicable
    if (task == "survival") {
      if (!(length(label) %in% c(2, 3)) || !all(label %in% names(source_data))) {
        stop("For survival tasks, 'label' must contain the time/status columns present in the data (length 2 or 3).")
      }
      target_var <- NULL
    } else {
      if (!(label %in% names(source_data))) {
        stop("Label variable must exist in the data source.")
      }
    }
  }

  # Early check: label column(s) must exist in test_data as well when pre-split,
  # and must not contain missing values for non-survival tasks.
  if (is.null(data) && !is.null(test_data)) {
    if (!all(label %in% names(test_data))) {
      stop("Label variable(s) must exist in both 'train_data' and 'test_data'.")
    }
  }
  if (!is.null(label) &&
      length(label) == 1 &&
      task != "survival" &&
      label %in% names(source_data)) {
    missing_targets <- sum(is.na(source_data[[label]]))
    if (missing_targets > 0) {
      stop(
        sprintf(
          "Error: The label variable '%s' contains %d missing values (NA).
          Rows with missing targets cannot be used for training.
          Please filter these rows out before running fastml.",
          label,
          missing_targets
        )
      )
    }
    if (is.null(data) && !is.null(test_data) && label %in% names(test_data)) {
      missing_test_targets <- sum(is.na(test_data[[label]]))
      if (missing_test_targets > 0) {
        stop(
          sprintf(
            "Error: The label variable '%s' in 'test_data' contains %d missing values (NA).
            Rows with missing targets cannot be used for evaluation.
            Please filter these rows out before running fastml.",
            label,
            missing_test_targets
          )
        )
      }
    }
  }

  # determine positive_class after data split when factor levels are available
  positive_class <- NULL
  # ---------------- END TASK DETECTION ----------------

  # The default for an omitted `resampling_method` is evaluated before the task
  # is known, so a survival task detected above still holds "cv" here.
  if (task == "survival" && resampling_method_missing) {
    resampling_method <- "none"
  }

  # The holdout honours `group_cols` and `block_col`; the folds should too.
  # Grouped folds are a safe default, but blocked and rolling folds need
  # `block_size` or window sizes that cannot be guessed, so those only warn.
  grouped_cv_by_default <- FALSE
  if (!custom_resamples) {
    row_wise_methods <- c("cv", "repeatedcv", "boot", "validation_split")
    if (resampling_method_missing && identical(resampling_method, "cv") &&
        !is.null(group_cols) && is.null(block_col)) {
      resampling_method <- "grouped_cv"
      grouped_cv_by_default <- TRUE
      message(
        "`group_cols` was supplied without `resampling_method`, so resampling uses ",
        "grouped cross-validation (`resampling_method = \"grouped_cv\"`) and no group ",
        "appears in both the analysis and assessment sets of a fold. Set ",
        "`resampling_method` explicitly to choose another scheme."
      )
    } else if (!is.null(block_col) &&
               resampling_method %in% c(row_wise_methods, "nested_cv")) {
      warning(
        sprintf(
          paste0(
            "`block_col` orders the holdout split, but `resampling_method = \"%s\"` builds ",
            "folds from randomly chosen rows, so every fold trains on observations later than ",
            "some it is assessed on. Use `resampling_method = \"blocked_cv\"` (with `block_size`) ",
            "or `\"rolling_origin\"` (with `initial_window` and `assess_window`) for time-ordered folds."
          ),
          resampling_method
        ),
        call. = FALSE
      )
    } else if (!is.null(group_cols) && resampling_method %in% row_wise_methods) {
      warning(
        sprintf(
          paste0(
            "`group_cols` keeps groups intact in the holdout split, but `resampling_method = \"%s\"` ",
            "builds folds from rows and ignores the grouping, so groups are shared between ",
            "analysis and assessment sets. Use `resampling_method = \"grouped_cv\"` for grouped folds."
          ),
          resampling_method
        ),
        call. = FALSE
      )
    }
  }


  holdout_mode <- "random"
  if (!is.null(block_col)) {
    holdout_mode <- if (!is.null(group_cols)) "grouped_time" else "time"
  } else if (!is.null(group_cols)) {
    holdout_mode <- "group"
  }

  split_holdout <- function(df, use_strata = FALSE) {
    seed_val <- fastml_normalize_seed(seed)
    if (!is.null(seed_val)) {
      set.seed(seed_val)
    }
    if (use_strata && !identical(holdout_mode, "random")) {
      if (!stratify_missing) {
        warning(
          "Stratified holdout is only supported for random splitting; proceeding without stratification.",
          call. = FALSE
        )
      }
      use_strata <- FALSE
    }

    if (identical(holdout_mode, "time") || identical(holdout_mode, "grouped_time")) {
      if (is.null(block_col) || !block_col %in% names(df)) {
        stop("`block_col` must be present in the data for time-ordered holdout splitting.", call. = FALSE)
      }
      block_vals <- df[[block_col]]
      if (any(is.na(block_vals))) {
        stop(sprintf("Column '%s' contains missing values which are not supported for time-ordered holdout splitting.", block_col), call. = FALSE)
      }
      if (!identical(order(block_vals), seq_len(nrow(df)))) {
        stop(sprintf("Data must be sorted by '%s' in ascending order before time-ordered holdout splitting.", block_col), call. = FALSE)
      }

      n_rows <- nrow(df)
      n_test <- max(1L, floor(n_rows * test_size))
      if (n_rows - n_test < 1L) {
        stop("`test_size` leaves no data for training after time-ordered splitting; reduce `test_size`.", call. = FALSE)
      }
      cut_point <- n_rows - n_test

      if (identical(holdout_mode, "grouped_time")) {
        if (!all(group_cols %in% names(df))) {
          stop("`group_cols` must be present in the data for grouped time-ordered holdout splitting.", call. = FALSE)
        }
        cut_point <- fastml_grouped_time_cut(df, group_cols, cut_point)
        realized <- (n_rows - cut_point) / n_rows
        if (abs(realized - test_size) > test_size_tolerance) {
          warning(
            sprintf(
              "Grouped time-ordered holdout used the nearest cut point that keeps groups intact: the test set holds %.1f%% of rows rather than the requested %.1f%%.",
              realized * 100, test_size * 100
            ),
            call. = FALSE
          )
        }
      }

      test_idx <- seq.int(cut_point + 1L, n_rows)
      train_idx <- seq_len(cut_point)
      return(list(
        train_data = df[train_idx, , drop = FALSE],
        test_data = df[test_idx, , drop = FALSE]
      ))
    }

    if (identical(holdout_mode, "group")) {
      if (is.null(group_cols) || !all(group_cols %in% names(df))) {
        stop("`group_cols` must be present in the data for grouped holdout splitting.", call. = FALSE)
      }
      group_id <- fastml_group_id(df, group_cols)
      if (any(is.na(group_id))) {
        stop("Grouping columns contain missing values, which are not supported for grouped holdout splitting.", call. = FALSE)
      }
      unique_groups <- unique(group_id)
      n_groups <- length(unique_groups)
      n_test_groups <- max(1L, floor(n_groups * test_size))
      if (n_groups - n_test_groups < 1L) {
        stop("`test_size` leaves no groups for training after grouped splitting; reduce `test_size`.", call. = FALSE)
      }
      test_groups <- sample(unique_groups, size = n_test_groups, replace = FALSE)
      in_test <- group_id %in% test_groups
      # `test_size` counts groups here, so the share of rows follows the sizes
      # of the groups drawn.
      realized <- mean(in_test)
      if (abs(realized - test_size) > test_size_tolerance) {
        warning(
          sprintf(
            "Grouped holdout assigned %d of %d groups to the test set, which holds %.1f%% of rows rather than the requested %.1f%%; `test_size` is applied to groups, not rows.",
            n_test_groups, n_groups, realized * 100, test_size * 100
          ),
          call. = FALSE
        )
      }
      return(list(
        train_data = df[!in_test, , drop = FALSE],
        test_data = df[in_test, , drop = FALSE]
      ))
    }

    split <- if (use_strata) {
      rsample::initial_split(
        df,
        prop = 1 - test_size,
        strata = dplyr::all_of(label)
      )
    } else {
      rsample::initial_split(df, prop = 1 - test_size)
    }
    list(
      train_data = rsample::training(split),
      test_data = rsample::testing(split)
    )
  }

  # Validate `exclude` against the columns available and return the columns to
  # drop. It is shared by the `data` path and the `train_data`/`test_data` path.
  resolve_exclude <- function(exclude, available_cols) {
    if (is.null(exclude)) {
      return(character())
    }
    exclude <- unique(as.character(exclude))
    if (any(label %in% exclude)) {
      if (task == "survival") {
        stop("Label variable(s) cannot be excluded: ", paste(label[label %in% exclude], collapse = ", "))
      }
      stop("Label variable cannot be excluded: ", label)
    }
    missing_vars <- setdiff(exclude, available_cols)
    if (length(missing_vars) > 0) {
      warning("Variables not in data: ", paste(missing_vars, collapse = ", "))
      exclude <- setdiff(exclude, missing_vars)
    }
    # Columns named in `group_cols` or `block_col` are needed to split and
    # resample, so they cannot be dropped here. They are already kept out of
    # the default recipe's predictors, which is what excluding them asks for.
    structural_excluded <- intersect(exclude, c(group_cols, block_col))
    if (length(structural_excluded) > 0) {
      message(
        "Column(s) ", paste(structural_excluded, collapse = ", "),
        " are named in `group_cols` or `block_col` and are retained for splitting and ",
        "resampling rather than excluded; they are not used as predictors."
      )
      exclude <- setdiff(exclude, structural_excluded)
    }
    exclude
  }

  provisional_split_used <- FALSE
  # If initial data provided, perform exclusion and checks, then split
  if (!is.null(data)) {
    if (task == "survival") {
      if (!all(label %in% names(data))) {
        stop("The specified label(s) do not exist in the data.")
      }
    } else {
      if (!(label %in% names(data))) {
        stop("The specified label does not exist in the data.")
      }
    }
    exclude <- resolve_exclude(exclude, colnames(data))
    if (length(exclude) > 0) {
      data <- dplyr::select(data, -dplyr::all_of(exclude))
    }
    if (!is.null(impute_method) && impute_method == "error" && anyNA(data)) {
      stop("Data contains NAs and 'impute_method = \"error\"'. Handle missing values first.")
    }

    integer_cols <- names(data)[vapply(data, is.integer, logical(1))]
    label_cols <- if (task == "survival") label else label
    integer_predictors <- setdiff(integer_cols, label_cols)
    if (length(integer_predictors) > 0) {
      low_cardinality <- integer_predictors[vapply(
        data[integer_predictors],
        function(col) length(unique(col[!is.na(col)])) <= 10,
        logical(1)
      )]
      if (length(low_cardinality) > 0) {
        warning(
          paste(
            "Integer predictors are treated as numeric.",
            "If any of these are categorical codes, convert them to factor before calling fastml:",
            paste(low_cardinality, collapse = ", ")
          ),
          call. = FALSE
        )
      }
    }

    data <- data %>%
      dplyr::mutate(
        dplyr::across(where(is.character), as.factor),
        dplyr::across(where(is.integer), as.numeric)
      )

    if (verbose) message("Splitting data into training and test sets...")
    # Split into train/test
    if (pending_auto_detection && task == "auto") {
      split_result <- split_holdout(data, use_strata = FALSE)
      provisional_split_used <- TRUE
    } else if (stratify && task == "classification") {
      split_result <- split_holdout(data, use_strata = TRUE)
    } else {
      split_result <- split_holdout(data, use_strata = FALSE)
    }

    train_data <- split_result$train_data
    test_data  <- split_result$test_data
  } else {
    # Pre-split data: drop the excluded columns from both sets and apply
    # parity validation and coercions matching the single-data path.
    exclude <- resolve_exclude(exclude, union(colnames(train_data), colnames(test_data)))
    if (length(exclude) > 0) {
      train_data <- dplyr::select(train_data, -dplyr::any_of(exclude))
      test_data <- dplyr::select(test_data, -dplyr::any_of(exclude))
    }
    if (is.null(recipe) && !is.null(impute_method) && impute_method == "error" &&
        (anyNA(train_data) || anyNA(test_data))) {
      stop("Data contains NAs and 'impute_method = \"error\"'. Handle missing values first.")
    }
    if (is.null(recipe)) {
      integer_cols <- names(train_data)[vapply(train_data, is.integer, logical(1))]
      label_cols_chk <- label
      integer_predictors <- setdiff(integer_cols, label_cols_chk)
      if (length(integer_predictors) > 0) {
        low_cardinality <- integer_predictors[vapply(
          train_data[integer_predictors],
          function(col) length(unique(col[!is.na(col)])) <= 10,
          logical(1)
        )]
        if (length(low_cardinality) > 0) {
          warning(
            paste(
              "Integer predictors are treated as numeric.",
              "If any of these are categorical codes, convert them to factor before calling fastml:",
              paste(low_cardinality, collapse = ", ")
            ),
            call. = FALSE
          )
        }
      }
      char_cols_train <- names(train_data)[vapply(train_data, is.character, logical(1))]
      for (cc in char_cols_train) {
        train_data[[cc]] <- as.factor(train_data[[cc]])
        if (cc %in% names(test_data)) {
          # Preserve training levels first while keeping novel test levels intact
          # so recipe step_novel() can handle them downstream.
          test_chr <- as.character(test_data[[cc]])
          all_levs <- union(levels(train_data[[cc]]), unique(test_chr[!is.na(test_chr)]))
          test_data[[cc]] <- factor(test_chr, levels = all_levs)
        }
      }
      char_cols_test_only <- setdiff(
        names(test_data)[vapply(test_data, is.character, logical(1))],
        char_cols_train
      )
      for (cc in char_cols_test_only) {
        test_data[[cc]] <- as.factor(test_data[[cc]])
      }
      train_data <- train_data %>%
        dplyr::mutate(dplyr::across(where(is.integer), as.numeric))
      test_data <- test_data %>%
        dplyr::mutate(dplyr::across(where(is.integer), as.numeric))
    }
  }

  # Guard against holdout leakage when custom `resamples` were built on the
  # full (unsplit) dataset instead of strictly on `train_data`.
  if (custom_resamples) {
    resamp_splits_obj <- if (fastml_is_resample_plan(resamples)) {
      tryCatch(fastml_resample_splits(resamples), error = function(e) NULL)
    } else if (inherits(resamples, "rset")) {
      resamples
    } else {
      NULL
    }
    if (!is.null(resamp_splits_obj) && is.data.frame(resamp_splits_obj) && "splits" %in% names(resamp_splits_obj)) {
      split_src_rows <- vapply(resamp_splits_obj$splits, function(sp) {
        if (!is.null(sp) && is.data.frame(sp$data)) nrow(sp$data) else NA_integer_
      }, integer(1))
      split_src_rows <- split_src_rows[is.finite(split_src_rows)]
      if (length(split_src_rows) > 0L && any(split_src_rows > nrow(train_data))) {
        stop(
          sprintf(
            paste(
              "Custom 'resamples' was built on %d rows, which exceeds 'train_data' (%d rows)",
              "and would leak holdout 'test_data' rows into resampling and model selection.",
              "Split your data first, pass 'train_data' and 'test_data' to fastml(),",
              "and construct 'resamples' strictly on 'train_data'."
            ),
            max(split_src_rows), nrow(train_data)
          ),
          call. = FALSE
        )
      }
      if (is.null(data) && length(split_src_rows) > 0L) {
        if (any(split_src_rows != nrow(train_data))) {
          stop(
            sprintf(
              paste(
                "Custom 'resamples' was built on %d rows, which does not match 'train_data' (%d rows).",
                "Construct 'resamples' strictly on 'train_data' to avoid holdout leakage or misalignment."
              ),
              split_src_rows[which(split_src_rows != nrow(train_data))[1]],
              nrow(train_data)
            ),
            call. = FALSE
          )
        }
        first_sp_data <- tryCatch(resamp_splits_obj$splits[[1]]$data, error = function(e) NULL)
        if (is.data.frame(first_sp_data) && is.data.frame(test_data) &&
            isTRUE(all.equal(first_sp_data, test_data, check.attributes = FALSE)) &&
            !isTRUE(all.equal(train_data, test_data, check.attributes = FALSE))) {
          stop(
            paste(
              "Custom 'resamples' appears to have been built on 'test_data' instead of 'train_data',",
              "which would leak holdout rows into resampling and model selection."
            ),
            call. = FALSE
          )
        }
      }
      if (!is.null(data)) {
        warning(
          paste(
            "Custom 'resamples' was supplied together with unsplit 'data'; fastml cannot verify",
            "that 'resamples' rows are disjoint from the internal holdout split.",
            "Pass pre-split 'train_data' and 'test_data' with 'resamples' built on 'train_data'."
          ),
          call. = FALSE
        )
      }
    }
  }

  if (task == "survival") {
    if (!(length(label) %in% c(2, 3))) {
      stop("For survival tasks, 'label' must contain the time/status columns present in the data (length 2 or 3).")
    }
    if (length(label) == 3) {
      stop(
        paste(
          "Start/stop (left-truncated) survival data are not supported for evaluation in fastml.",
          "Provide right-censored inputs as c(time, status) or evaluate externally."
        ),
        call. = FALSE
      )
    }
    outcome_cols_check <- if (length(label) == 2) label else label[1:3]
    drop_missing_outcomes <- function(df, which_set) {
      missing_idx <- !stats::complete.cases(df[, outcome_cols_check, drop = FALSE])
      if (any(missing_idx)) {
        warning(
          sprintf(
            "Removed %d row(s) with missing survival outcomes from the %s set.",
            sum(missing_idx),
            which_set
          ),
          call. = FALSE
        )
        df <- df[!missing_idx, , drop = FALSE]
      }
      df
    }
    train_data <- drop_missing_outcomes(train_data, "training")
    test_data  <- drop_missing_outcomes(test_data, "test")
    if (nrow(train_data) == 0 || nrow(test_data) == 0) {
      stop("No data remain after removing rows with missing survival outcomes.")
    }
    label_surv <- label
    status_warning_emitted <- FALSE
    normalize_status <- function(vec, reference_length) {
      res <- fastml_normalize_survival_status(vec, reference_length)
      if (res$recoded && !status_warning_emitted) {
        warning("Detected non-standard survival status coding; recoding to 0 = censored and 1 = event.", call. = FALSE)
        status_warning_emitted <<- TRUE
      }
      res$status
    }
    if (length(label) == 2) {
      start_col = NULL
      time_col <- label[1]
      status_col <- label[2]
      train_status <- normalize_status(train_data[[status_col]], nrow(train_data))
      test_status  <- normalize_status(test_data[[status_col]], nrow(test_data))
      train_data[[status_col]] <- train_status
      test_data[[status_col]]  <- test_status
      surv_train <- survival::Surv(train_data[[time_col]], train_status)
      surv_test  <- survival::Surv(test_data[[time_col]], test_status)
    } else {
      start_col <- label[1]
      stop_col <- label[2]
      status_col <- label[3]
      train_status <- normalize_status(train_data[[status_col]], nrow(train_data))
      test_status  <- normalize_status(test_data[[status_col]], nrow(test_data))
      train_data[[status_col]] <- train_status
      test_data[[status_col]]  <- test_status
      surv_train <- survival::Surv(train_data[[start_col]], train_data[[stop_col]], train_status)
      surv_test  <- survival::Surv(test_data[[start_col]], test_data[[stop_col]], test_status)
    }
    attr(surv_train, "fastml_label_cols") <- label_surv
    attr(surv_test, "fastml_label_cols") <- label_surv
    train_data$surv_obj <- surv_train
    test_data$surv_obj <- surv_test
    label <- "surv_obj"
  } else {
    label_surv <- label
  }


  if (task != "survival") {
    target_var <- train_data[[label]]
  }

  if (pending_auto_detection && task != "survival") {
    if (is.numeric(target_var) && length(unique(target_var)) <= 2) {
      train_data[[label]] <- factor(train_data[[label]])
      test_data[[label]]  <- factor(test_data[[label]], levels = levels(train_data[[label]]))
      task <- "classification"
      warning(sprintf(
        "The target variable '%s' is numeric with %d unique values. Converted to factor; task set to 'classification'.",
        label, length(unique(target_var))
      ))
    } else if (is.factor(target_var) || is.character(target_var) || is.logical(target_var)) {
      task <- "classification"
    } else if (is.numeric(target_var)) {
      task <- "regression"
    } else {
      stop("Unable to detect task type. The target variable must be numeric, factor, character, or logical.")
    }
    pending_auto_detection <- FALSE
  }

  if (provisional_split_used && stratify && task == "classification") {
    if (identical(holdout_mode, "random")) {
      set.seed(seed)
      split_result <- split_holdout(data, use_strata = TRUE)
      train_data <- split_result$train_data
      test_data  <- split_result$test_data
      target_var <- train_data[[label]]
    } else if (!stratify_missing) {
      warning(
        "Stratified holdout is not supported for grouped/time-based splitting; keeping the existing holdout split.",
        call. = FALSE
      )
    }
  }

  multiclass_auc <- fastml_normalize_multiclass_auc(multiclass_auc)

  # Set default metric now that task has been resolved and validate it
  if (is.null(metric)) {
    metric <- if (task == "classification") {
      "roc_auc"
    } else if (task == "regression") {
      "rmse"
    } else {
      "ibs"
    }
  }

  allowed_metrics_classification <- c("accuracy", "kap", "sens", "spec", "precision", "f_meas", "roc_auc", "logloss", "brier_score", "ece")
  allowed_metrics_regression <- c("rmse", "rsq", "mae")
  allowed_metrics_survival <- c("c_index", "uno_c", "ibs", "rmst_diff")

  if (task == "classification") {
    if (!(metric %in% allowed_metrics_classification) && is.null(summaryFunction)) {
      stop(paste0("Invalid metric for classification task. Choose one of: ",
                  paste(allowed_metrics_classification, collapse = ", "), "."))
    }
  } else if (task == "regression") {
    if (!(metric %in% allowed_metrics_regression) && is.null(summaryFunction)) {
      stop(paste0("Invalid metric for regression task. Choose one of: ",
                  paste(allowed_metrics_regression, collapse = ", "), "."))
    }
  } else {
    if (!(metric %in% allowed_metrics_survival || grepl("^brier_t", metric))) {
      stop(paste0("Invalid metric for survival task. Choose one of: ",
                  paste(c(allowed_metrics_survival, "brier_t*"), collapse = ", "), "."))
    }
  }

  supported_algorithms <- availableMethods(type = task)

  # 'time_varying_cox' requires start-stop (left-truncated) input, which fastml
  # declines to evaluate, so the learner cannot produce a scored result. It is
  # no longer advertised, and a request for it by name is answered with the
  # reason rather than with a generic "invalid algorithm" warning.
  if (identical(task, "survival") && "time_varying_cox" %in% algorithms) {
    stop(
      paste(
        "'time_varying_cox' is not currently available.",
        "It requires start-stop (left-truncated) survival data, which fastml does not",
        "evaluate, so no scored result can be produced. Use 'cox_ph' or",
        "'stratified_cox' for right-censored data, or fit a time-varying model",
        "directly with survival::coxph() and evaluate it externally."
      ),
      call. = FALSE
    )
  }

  if ("all" %in% algorithms) {
    algorithms <- supported_algorithms
  } else {
    if (length(intersect(algorithms, supported_algorithms)) == 0) {
      stop("No valid algorithms specified.")
    }
    invalid_algos <- setdiff(algorithms, supported_algorithms)
    if (length(invalid_algos) > 0) {
      warning("Invalid algorithm(s) specified: ", paste(invalid_algos, collapse = ", "))
      algorithms <- intersect(algorithms, supported_algorithms)
    }
  }

  if (task == "survival") {
    warned_xgb <- FALSE
    warned_rf <- FALSE
    migrate_algo_key <- function(lst, old_key, new_key) {
      if (is.list(lst) && !is.null(lst[[old_key]]) && is.null(lst[[new_key]])) {
        lst[[new_key]] <- lst[[old_key]]
      }
      lst
    }
    for (i in seq_along(algorithms)) {
      alg <- algorithms[[i]]
      if (identical(alg, "xgboost")) {
        if (!warned_xgb) {
          warning("Survival 'xgboost' is AFT-only; prefer 'xgboost_aft' (alias added).")
          warned_xgb <- TRUE
        }
        algorithms[[i]] <- "xgboost_aft"
        algorithm_engines <- migrate_algo_key(algorithm_engines, "xgboost", "xgboost_aft")
        engine_params <- migrate_algo_key(engine_params, "xgboost", "xgboost_aft")
        tune_params <- migrate_algo_key(tune_params, "xgboost", "xgboost_aft")
      } else if (identical(alg, "rand_forest")) {
        if (!warned_rf) {
          warning("Survival 'rand_forest' uses censored RF engines; prefer 'rand_forest_survival' (alias added).")
          warned_rf <- TRUE
        }
        algorithms[[i]] <- "rand_forest_survival"
        algorithm_engines <- migrate_algo_key(algorithm_engines, "rand_forest", "rand_forest_survival")
        engine_params <- migrate_algo_key(engine_params, "rand_forest", "rand_forest_survival")
        tune_params <- migrate_algo_key(tune_params, "rand_forest", "rand_forest_survival")
      }
    }
    algorithms <- algorithms[!duplicated(algorithms)]
  }


  if(!is.null(impute_method) && impute_method == "remove") {
    if (anyNA(train_data)) {
      train_data <- train_data %>%
        filter(complete.cases(.))

      warning("Rows with missing values have been removed from the training set.")

    }

    if (anyNA(test_data)) {
      test_data <- test_data %>%
        filter(complete.cases(.))

      warning("Rows with missing values have been removed from the test set.")

    }

  }



  if (task == "classification") {
    train_data[[label]] <- as.factor(train_data[[label]])
    test_data[[label]] <- factor(test_data[[label]], levels = levels(train_data[[label]]))

    n_classes <- length(levels(train_data[[label]]))
    if (n_classes == 2 && "multinom_reg" %in% algorithms) {
      warning(
        sprintf(
          "Multinomial regression ('multinom_reg') is not applicable to two-class outcomes. Detected a binary outcome for '%s'; using logistic regression ('logistic_reg') instead.",
          label
        ),
        call. = FALSE
      )

      algorithms[algorithms == "multinom_reg"] <- "logistic_reg"
      algorithms <- algorithms[!duplicated(algorithms)]

      if (!is.null(algorithm_engines) &&
          !is.null(algorithm_engines[["multinom_reg"]]) &&
          is.null(algorithm_engines[["logistic_reg"]])) {
        allowed_logistic_engines <- c(
          "glm",
          "gee",
          "glmer",
          "stan",
          "stan_glmer",
          "brulee",
          "glmnet",
          "h2o",
          "LiblineaR",
          "spark",
          "keras"
        )
        candidate_engines <- intersect(
          as.character(algorithm_engines[["multinom_reg"]]),
          allowed_logistic_engines
        )
        if (length(candidate_engines) > 0) {
          algorithm_engines[["logistic_reg"]] <- candidate_engines
        }
      }

      if (!is.null(tune_params) &&
          !is.null(tune_params[["multinom_reg"]]) &&
          is.null(tune_params[["logistic_reg"]])) {
        tune_params[["logistic_reg"]] <- tune_params[["multinom_reg"]]
      }

      if (!is.null(engine_params) &&
          !is.null(engine_params[["multinom_reg"]]) &&
          is.null(engine_params[["logistic_reg"]])) {
        engine_params[["logistic_reg"]] <- engine_params[["multinom_reg"]]
      }
    } else if (n_classes > 2 && "logistic_reg" %in% algorithms) {
      warning(
        sprintf(
          "Binary logistic regression ('logistic_reg') is not applicable to %d-class outcomes. Using multinomial regression ('multinom_reg') instead.",
          n_classes
        ),
        call. = FALSE
      )
      algorithms[algorithms == "logistic_reg"] <- "multinom_reg"
      algorithms <- algorithms[!duplicated(algorithms)]

      if (!is.null(algorithm_engines) &&
          !is.null(algorithm_engines[["logistic_reg"]]) &&
          is.null(algorithm_engines[["multinom_reg"]])) {
        allowed_multinom_engines <- c("nnet", "brulee", "glmnet", "h2o", "keras", "spark")
        candidate_engines <- intersect(
          as.character(algorithm_engines[["logistic_reg"]]),
          allowed_multinom_engines
        )
        if (length(candidate_engines) > 0) {
          algorithm_engines[["multinom_reg"]] <- candidate_engines
        }
      }

      if (!is.null(tune_params) &&
          !is.null(tune_params[["logistic_reg"]]) &&
          is.null(tune_params[["multinom_reg"]])) {
        tune_params[["multinom_reg"]] <- tune_params[["logistic_reg"]]
      }

      if (!is.null(engine_params) &&
          !is.null(engine_params[["logistic_reg"]]) &&
          is.null(engine_params[["multinom_reg"]])) {
        engine_params[["multinom_reg"]] <- engine_params[["logistic_reg"]]
      }
    }

    if (n_classes >= 2) {
      positive_class <- ifelse(event_class == "first",
                               levels(train_data[[label]])[1],
                               levels(train_data[[label]])[2])
      # `event_class` cannot be inferred without risk. Choosing the wrong level
      # exchanges sensitivity with specificity and leaves every metric looking
      # plausible, so the default is not overridden here. What can be done
      # safely is to say when the level names suggest the other choice, which
      # turns a silent mistake into a visible decision.
      if (n_classes == 2 && missing_event_class) {
        lev <- levels(train_data[[label]])
        event_like <- function(x) {
          grepl(paste0(
            "^(pos|positive|yes|y|case|event|true|t|1|malignant|abnormal|",
            "disease|diseased|dead|died|death|fail|failure|churn|relapse)$"
          ), tolower(trimws(x)))
        }
        if (event_like(lev[2]) && !event_like(lev[1])) {
          message(sprintf(
            paste(
              "Outcome levels are '%s' then '%s', and metrics are being computed",
              "with '%s' as the event because event_class defaults to \"first\".",
              "If '%s' is the event, pass event_class = \"second\"."
            ),
            lev[1], lev[2], lev[1], lev[2]
          ))
        }
      }
    }
  } else if (task == "regression") {
    train_data[[label]] <- as.numeric(train_data[[label]])
    test_data[[label]] <- as.numeric(test_data[[label]])
    positive_class <- NULL
  } else {
    positive_class <- NULL
  }

  if (!is.null(summaryFunction) && !identical(task, "classification")) {
    stop("'summaryFunction' is only supported for classification tasks.", call. = FALSE)
  }

  if (!identical(calibrate_probs, "none")) {
    if (!identical(task, "classification") || !exists("n_classes", inherits = FALSE) || !identical(n_classes, 2L)) {
      stop(
        "'calibrate_probs' is only supported for binary classification tasks.",
        call. = FALSE
      )
    }
    if (identical(resampling_method, "none") && !custom_resamples) {
      stop(
        paste(
          "Probability calibration requires resampling so the calibrator can be fitted",
          "on out-of-fold predictions without leakage. Set a 'resampling_method' (e.g.,",
          "\"cv\") or supply 'resamples', or leave calibrate_probs = \"none\"."
        ),
        call. = FALSE
      )
    }
  }

  threshold_spec_resolved <- if (identical(task, "classification") &&
                                 exists("n_classes", inherits = FALSE) &&
                                 identical(n_classes, 2L)) {
    fastml_resolve_class_threshold_spec(class_threshold, metric)
  } else {
    NULL
  }

  will_tune_models <- !identical(tuning_strategy, "none") &&
    (isTRUE(use_default_tuning) || (!is.null(tune_params) && length(tune_params) > 0L))
  if (will_tune_models &&
      !identical(resampling_method, "nested_cv") &&
      (!identical(resampling_method, "none") || custom_resamples) &&
      (!identical(calibrate_probs, "none") ||
       (!is.null(threshold_spec_resolved) && identical(threshold_spec_resolved$mode, "tuned")))) {
    warning(
      paste(
        "Hyperparameter tuning and post-hoc calibration/threshold selection are",
        "sharing the same non-nested resamples; out-of-fold predictions of the",
        "selected configuration can be mildly optimistic.",
        "Consider resampling_method = \"nested_cv\" for unbiased outer out-of-fold predictions."
      ),
      call. = FALSE
    )
  }

  skip_recipe_imputation <- FALSE
  # If user has provided a custom recipe, skip internal imputation logic
  if (!is.null(recipe)) {
    fastml_validate_user_recipe(recipe, audit_env)
    train_data <- fastml_align_to_recipe_ptype(train_data, recipe, label, task)
    test_data <- fastml_align_to_recipe_ptype(test_data, recipe, label, task)
    skip_recipe_imputation <- TRUE
  } else {
    skip_recipe_imputation <- FALSE
  }

  if (is.null(recipe) && task == "classification" && "discrim_quad" %in% algorithms) {
    predictor_cols <- setdiff(names(train_data), c(label, group_cols, block_col))
    numeric_predictors <- predictor_cols[vapply(train_data[predictor_cols], is.numeric, logical(1))]

    if (length(numeric_predictors) > 0) {
      zero_var_by_class <- vapply(numeric_predictors, function(col) {
        values <- train_data[[col]]
        split_vals <- split(values, train_data[[label]])
        any(vapply(split_vals, function(class_values) {
          class_values <- class_values[!is.na(class_values)]
          length(class_values) <= 1 || isTRUE(all.equal(stats::var(class_values), 0))
        }, logical(1)))
      }, logical(1))

      cols_to_drop <- names(zero_var_by_class)[zero_var_by_class]

      if (length(cols_to_drop) > 0) {
        warning(
          sprintf(
            "Removed %d predictor%s with zero variance within at least one class to stabilize Quadratic Discriminant Analysis: %s.",
            length(cols_to_drop),
            ifelse(length(cols_to_drop) == 1, "", "s"),
            paste(cols_to_drop, collapse = ", ")
          )
        )

        train_data <- dplyr::select(train_data, -dplyr::all_of(cols_to_drop))
        test_data <- dplyr::select(test_data, -dplyr::all_of(cols_to_drop))
      }
    }
  }

  reference_resample_data <- train_data
  ensure_columns_present(reference_resample_data, group_cols, "`group_cols`")
  ensure_columns_present(reference_resample_data, block_col, "`block_col`")
  # Grouped folds chosen on the user's behalf should not fail merely because the
  # default fold count exceeds the number of training groups.
  if (grouped_cv_by_default && folds_missing) {
    n_train_groups <- length(unique(fastml_group_id(train_data, group_cols)))
    if (n_train_groups >= 2 && n_train_groups < folds) {
      message(sprintf(
        "Using %d grouped folds because the training set has only %d groups.",
        n_train_groups, n_train_groups
      ))
      folds <- n_train_groups
    }
  }
  if (!is.null(recipe)) {
    fastml_warn_group_predictors(recipe, train_data, group_cols)
  }
  ###############################################################################

  # Set up parallel processing using future and restore it on exit.
  parallel_ctx <- fastml_setup_parallel(n_cores = n_cores, seed = seed)
  on.exit(parallel_ctx$restore(), add = TRUE)

  ########################################################################
  # Build or use recipe if user hasn't provided it
  ########################################################################
  if (is.null(recipe)) {
    if (verbose) message("Creating preprocessing recipe...")
    # Build a default recipe, possibly skipping recipe-based imputation if advanced used
    recipe <- recipe(as.formula(paste(label, "~ .")), data = train_data)
    if (task == "survival") {
      recipe <- recipe %>%
        recipes::update_role(dplyr::all_of(label_surv), new_role = "survival_outcome") %>%
        recipes::update_role_requirements("survival_outcome", bake = FALSE) %>%
        step_rm(all_of(label_surv))
    }

    # Grouping and ordering columns define the resampling structure only; keep
    # them out of the predictors so group identity is never learned as a feature.
    recipe <- fastml_recipe_structural_roles(
      recipe,
      group_cols = group_cols,
      block_col = block_col,
      outcome_cols = c(label, label_surv)
    )

    # Remove zero-variance predictors before any additional transformations
    recipe <- recipe %>%
      step_zv(all_predictors())

    # Apply recipe-based imputation steps only if skip_recipe_imputation = FALSE
    if (!skip_recipe_imputation) {
      if (!is.null(impute_method) && impute_method == "medianImpute") {
        recipe <- recipe %>% step_impute_median(all_numeric_predictors())

        warning("Missing values in numeric predictors are being imputed using the median.")

      } else if (!is.null(impute_method) && impute_method == "knnImpute") {
        recipe <- recipe %>% step_impute_knn(all_predictors())

        warning("Missing values are being imputed using KNN (k-Nearest Neighbors).")

      } else if (!is.null(impute_method) && impute_method == "bagImpute") {
        recipe <- recipe %>% step_impute_bag(all_predictors())

        warning("Missing values are being imputed using bagging (bootstrap aggregation)")


      } else if (!is.null(impute_method) && impute_method == "remove") {
        recipe <- recipe %>% step_naomit(all_predictors(), skip = TRUE)

        warning("Rows with missing values in predictors are being removed.")

      } else if (impute_method == "error" || is.null(impute_method)) {
        # We'll detect if there's still NA after prep/bake, then stop
        # so do nothing special here
      } else {
        # If it's a leftover method not recognized
        stop("Invalid impute_method specified.")
      }
    } else {
      # skip_recipe_imputation = TRUE means we are using advanced or custom
      # so if "error" was set but we do have NAs after that, it won't be handled here
      # do nothing in recipe for imputation
    }

    # If encoding needed
    if (encode_categoricals) {
      recipe <- recipe %>%
        step_novel(all_nominal_predictors(), -all_outcomes()) %>%
        step_unknown(all_nominal_predictors(), -all_outcomes()) %>%
        step_dummy(all_nominal_predictors(), -all_outcomes())

      # Encoding can introduce zero-variance predictors (e.g., unused levels),
      # which would otherwise trigger warnings during subsequent scaling steps.
      recipe <- recipe %>% step_zv(all_predictors())
    }

    # scaling
    if (!is.null(scaling_methods)) {
      if ("center" %in% scaling_methods) {
        recipe <- recipe %>% step_center(all_numeric_predictors())
      }
      if ("scale" %in% scaling_methods) {
        recipe <- recipe %>% step_scale(all_numeric_predictors())
      }
    }

    # do not prep yet
  }

  if (task == "classification" && balance_method != "none") {
    if (!requireNamespace("themis", quietly = TRUE)) {
      stop("The 'themis' package is required for balance_method = \"upsample\" or \"downsample\".")
    }

    has_balance_step <- FALSE
    if (!is.null(recipe$steps) && length(recipe$steps) > 0) {
      has_balance_step <- any(vapply(recipe$steps, inherits, logical(1), "step_upsample")) ||
        any(vapply(recipe$steps, inherits, logical(1), "step_downsample"))
    }

    if (has_balance_step) {
      warning(
        "balance_method was ignored because the recipe already includes a sampling step.",
        call. = FALSE
      )
    } else if (balance_method == "upsample") {
      recipe <- recipe %>%
        themis::step_upsample(all_outcomes(), seed = seed, skip = TRUE)
    } else if (balance_method == "downsample") {
      recipe <- recipe %>%
        themis::step_downsample(all_outcomes(), seed = seed, skip = TRUE)
    } else {
      stop("Invalid balance_method. Use \"none\", \"upsample\", or \"downsample\".")
    }
  }

  if (verbose) message("Training models: ", paste(algorithms, collapse = ", "))

  models <- withCallingHandlers(
    train_models(
      train_data = train_data,
      label = label,
      task = task,
      algorithms = algorithms,
      resampling_method = resampling_method,
      folds = folds,
      repeats = repeats,
      group_cols = group_cols,
      block_col = block_col,
      strata_cols = strata_cols,
      block_size = block_size,
      initial_window = initial_window,
      assess_window = assess_window,
      skip = skip,
      outer_folds = outer_folds,
      resamples = resamples,
      tune_params = tune_params,
      engine_params = engine_params,
      metric = metric,
      summaryFunction = summaryFunction,
      seed = seed,
      recipe = recipe,
      use_default_tuning = use_default_tuning,
      tuning_strategy = tuning_strategy,
      tuning_iterations = tuning_iterations,
      tuning_complexity = tuning_complexity,
      grid_levels = grid_levels,
      early_stopping = early_stopping,
      adaptive = adaptive,
      algorithm_engines = algorithm_engines,
      use_parsnip_defaults = use_parsnip_defaults,
      warn_engine_defaults = warn_engine_defaults,
      n_cores = n_cores,
      engine_threads = engine_threads,
      verbose = verbose,
      event_class = event_class,
      class_threshold = class_threshold,
      start_col = start_col,
      time_col = time_col,
      status_col = status_col,
      eval_times = eval_times,
      at_risk_threshold = at_risk_threshold,
      survival_metric_convention = survival_metric_convention,
      audit_env = audit_env,
      multiclass_auc = multiclass_auc,
      store_fold_models = store_fold_models
    ),
    warning = fastml_muffle_foreach_warning
  )

  resampling_results <- attr(models, "guarded_resampling")
  attr(models, "guarded_resampling") <- NULL

  nested_results <- attr(models, "nested_cv_results")
  attr(models, "nested_cv_results") <- NULL

  resampling_plan <- attr(models, "resampling_plan")
  attr(models, "resampling_plan") <- NULL

  tuning_grid <- attr(models, "tuning_grids")
  attr(models, "tuning_grids") <- NULL

  models <- models[vapply(models, function(x) length(x) > 0L, logical(1))]

  engine_names <- get_engine_names(models)

  if (length(models) == 0) {
    stop("No models were successfully trained.")
  }

  fit_oof_calibrators_and_thresholds <- function(models_list,
                                                 eng_names_map,
                                                 resamp_res,
                                                 nested_res,
                                                 truth_levels_bin,
                                                 threshold_spec,
                                                 resampling_disabled_flag) {
    calibrators_out <- if (!identical(calibrate_probs, "none")) list() else NULL
    thresholds_out <- if (identical(threshold_spec$mode, "tuned") || identical(threshold_spec$mode, "fixed")) {
      list()
    } else {
      NULL
    }
    lookup_oof <- function(alg_name, eng_name) {
      if (!is.null(resamp_res) && !is.null(resamp_res[[alg_name]])) {
        entry <- resamp_res[[alg_name]]
        if (is.list(entry) && !is.data.frame(entry)) {
          if (!is.null(eng_name) && !is.na(eng_name) && !is.null(entry[[eng_name]]) &&
              !is.null(entry[[eng_name]]$oof_predictions)) {
            return(entry[[eng_name]]$oof_predictions)
          }
          if (!is.null(entry$oof_predictions)) {
            return(entry$oof_predictions)
          }
        }
      }
      if (!is.null(nested_res) && !is.null(nested_res[[alg_name]])) {
        entry <- nested_res[[alg_name]]
        if (is.list(entry) && !is.data.frame(entry)) {
          if (!is.null(eng_name) && !is.na(eng_name) && !is.null(entry[[eng_name]]) &&
              !is.null(entry[[eng_name]]$oof_predictions)) {
            return(entry[[eng_name]]$oof_predictions)
          }
          if (!is.null(entry$oof_predictions)) {
            return(entry$oof_predictions)
          }
        }
      }
      NULL
    }
    warned_insample_thr <- FALSE

    for (alg in names(models_list)) {
      mod_entry <- models_list[[alg]]
      is_nested_mod <- is.list(mod_entry) &&
        !inherits(mod_entry, "workflow") &&
        !inherits(mod_entry, "tune_results") &&
        !inherits(mod_entry, "fastml_native_survival")
      eng_vec <- if (is_nested_mod) {
        names(mod_entry)
      } else {
        eng_cand <- tryCatch(eng_names_map[[alg]], error = function(e) NULL)
        if (!is.null(eng_cand) && length(eng_cand) >= 1 && !is.na(eng_cand[1])) eng_cand[1] else NA_character_
      }

      for (eng in eng_vec) {
        oof_df <- lookup_oof(alg, eng)
        cal_obj <- NULL

        if (!identical(calibrate_probs, "none")) {
          if (!is.null(oof_df)) {
            cal_obj <- fastml_fit_calibrator(
              oof_df = oof_df,
              method = calibrate_probs,
              event_class = event_class,
              truth_levels = truth_levels_bin
            )
          }
          if (!is.null(cal_obj)) {
            if (is.null(calibrators_out[[alg]])) calibrators_out[[alg]] <- list()
            calibrators_out[[alg]][[as.character(eng)]] <- cal_obj
          }
        }

        if (identical(threshold_spec$mode, "tuned")) {
          if (!is.null(oof_df)) {
            thr_val <- fastml_tune_threshold_from_oof(
              oof_df = oof_df,
              method = threshold_spec$metric,
              event_class = event_class,
              truth_levels = truth_levels_bin,
              calibrator = cal_obj,
              calibrate_method = if (!is.null(cal_obj)) calibrate_probs else "none"
            )
            raw_thr_val <- if (!is.null(cal_obj)) {
              fastml_tune_threshold_from_oof(
                oof_df = oof_df,
                method = threshold_spec$metric,
                event_class = event_class,
                truth_levels = truth_levels_bin,
                calibrator = NULL,
                calibrate_method = "none"
              )
            } else {
              thr_val
            }
            if (is.finite(thr_val)) {
              if (is.null(thresholds_out[[alg]])) thresholds_out[[alg]] <- list()
              thresholds_out[[alg]][[as.character(eng)]] <- list(
                value = thr_val,
                raw_value = if (is.finite(raw_thr_val)) raw_thr_val else NA_real_,
                metric = threshold_spec$metric,
                source = "oof"
              )
            } else {
              warning(
                sprintf(
                  paste(
                    "Out-of-fold threshold tuning did not produce a finite threshold for '%s (%s)'",
                    "(e.g. class probabilities may be unavailable); falling back to default handling."
                  ),
                  alg, as.character(eng)
                ),
                call. = FALSE
              )
            }
          } else if (!warned_insample_thr) {
            if (isTRUE(resampling_disabled_flag)) {
              warning(
                paste(
                  "Out-of-fold predictions are unavailable because resampling is disabled;",
                  "tuning 'class_threshold' on in-sample training predictions, which may be",
                  "biased for flexible models. Enable resampling (e.g., resampling_method = \"cv\")",
                  "for leakage-free out-of-fold threshold tuning."
                ),
                call. = FALSE
              )
            } else {
              warning(
                sprintf(
                  paste(
                    "Out-of-fold predictions are unavailable for '%s (%s)';",
                    "falling back to in-sample training predictions for 'class_threshold' tuning."
                  ),
                  alg, as.character(eng)
                ),
                call. = FALSE
              )
            }
            warned_insample_thr <- TRUE
          }
        } else if (identical(threshold_spec$mode, "fixed")) {
          if (is.null(thresholds_out[[alg]])) thresholds_out[[alg]] <- list()
          thresholds_out[[alg]][[as.character(eng)]] <- list(
            value = threshold_spec$value,
            raw_value = threshold_spec$value,
            metric = "fixed",
            source = "fixed"
          )
        }
      }
    }
    if (length(calibrators_out) == 0L) calibrators_out <- NULL
    if (length(thresholds_out) == 0L) thresholds_out <- NULL
    list(calibrators = calibrators_out, thresholds = thresholds_out)
  }

  calibrators_nested <- NULL
  resolved_thresholds_nested <- NULL
  if (identical(task, "classification") && exists("n_classes", inherits = FALSE) && identical(n_classes, 2L)) {
    oof_fit_res <- fit_oof_calibrators_and_thresholds(
      models_list = models,
      eng_names_map = engine_names,
      resamp_res = resampling_results,
      nested_res = nested_results,
      truth_levels_bin = levels(train_data[[label]]),
      threshold_spec = threshold_spec_resolved,
      resampling_disabled_flag = identical(resampling_method, "none") && !custom_resamples
    )
    calibrators_nested <- oof_fit_res$calibrators
    resolved_thresholds_nested <- oof_fit_res$thresholds
  }

  if (verbose) message("Evaluating models...")
  eval_output <- fastml_compute_holdout_results(models,
                                               train_data,
                                               test_data,
                                               label_surv,
                                               start_col,
                                               time_col,
                                               status_col,
                                               task,
                                               metric,
                                               event_class,
                                               class_threshold = class_threshold,
                                               eval_times = eval_times,
                                               bootstrap_ci = bootstrap_ci,
                                               bootstrap_samples = bootstrap_samples,
                                               bootstrap_seed = bootstrap_seed,
                                               at_risk_threshold = at_risk_threshold,
                                               survival_metric_convention = survival_metric_convention,
                                               summaryFunction = summaryFunction,
                                               multiclass_auc = multiclass_auc,
                                               calibrators = calibrators_nested,
                                               resolved_thresholds = resolved_thresholds_nested)
  performance_raw <- eval_output$performance
  predictions <- eval_output$predictions

  # Build a normalized performance list and align model names as "algorithm (engine)"
  # BEFORE unwrapping single-engine lists so surviving engines in multi-engine
  # requests retain their exact engine names.
  combined_performance  <- list()
  model_map <- list()
  display_algo <- function(algo, task) {
    if (task == "survival") {
      if (algo %in% c("xgboost", "xgboost_aft")) return("xgboost (AFT)")
      if (algo %in% c("rand_forest", "rand_forest_survival")) return("rand_forest (censored)")
    }
    algo
  }
  for (alg in names(performance_raw)) {
    perf_alg <- performance_raw[[alg]]
    # Case 1: nested by engine (list of tibbles)
    if (is.list(perf_alg) && !inherits(perf_alg, "data.frame")) {
      for (eng in names(perf_alg)) {
        combined_name <- paste0(display_algo(alg, task), " (", eng, ")")
        combined_performance[[combined_name]] <- perf_alg[[eng]]
        # Map corresponding model
        if (is.list(models[[alg]]) && !inherits(models[[alg]], c("workflow", "tune_results", "fastml_native_survival", "model_fit"))) {
          model_map[[combined_name]] <- models[[alg]][[eng]]
        } else {
          model_map[[combined_name]] <- models[[alg]]
        }
      }
    } else if (inherits(perf_alg, "data.frame")) {
      # Case 2: single workflow (tibble). Infer engine name when possible
      eng_candidates <- tryCatch(engine_names[[alg]], error = function(e) NULL)
      eng <- if (!is.null(eng_candidates) && length(eng_candidates) >= 1 && !is.na(eng_candidates[1])) {
        eng_candidates[1]
      } else {
        tryCatch(get_default_engine(alg, task), error = function(e) "unknown")
      }
      combined_name <- paste0(display_algo(alg, task), " (", eng, ")")
      combined_performance[[combined_name]] <- perf_alg
      model_entry <- models[[alg]]
      if (is.list(model_entry) &&
          !inherits(model_entry, c("workflow", "tune_results", "fastml_native_survival", "model_fit"))) {
        if (!is.null(eng) && !is.na(eng) && !is.null(model_entry[[eng]])) {
          model_map[[combined_name]] <- model_entry[[eng]]
        } else if (length(model_entry) == 1) {
          model_map[[combined_name]] <- model_entry[[1]]
        } else {
          model_map[[combined_name]] <- model_entry
        }
      } else {
        model_map[[combined_name]] <- model_entry
      }
    }
  }

  # Unwrap single-engine performance entries for easier access, preserving
  # engine-keyed lists when multiple engines were requested for an algorithm.
  performance <- stats::setNames(lapply(names(performance_raw), function(alg) {
    entry <- performance_raw[[alg]]
    requested_multi <- is.list(algorithm_engines) &&
      !is.null(algorithm_engines[[alg]]) &&
      length(algorithm_engines[[alg]]) > 1L
    if (!requested_multi && is.list(entry) && !inherits(entry, "data.frame") && length(entry) == 1L) {
      single <- entry[[1]]
      if (inherits(single, "data.frame")) {
        return(single)
      }
    }
    entry
  }), names(performance_raw))

  survival_brier_times <- NULL
  survival_t_max <- NULL
  if (task == "survival") {
    for (entry in combined_performance) {
      if (is.data.frame(entry)) {
        times_attr <- attr(entry, "brier_times")
        tmax_attr <- attr(entry, "t_max")
        if (!is.null(times_attr) || !is.null(tmax_attr)) {
          survival_brier_times <- times_attr
          survival_t_max <- tmax_attr
          break
        }
      }
    }
  }

  # Replace models with normalized, consistently named map
  models <- model_map

  if (!is.null(resampling_results)) {
    resampling_named <- list()
    for (alg in names(resampling_results)) {
      alg_entry <- resampling_results[[alg]]
      if (is.list(alg_entry) && !inherits(alg_entry, "data.frame")) {
        for (eng in names(alg_entry)) {
          combined_name <- paste0(display_algo(alg, task), " (", eng, ")")
          resampling_named[[combined_name]] <- alg_entry[[eng]]
        }
      } else if (!is.null(alg_entry)) {
        eng_candidates <- tryCatch(engine_names[[alg]], error = function(e) NULL)
        eng <- if (!is.null(eng_candidates) && length(eng_candidates) >= 1 && !is.na(eng_candidates[1])) {
          eng_candidates[1]
        } else {
          tryCatch(get_default_engine(alg, task), error = function(e) "unknown")
        }
        combined_name <- paste0(display_algo(alg, task), " (", eng, ")")
        resampling_named[[combined_name]] <- alg_entry
      }
    }
    resampling_results <- resampling_named
  }

  if (!is.null(resampling_results)) {
    resampling_results <- lapply(resampling_results, function(entry) {
      if (!is.list(entry) || inherits(entry, "data.frame")) {
        return(entry)
      }
      folds_tbl <- entry$folds
      if (!is.null(folds_tbl) && is.data.frame(folds_tbl) && nrow(folds_tbl) > 0) {
        # Always recompute aggregated from folds to ensure proper CV statistics
        # (mean and SD across folds) instead of pooled metrics
        agg <- fastml_aggregate_resample_metrics(folds_tbl, task)
        if (!is.null(agg) && is.data.frame(agg) && nrow(agg) > 0) {
          entry$aggregated <- agg
        }
      }
      entry
    })
  }

  if (!is.null(nested_results)) {
    nested_named <- list()
    for (alg in names(nested_results)) {
      alg_entry <- nested_results[[alg]]
      if (is.list(alg_entry) && !inherits(alg_entry, "data.frame")) {
        for (eng in names(alg_entry)) {
          combined_name <- paste0(alg, " (", eng, ")")
          nested_named[[combined_name]] <- alg_entry[[eng]]
        }
      } else if (!is.null(alg_entry)) {
        eng_candidates <- tryCatch(engine_names[[alg]], error = function(e) NULL)
        eng <- if (!is.null(eng_candidates) && length(eng_candidates) >= 1 && !is.na(eng_candidates[1])) {
          eng_candidates[1]
        } else {
          tryCatch(get_default_engine(alg, task), error = function(e) "unknown")
        }
        combined_name <- paste0(alg, " (", eng, ")")
        nested_named[[combined_name]] <- alg_entry
      }
    }
    nested_results <- nested_named
  }

  oof_predictions <- list()
  for (nm in names(models)) {
    oof_entry <- NULL
    if (!is.null(resampling_results) && !is.null(resampling_results[[nm]]) &&
        is.list(resampling_results[[nm]]) && !is.null(resampling_results[[nm]]$oof_predictions)) {
      oof_entry <- resampling_results[[nm]]$oof_predictions
    } else if (!is.null(nested_results) && !is.null(nested_results[[nm]]) &&
               is.list(nested_results[[nm]]) && !is.null(nested_results[[nm]]$oof_predictions)) {
      oof_entry <- nested_results[[nm]]$oof_predictions
    }
    if (!is.null(oof_entry)) {
      oof_predictions[[nm]] <- oof_entry
    }
  }
  if (length(oof_predictions) == 0) {
    oof_predictions <- NULL
  }

  calibrators_named <- NULL
  if (!is.null(calibrators_nested)) {
    calibrators_named <- list()
    for (alg in names(calibrators_nested)) {
      alg_cal <- calibrators_nested[[alg]]
      if (is.list(alg_cal) && !inherits(alg_cal, "fastml_calibrator")) {
        for (eng in names(alg_cal)) {
          combined_name <- paste0(display_algo(alg, task), " (", eng, ")")
          calibrators_named[[combined_name]] <- alg_cal[[eng]]
        }
      } else if (inherits(alg_cal, "fastml_calibrator")) {
        eng_candidates <- tryCatch(engine_names[[alg]], error = function(e) NULL)
        eng <- if (!is.null(eng_candidates) && length(eng_candidates) >= 1 && !is.na(eng_candidates[1])) {
          eng_candidates[1]
        } else {
          tryCatch(get_default_engine(alg, task), error = function(e) "unknown")
        }
        combined_name <- paste0(display_algo(alg, task), " (", eng, ")")
        calibrators_named[[combined_name]] <- alg_cal
      }
    }
    if (length(calibrators_named) == 0) {
      calibrators_named <- NULL
    }
  }

  resolved_thresholds_flat <- list()
  if (!is.null(resolved_thresholds_nested)) {
    for (alg in names(resolved_thresholds_nested)) {
      alg_thr <- resolved_thresholds_nested[[alg]]
      if (is.list(alg_thr) && is.null(alg_thr$value)) {
        for (eng in names(alg_thr)) {
          combined_name <- paste0(display_algo(alg, task), " (", eng, ")")
          resolved_thresholds_flat[[combined_name]] <- alg_thr[[eng]]
        }
      } else if (!is.null(alg_thr$value)) {
        eng_candidates <- tryCatch(engine_names[[alg]], error = function(e) NULL)
        eng <- if (!is.null(eng_candidates) && length(eng_candidates) >= 1 && !is.na(eng_candidates[1])) {
          eng_candidates[1]
        } else {
          tryCatch(get_default_engine(alg, task), error = function(e) "unknown")
        }
        combined_name <- paste0(display_algo(alg, task), " (", eng, ")")
        resolved_thresholds_flat[[combined_name]] <- alg_thr
      }
    }
  }

  class_thresholds_named <- NULL
  if (identical(task, "classification") && exists("n_classes", inherits = FALSE) && identical(n_classes, 2L)) {
    class_thresholds_named <- list()
    for (nm in names(combined_performance)) {
      perf_df <- combined_performance[[nm]]
      thr_val <- attr(perf_df, "class_threshold")
      if (!is.null(thr_val) && is.finite(thr_val)) {
        flat_entry <- resolved_thresholds_flat[[nm]]
        raw_val <- if (!is.null(flat_entry) && !is.null(flat_entry$raw_value) && is.finite(flat_entry$raw_value)) {
          as.numeric(flat_entry$raw_value)
        } else if (identical(calibrate_probs, "none")) {
          as.numeric(thr_val)
        } else {
          NA_real_
        }
        class_thresholds_named[[nm]] <- list(
          value = as.numeric(thr_val),
          raw_value = raw_val,
          metric = attr(perf_df, "class_threshold_metric") %||% NA_character_,
          source = attr(perf_df, "class_threshold_source") %||% NA_character_
        )
      }
    }
    if (length(class_thresholds_named) == 0) {
      class_thresholds_named <- NULL
    }
  }


  selection_bundle <- fastml_extract_selection_performance(
    resampling_results = resampling_results,
    nested_results = nested_results,
    task = task
  )
  selection_performance <- selection_bundle$performance
  selection_source <- if (is.null(selection_bundle$source)) "none" else selection_bundle$source

  # Select best model strictly from resampling metrics (CV or nested CV).
  lower_is_better_metrics <- c("rmse", "mae", "ibs", "logloss", "mse", "brier_score", "ece")
  extract_metric_values <- function(metric_name) {
    sapply(selection_performance, function(x) {
      if (is.data.frame(x)) {
        vals <- x[x$.metric == metric_name, ".estimate", drop = TRUE]
        if (length(vals) == 0) {
          NA_real_
        } else {
          as.numeric(vals[1])
        }
      } else {
        NA_real_
      }
    })
  }

  compute_lower_is_better <- function(metric_name) {
    if (is.null(metric_name) || length(metric_name) == 0 || is.na(metric_name)) {
      return(FALSE)
    }
    direction <- tryCatch({
      if (requireNamespace("yardstick", quietly = TRUE) &&
          exists(metric_name, envir = asNamespace("yardstick"), inherits = FALSE)) {
        attr(get(metric_name, envir = asNamespace("yardstick")), "direction", exact = TRUE)
      } else {
        NA_character_
      }
    }, error = function(e) NA_character_)

    if (!is.na(direction) && !is.null(direction)) {
      identical(direction, "minimize")
    } else {
      metric_name %in% lower_is_better_metrics ||
        grepl("^brier_t", metric_name) ||
        grepl("brier", metric_name, fixed = TRUE)
    }
  }

  if (length(selection_performance) == 0) {
    if (length(models) > 1) {
      warning(
        paste(
          "No resampling metrics are available for model selection.",
          "Holdout evaluation is reserved for final performance estimation.",
          "Defaulting to the first trained model."
        ),
        call. = FALSE
      )
    }
    best_model_idx <- names(models)[1]
  } else {
    metric_values <- extract_metric_values(metric)
    lower_is_better <- compute_lower_is_better(metric)

    if (!any(is.finite(metric_values))) {
      available_metrics <- unique(unlist(lapply(selection_performance, function(x) {
        if (is.data.frame(x)) {
          as.character(x$.metric)
        } else {
          character(0)
        }
      })))

      fallback_priority <- if (task == "classification") {
        c("logloss", "brier_score", "ece", "roc_auc", "accuracy", "kap", "sens", "spec", "precision", "f_meas")
      } else if (task == "regression") {
        c("rmse", "mae", "rsq")
      } else {
        c("c_index", "uno_c", "ibs", "rmst_diff")
      }

      candidate_metrics <- setdiff(fallback_priority, metric)
      candidate_metrics <- candidate_metrics[candidate_metrics %in% available_metrics]
      remaining_metrics <- setdiff(available_metrics, c(metric, candidate_metrics))
      candidate_metrics <- c(candidate_metrics, remaining_metrics)

      fallback_metric <- NULL
      for (cand in candidate_metrics) {
        cand_values <- extract_metric_values(cand)
        if (any(is.finite(cand_values))) {
          fallback_metric <- cand
          metric_values <- cand_values
          lower_is_better <- compute_lower_is_better(cand)
          break
        }
      }

      if (!is.null(fallback_metric)) {
        warning(sprintf("Metric '%s' unavailable across models; falling back to '%s'.", metric, fallback_metric), call. = FALSE)
        metric <- fallback_metric
      }
    }

    if (!any(is.finite(metric_values))) {
      stop("None of the models returned the specified metric from resampling.")
    }

    if (any(is.na(metric_values))) {
      warning("Some models did not return the specified metric from resampling.")
      metric_values[is.na(metric_values)] <- if (lower_is_better) Inf else -Inf
    }

    if (all(metric_values == if (lower_is_better) Inf else -Inf)) {
      stop("None of the models returned the specified metric from resampling.")
    }

    best_model_idx <- if (lower_is_better) {
      names(metric_values[metric_values == min(metric_values)])
    } else {
      names(metric_values[metric_values == max(metric_values)])
    }
  }

  # model_names <- get_model_engine_names(models)
  # best_model_name <- model_names[model_names %in% best_model_idx]

  # Split each compound display name into canonical algorithm and engine parts,
  # handling display aliases that contain parenthesized qualifiers such as
  # "xgboost (AFT) (aft)" and "rand_forest (censored) (aorsf)".
  canonical_algo_from_display <- function(alg_disp) {
    if (identical(alg_disp, "xgboost (AFT)")) return("xgboost_aft")
    if (identical(alg_disp, "rand_forest (censored)")) return("rand_forest_survival")
    alg_disp
  }
  best_model_components <- lapply(best_model_idx, function(x) {
    m <- regexec("^(.+) \\(([^()]+)\\)$", x)
    parts <- regmatches(x, m)[[1]]
    if (length(parts) == 3L) {
      list(algo = canonical_algo_from_display(parts[2]), engine = parts[3])
    } else {
      list(algo = canonical_algo_from_display(x), engine = NA_character_)
    }
  })

  # Build a named vector: names are the canonical algorithm and values are the engine
  best_model_name <- vapply(best_model_components, function(comp) as.character(comp$engine), character(1))
  names(best_model_name) <- vapply(best_model_components, function(comp) as.character(comp$algo), character(1))

  if (verbose) {
    msg <- paste0(names(best_model_name), " (", best_model_name, ")", collapse = ", ")
    if (selection_source == "none") {
      message("Best model defaulted to first trained model (no resampling metrics available).")
    } else {
      message("Best model selected using ", selection_source, " metrics: ", msg)
    }
  }


  if (verbose) message("Preparing preprocessing recipe for downstream use...")
  # Now store processed training data for explainability:
  trained_recipe <- prep(recipe, training = train_data, retain = TRUE)
  processed_train_data <- bake(trained_recipe, new_data = NULL)
  raw_train_data <- train_data

  if (learning_curve) {
    # Define the fractions to test
    fractions <- c(0.1, 0.2, 0.4, 0.6, 0.8, 1.0)

    # Helper function to run the learning curve step for a given fraction
    run_curve <- function(fraction) {
      if (verbose) message(sprintf("Learning curve: using %.0f%% of training data", fraction * 100))
      set.seed(seed)

      # Select training subset respecting temporal/group/strata structure when present
      sub_train <- if (fraction >= 1.0) {
        train_data
      } else if (!is.null(block_col) && block_col %in% names(train_data)) {
        n_target <- min(nrow(train_data), max(2L, as.integer(ceiling(fraction * nrow(train_data)))))
        if (!is.null(group_cols) && all(group_cols %in% names(train_data))) {
          cut_pt <- tryCatch(
            fastml_grouped_time_cut(train_data, group_cols, n_target),
            error = function(e) n_target
          )
          train_data[seq_len(cut_pt), , drop = FALSE]
        } else {
          train_data[seq_len(n_target), , drop = FALSE]
        }
      } else if (!is.null(group_cols) && all(group_cols %in% names(train_data))) {
        grp_keys <- fastml_group_id(train_data, group_cols)
        uniq_grps <- unique(grp_keys)
        n_keep_grps <- max(1L, as.integer(round(fraction * length(uniq_grps))))
        keep_grps <- sample(uniq_grps, size = min(n_keep_grps, length(uniq_grps)), replace = FALSE)
        train_data[grp_keys %in% keep_grps, , drop = FALSE]
      } else {
        split_strata <- if (task == "classification") {
          label
        } else if (task == "survival" && !is.null(strata_cols) &&
                   length(strata_cols) == 1L && strata_cols %in% names(train_data)) {
          strata_cols
        } else {
          NULL
        }
        sub_split <- tryCatch(
          rsample::initial_split(train_data, prop = fraction, strata = split_strata),
          error = function(e) rsample::initial_split(train_data, prop = fraction)
        )
        rsample::training(sub_split)
      }

      n_sub <- nrow(sub_train)
      if (is.null(n_sub) || n_sub < 2) {
        return(data.frame(Fraction = fraction, Performance = NA_real_))
      }
      if (identical(task, "classification") &&
          length(unique(droplevels(as.factor(sub_train[[label]])))) < 2L) {
        return(data.frame(Fraction = fraction, Performance = NA_real_))
      }

      adjust_folds <- function(n_rows, folds_val) {
        if (is.null(folds_val)) {
          return(NULL)
        }
        folds_int <- suppressWarnings(as.integer(folds_val))
        if (!is.finite(folds_int)) {
          return(folds_val)
        }
        n_rows <- suppressWarnings(as.integer(n_rows))
        if (!is.finite(n_rows) || n_rows <= 2L) {
          return(NA_integer_)
        }
        max_allowed <- max(2L, n_rows - 1L)
        max(2L, min(folds_int, max_allowed))
      }

      sub_resampling_method <- resampling_method
      sub_folds <- folds
      sub_outer_folds <- outer_folds
      folds_adjusted <- FALSE
      outer_adjusted <- FALSE
      resampling_disabled <- FALSE
      if (!is.null(resampling_method)) {
        if (resampling_method %in% c("cv", "repeatedcv")) {
          sub_folds <- adjust_folds(n_sub, folds)
          folds_adjusted <- !is.null(folds) && !is.na(sub_folds) &&
            !identical(as.integer(folds), as.integer(sub_folds))
        } else if (resampling_method == "grouped_cv" && !is.null(group_cols) &&
                   all(group_cols %in% names(sub_train))) {
          n_sub_groups <- length(unique(fastml_group_id(sub_train, group_cols)))
          if (n_sub_groups < 2L) {
            sub_folds <- NA_integer_
          } else {
            sub_folds <- max(2L, min(as.integer(folds), n_sub_groups))
            folds_adjusted <- !identical(as.integer(folds), as.integer(sub_folds))
          }
        } else if (resampling_method == "blocked_cv" && !is.null(block_size)) {
          n_sub_blocks <- length(unique(ceiling(seq_len(n_sub) / block_size)))
          if (n_sub_blocks < 2L) {
            sub_resampling_method <- "none"
            resampling_disabled <- TRUE
          } else {
            sub_folds <- max(2L, min(as.integer(folds), n_sub_blocks))
            folds_adjusted <- !identical(as.integer(folds), as.integer(sub_folds))
          }
        } else if (resampling_method == "rolling_origin" &&
                   !is.null(initial_window) && !is.null(assess_window)) {
          if (n_sub < initial_window + assess_window) {
            sub_resampling_method <- "none"
            resampling_disabled <- TRUE
          }
        } else if (resampling_method == "nested_cv") {
          if (!is.null(group_cols) && all(group_cols %in% names(sub_train))) {
            n_sub_groups <- length(unique(fastml_group_id(sub_train, group_cols)))
            sub_folds <- if (n_sub_groups < 2L) NA_integer_ else max(2L, min(as.integer(folds), n_sub_groups))
            sub_outer_folds <- if (n_sub_groups < 2L) NA_integer_ else max(2L, min(as.integer(outer_folds), n_sub_groups))
          } else {
            sub_folds <- adjust_folds(n_sub, folds)
            sub_outer_folds <- adjust_folds(n_sub, outer_folds)
          }
          folds_adjusted <- !is.null(folds) && !is.na(sub_folds) &&
            !identical(as.integer(folds), as.integer(sub_folds))
          outer_adjusted <- !is.null(outer_folds) && !is.na(sub_outer_folds) &&
            !identical(as.integer(outer_folds), as.integer(sub_outer_folds))
        }
      }
      if (resampling_method %in% c("cv", "repeatedcv", "grouped_cv") &&
          is.na(sub_folds)) {
        sub_resampling_method <- "none"
        sub_folds <- folds
        resampling_disabled <- TRUE
      }
      if (resampling_method == "nested_cv" &&
          (is.na(sub_folds) || is.na(sub_outer_folds))) {
        sub_resampling_method <- "none"
        sub_folds <- folds
        sub_outer_folds <- outer_folds
        resampling_disabled <- TRUE
      }
      if (resampling_disabled) {
        warning(
          sprintf(
            "Learning curve: disabling resampling for %.0f%% subset (n=%d) to avoid invalid CV settings.",
            fraction * 100, n_sub
          ),
          call. = FALSE
        )
      } else {
        if (folds_adjusted) {
          warning(
            sprintf(
              "Learning curve: reducing folds from %d to %d for %.0f%% subset (n=%d).",
              as.integer(folds), as.integer(sub_folds), fraction * 100, n_sub
            ),
            call. = FALSE
          )
        }
        if (outer_adjusted) {
          warning(
            sprintf(
              "Learning curve: reducing outer_folds from %d to %d for %.0f%% subset (n=%d).",
              as.integer(outer_folds), as.integer(sub_outer_folds), fraction * 100, n_sub
            ),
            call. = FALSE
          )
        }
      }

      # Train models on the subset
      sub_models <- withCallingHandlers(
        train_models(
          train_data = sub_train,
          label = label,
          task = task,
          algorithms = algorithms,
          resampling_method = sub_resampling_method,
          folds = sub_folds,
          repeats = repeats,
          group_cols = group_cols,
          strata_cols = strata_cols,
          block_col = block_col,
          block_size = block_size,
          initial_window = initial_window,
          assess_window = assess_window,
          skip = skip,
          outer_folds = sub_outer_folds,
          resamples = if (fraction < 1.0) NULL else resamples,
          tune_params = tune_params,
          engine_params = engine_params,
          metric = metric,
          summaryFunction = summaryFunction,
          seed = seed,
          recipe = recipe,
          use_default_tuning = use_default_tuning,
          tuning_strategy = tuning_strategy,
          tuning_iterations = tuning_iterations,
          tuning_complexity = tuning_complexity,
          grid_levels = grid_levels,
          early_stopping = early_stopping,
          adaptive = adaptive,
          algorithm_engines = algorithm_engines,
          use_parsnip_defaults = use_parsnip_defaults,
          warn_engine_defaults = warn_engine_defaults,
          n_cores = n_cores,
          engine_threads = engine_threads,
          verbose = verbose,
          event_class = event_class,
          class_threshold = class_threshold,
          start_col = start_col,
          time_col = time_col,
          status_col = status_col,
          eval_times = eval_times,
          at_risk_threshold = at_risk_threshold,
          survival_metric_convention = survival_metric_convention,
          audit_env = audit_env,
          multiclass_auc = multiclass_auc
        ),
        warning = fastml_muffle_foreach_warning
      )

      sub_calibrators <- NULL
      sub_thresholds <- NULL
      if (identical(task, "classification") && exists("n_classes", inherits = FALSE) && identical(n_classes, 2L)) {
        sub_resamp <- attr(sub_models, "guarded_resampling")
        sub_nested <- attr(sub_models, "nested_cv_results")
        sub_eng_names <- get_engine_names(sub_models)
        sub_oof_res <- suppressWarnings(fit_oof_calibrators_and_thresholds(
          models_list = sub_models,
          eng_names_map = sub_eng_names,
          resamp_res = sub_resamp,
          nested_res = sub_nested,
          truth_levels_bin = levels(sub_train[[label]]),
          threshold_spec = threshold_spec_resolved,
          resampling_disabled_flag = identical(sub_resampling_method, "none") && !(fraction >= 1.0 && custom_resamples)
        ))
        sub_calibrators <- sub_oof_res$calibrators
        sub_thresholds <- sub_oof_res$thresholds
      }

      # Evaluate models on the subset
      sub_eval <- evaluate_models(
        models = sub_models,
        train_data = sub_train,
        test_data = test_data,
        label = label_surv,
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
        summaryFunction = summaryFunction,
        multiclass_auc = multiclass_auc,
        calibrators = sub_calibrators,
        resolved_thresholds = sub_thresholds
      )


      # Extract the performance metric from each model evaluation
      perf_values <- sapply(sub_eval$performance, function(entry) {
        # entry may be a data frame (unwrapped single-engine) or a list of data frames
        perf_df <- if (inherits(entry, "data.frame")) entry else entry[[1]]
        val <- perf_df[perf_df$.metric == metric, ".estimate", drop = TRUE]
        if (length(val) == 0) NA_real_ else as.numeric(val[[1]])
      })

      # Compute the average performance (ignoring any missing values)
      avg_perf <- mean(perf_values, na.rm = TRUE)

      # Return a data frame for this fraction
      data.frame(Fraction = fraction, Performance = avg_perf)
    }

    # Apply the helper function to each fraction and combine the results
    df_lc <- do.call(rbind, lapply(fractions, run_curve))

    # Prepare the learning-curve plot without printing (avoid side effects)
    lc_plot <- ggplot(df_lc, aes(x = .data$Fraction, y = .data$Performance)) +
      geom_line(color = "blue") +
      geom_point(color = "blue") +
      labs(
        title = "Learning Curve",
        x = "Training Set Size (fraction)",
        y = paste("Mean", metric, "across models")
      ) +
      theme_minimal()
  } else {
    df_lc <- NULL
    lc_plot <- NULL
  }


  processed_test_data <- test_data
  if (!is.null(trained_recipe)) {
    processed_test_data <- tryCatch(
      {
        baked <- recipes::bake(trained_recipe, new_data = test_data)
        if (!is.null(label) && label %in% names(baked)) {
          baked <- baked[, setdiff(names(baked), label), drop = FALSE]
        }
        baked
      },
      # Training has already succeeded here, so this is reported rather than
      # fatal; but the stored copy is left unprocessed, and downstream use of
      # processed_test_data would otherwise silently mix the two representations.
      error = function(e) {
        warning(sprintf(
          paste0(
            "Could not apply the fitted recipe to the test data when assembling ",
            "the result object: %s\n",
            "`processed_test_data` therefore holds the unprocessed test data. ",
            "Reported model performance is unaffected, but treat that component ",
            "as raw rather than preprocessed."
          ),
          conditionMessage(e)
        ), call. = FALSE)
        test_data
      }
    )
  }

  result <- list(
    best_model = models[best_model_idx],
    best_model_name = best_model_name,
    performance = performance,
    predictions = predictions,
    oof_predictions = oof_predictions,
    preprocessor = trained_recipe,
    raw_train_data = raw_train_data,
    processed_train_data = processed_train_data,
    raw_test_data = test_data,
    processed_test_data = processed_test_data,
    label = label,
    task = task,
    models = models,
    metric = metric,
    class_threshold = class_threshold,
    class_thresholds = class_thresholds_named,
    calibrate_probs = calibrate_probs,
    calibrators = calibrators_named,
    multiclass_auc = multiclass_auc,
    selection = list(source = selection_source, metric = metric),
    positive_class = positive_class,
    event_class = event_class,
    engine_names = engine_names,
    learning_curve = list(
      data = df_lc,
      plot = lc_plot
    ),
    survival_brier_times = survival_brier_times,
    survival_t_max = survival_t_max,
    survival_metric_convention = survival_metric_convention,
    metric_bootstrap = list(enabled = bootstrap_ci, samples = bootstrap_samples, seed = bootstrap_seed),
    resampling_results = resampling_results,
    resampling_plan = resampling_plan,
    tuning_grid = tuning_grid,
    nested_cv = nested_results,
    audit = if (audit_env$enabled) list(log = audit_env$log, flagged = audit_env$unsafe) else NULL
  )
  class(result) <- "fastml"
  if (verbose) message("Training complete.")
  return(result)
}
