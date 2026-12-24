---
title: 'fastml: An R package for leakage-aware machine learning workflows with fold-local preprocessing'
tags:
  - R
  - machine learning
  - data leakage
  - cross-validation
  - reproducibility
  - survival analysis
authors:
  - name: Selcuk Korkmaz
    orcid: 0000-0003-4632-6850
    corresponding: true
    affiliation: 1
  - name: Dincer Goksuluk
    orcid: 0000-0002-2752-7668
    affiliation: 2
  - name: Eda Karaismailoglu
    orcid: 0000-0003-3085-7809
    affiliation: 3
affiliations:
  - name: Faculty of Medicine, Department of Biostatistics and Medical Informatics, Trakya University, Edirne 22030, Türkiye
    index: 1
    ror: 00xa0xn82
  - name: Faculty of Medicine, Department of Biostatistics, Sakarya University, Sakarya 54290, Türkiye
    index: 2
    ror: 04ttnw109
  - name: Faculty of Medicine, Department of Medical Informatics, University of Health Sciences, Ankara 06010, Türkiye
    index: 3
    ror: 03k7bde87
date: 18 September 2026
bibliography: paper.bib
---

# Summary

Preprocessing leakage happens when a data-dependent transformation, such as
scaling, imputation, class rebalancing or feature construction, is estimated on
the whole dataset before resampling. Each fold's held-out observations have then
already influenced the data the model trains on, compromising the validity of
the resulting performance estimate [@kaufman2012leakage]. Although leakage often
inflates apparent performance—particularly when outcome labels inform the
transformation—@moscovich2022preprocessing showed that unsupervised
preprocessing outside resampling can bias cross-validation estimates in either
direction (positively or negatively), depending on the data-generating
mechanism, the learning algorithm and the cross-validation scheme. Leakage more
broadly is widespread. One survey of
machine-learning-based science found it in 294 papers across seventeen fields
[@kapoor2023leakage], and in connectome-based neuroimaging, leakage through
feature selection has been shown to inflate prediction performance substantially
[@rosenblatt2024leakage].

`fastml` is an R package that trains, tunes and compares machine-learning models
through a single call. In `fastml`, *fold-local* preprocessing (preprocessing
re-estimated independently within each fold) is the default execution path and
not a convention the user has to remember to follow. Every data-dependent
transformation is estimated inside each resampling split from that split's
analysis data alone, then applied to the corresponding assessment data. The
package covers classification, regression and survival tasks, and it offers
resampling designs that respect grouping and time order alongside ordinary
cross-validation. The evaluation design stays explicit and under the user's
control.

# Statement of need

Modular machine-learning frameworks break modelling into resampling,
preprocessing, model specification and evaluation. Modularity is useful, but it
also puts the burden of correct composition on the user, who has to apply the
steps in the right order and keep training and assessment data strictly
separated. Experienced practitioners still get this wrong in grouped, nested or
time-ordered designs, because a leaky pipeline is a perfectly valid pipeline: it
runs, it produces a number, and nothing in the output suggests that anything is
wrong.

We wrote `fastml` for applied researchers who need a defensible performance
estimate more than they need a maximally flexible pipeline. For that audience a
silent error is expensive, and the freedom to compose a pipeline in any order is
worth little. Every framework discussed below can express a safe workflow. The
harder question is how easily each one can also express an unsafe workflow by
accident.

`fastml` answers that by narrowing the interface. Its preprocessing arguments
compile to untrained specifications that are estimated only inside the resampling
loop. A recipe that has already been passed through `prep()` may carry
parameters estimated outside that loop, so the package rejects it before training
begins. The restriction is deliberate; its costs and residual risks are set out
under Limitations.

# State of the field

Four R frameworks are the obvious points of comparison. `caret` [@kuhn2008caret]
offers a legacy unified training interface. `tidymodels` [@kuhn2020tidymodels]
emphasises explicit composition of recipes, model specifications, workflows and
resampling. `mlr3` [@lang2019mlr3] provides an object-oriented task and learner
design with a strong benchmarking culture, and `h2o` [@fryda2020h2o] supplies an
integrated AutoML system with its own training engine.

The comparison that matters most is with `mlr3pipelines`
[@binder2021mlr3pipelines], because it couples preprocessing to evaluation in
much the same way. Its `GraphLearner` composes preprocessing and a learner into a
single object that is re-fitted on the training part of every fold, so fold-local
preprocessing is already structural there and no separate guard is needed.
`tidymodels` and `mlr3` can express leakage-safe workflows too. They can also
express leakage-prone ones, just as easily and with no diagnostic.

`fastml` was developed not because existing frameworks cannot support safe
workflows, but because using them safely depends on the user's configuration and
expertise. Its main distinctions are the default workflow and the constraints it
enforces. The package restricts supported pipeline structures so that
preprocessing always stays inside the resampling loop, and it rejects
unsupported designs rather than running an approximation that could compromise
the validity of the estimate. Survival modelling calls for a more qualified
comparison. Specialised frameworks such as `mlr3proba` [@sonabend2021mlr3proba]
offer comparable or broader capabilities, and the contribution of `fastml` there
lies in a consistent interface across heterogeneous learners rather than in
greater methodological depth.

# Software design

Under the guarded path, `fastml` works through each fold $k$ in turn
(\autoref{fig:placement}). It builds the split, fits a fresh preprocessing
specification on the analysis data $D^{(k)}_{\text{analysis}}$ alone, applies
that fold-trained specification to both $D^{(k)}_{\text{analysis}}$ and
$D^{(k)}_{\text{assess}}$, and only then fits and evaluates the model. The
assessment set is never used to estimate the transformation, only to be
transformed by it. By default (`use_default_tuning = FALSE`), models are fitted
with fixed default hyperparameters so that resampling evaluates candidate
algorithms directly. Hyperparameter tuning runs only when the user sets
`use_default_tuning = TRUE` or provides explicit candidate values via
`tune_params` (with `tuning_strategy` not set to `"none"`), and executes inside
the same guarded resampling loop so that hyperparameter selection inherits
fold-local preprocessing instead of undermining it. Under ordinary
cross-validation, the same resamples are used for both hyperparameter selection
and cross-validated scoring, whereas `nested_cv` isolates tuning within inner
folds and reserves outer folds strictly for performance assessment, mitigating
the selection bias that arises when one set of folds serves both roles
[@varma2006bias].

![Where preprocessing is estimated. **(A)** Estimating a data-dependent
transformation on the whole dataset before resampling lets each fold's assessment
observations influence the data the model trains on, biasing the resulting
performance estimate. **(B)** The guarded path that `fastml` follows. The
transformation is re-estimated from each fold's analysis part alone and then
applied to both parts, so the assessment part is only ever transformed, never
used to estimate the transformation itself.\label{fig:placement}](paper-figures/preprocessing-placement.png)

The second design consideration concerned which requests the software should reject.
Fold-local preprocessing addresses one source of leakage, but valid evaluation also
requires a resampling design that accounts for dependencies in the data. For
example, correlated observations from the same entity may be assigned to different
folds [@roberts2017crossvalidation], or training observations may occur after the
assessment period [@bergmeir2012crossvalidation]. `fastml` supports grouped,
blocked and rolling resampling designs for these settings, and it returns an
error when a requested design cannot be executed as specified. In particular,
execution stops if `blocked_cv` is used without an ordering column, if
`grouped_cv` is used without grouping columns, or if a design that requires
ordered data receives observations that are not sorted in ascending order of the
ordering variable.

The initial holdout split follows the same principles. When `data` and
`test_size` are supplied together, the split is determined by the dependence
structure the user has declared. If grouping columns (`group_cols`) are
provided, entire groups are assigned to the holdout set. If an ordering column
(`block_col`) is provided, the final proportion of observations in temporal
order is held out. When both `group_cols` and `block_col` are supplied—as in
longitudinal or repeated-measures data—`fastml` enforces both restrictions
simultaneously on the initial holdout split: after verifying that the data are
sorted by `block_col`, it searches for an interior cut point closest to
`test_size` that no group's observed time span crosses, keeping every group
intact on one side of the temporal boundary. If groups are interleaved in time
such that every candidate interior cut would place at least one group on both
sides (for example, when the same individuals are observed across the full study
period), no admissible partition exists and `fastml` stops with an error rather
than silently relaxing either constraint, directing the user to supply a
pre-split `train_data`/`test_data` pair or prioritise one restriction. Within
the resampling loop itself, the built-in splitters enforce either grouping
(`grouped_cv`) or temporal order (`blocked_cv`, `rolling_origin`) individually,
while custom `resamples` can be supplied when a study requires bespoke joint
folds. When neither `group_cols` nor `block_col` is given, the package uses a
random row-wise split, stratified by the outcome for classification. This
ensures that grouped cross-validation is never combined with a row-wise holdout.

# Core functionality

A single `fastml()` call trains and compares models from 15 classification, 14
regression and 11 survival model families, mostly through established engines in
the `tidymodels` ecosystem. The package supports seven resampling designs:
ordinary and repeated cross-validation (`cv`, `repeatedcv`), the bootstrap
(`boot`), `grouped_cv`, `blocked_cv`, `rolling_origin` and `nested_cv`, while
the `none` option provides holdout evaluation without resampling.

Survival modelling is supported through both `parsnip`-compatible engines and
native implementations. The latter include the XGBoost accelerated failure time
model [@barnwal2020aft] and a piecewise-exponential model implemented through
`flexsurv` [@jackson2016flexsurv]. Additional features include exploratory
diagnostics and model interpretation using permutation importance, accumulated
local effects (ALE), LIME, individual conditional expectation (ICE) curves,
surrogate trees and counterfactual explanations.

# Example workflow

```r
library(fastml)

fit <- fastml(
  data       = my_data,
  label      = "outcome",
  algorithms = c("rand_forest", "logistic_reg"),
  resampling_method = "cv",
  folds      = 10
)

summary(fit)                 # cross-validated comparison and the selected model
plot(fit, type = "roc")
predict(fit, newdata = new_rows)
```

Preprocessing options, including `impute_method`, `scaling_methods` and
`balance_method`, are specified in the same call. Each option defines an
untrained preprocessing step that is estimated using only the analysis portion
of each fold. Dependence structure is declared in the same call: `group_cols`
identifies grouping variables, while `block_col` defines the ordering variable
for `blocked_cv` or `rolling_origin`. These settings determine both the initial
holdout split and the resampling folds.

# Limitations

The safeguards described above apply only inside a `fastml()` call, and three
limitations remain.

First, the package cannot detect or undo preprocessing performed before the
call. If the input data have already been scaled, imputed, rebalanced or
filtered by feature selection using all observations, every fold inherits that
leakage. Data-dependent preprocessing should be left to the package's own
arguments or to an untrained recipe.

Second, the checks on user-supplied recipes are a safeguard, not a guarantee.
`fastml` rejects trained recipes and recipes with steps that embed a data frame
or reference the global environment, but it inspects a recipe's structure, not
the origin of the values it holds. A custom step can therefore still carry a
statistic computed from the full dataset, such as a mean or a list of selected
features, that looks no different from a legitimate constant.

Third, the narrow interface excludes arbitrary pipeline structures, tuning of
preprocessing parameters and stacking. Users who need these should turn to a
modular framework and take responsibility for composing it correctly.

# Research impact statement

`fastml` has been used in three peer-reviewed studies by research groups
independent of its developers. @sun2026sla used it to compare random forest,
XGBoost, neural network and LightGBM models when building a global atlas of
specific leaf area from 24,237 measurements of 5,687 vascular plant species. The
analysis script they archived with their data calls `fastml()` directly
(<https://doi.org/10.6084/m9.figshare.29666732>). Two clinical studies also used
the package. @salgadogarza2026 developed and internally validated models of
increased healthcare utilisation among 7,535 patients who underwent colectomy
for inflammatory bowel disease. @li2026npc compared classification and
regression models in a study of circulating microbial metabolites as predictors
of tumour relapse and chemotherapy efficacy in nasopharyngeal carcinoma.

We also use the package in our own applied work. @yamasan2026cad implemented
every modelling step with `fastml` in a cross-platform blood-transcriptomics
study of coronary artery disease, and its full analysis code is public. A
separate methodological study by the developers [@korkmaz2026fastmlpaper]
evaluates the package through simulation and applied case studies. Since
`fastml` first appeared on CRAN in November 2024, it has been downloaded about
109,000 times across 15 releases.

# AI usage disclosure

We used Anthropic's Claude models through Claude Code during the development of
`fastml` and the preparation of this manuscript.
For software development, AI assistance supported defect identification, diagnosis
and the drafting of code and tests. The authors wrote the manuscript and used
AI solely to improve language clarity and concision. All package design decisions
were made by the authors. Every AI-assisted software change was reviewed, tested
and approved before inclusion, and all AI-assisted manuscript edits were checked
by the authors. The authors take full responsibility for the software and the
manuscript, including any remaining errors.

# Conflicts of interest and funding

We declare no financial conflicts of interest. The work received no external
funding.

# Acknowledgements

We thank the users who reported issues against the package. Their feedback shaped
its interface and its resampling behaviour.

# References
