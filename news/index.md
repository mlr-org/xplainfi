# Changelog

## xplainfi (development version)

### Breaking changes

- `ConditionalARFSampler` defaults to `finite_bounds = "local"` (was
  `"no"`), as recommended for cARFi (Blesch et al., 2025): outer leaves
  are bounded by their empirical extrema, so conditional draws stay on
  the data manifold instead of extrapolating. `epsilon` defaults to
  `1e-3` (was `1e-15`, below double precision), so rows on a leaf’s
  boundary still match it. Evidence rows that fall outside every bounded
  leaf, e.g. new data beyond the training range, are now drawn from the
  unbounded leaves. Previously
  [`arf::forge()`](https://bips-hb.github.io/arf/reference/forge.html)
  silently drew them from a random leaf, which is a marginal draw.
  Sampled values differ from previous versions for the same seed
  ([\#88](https://github.com/mlr-org/xplainfi/issues/88)).
- `ConditionalKNNSampler` uses exactly `k` neighbors, and ties at the
  k-th distance are no longer expanded. Sampled values differ from
  previous versions for the same seed.
- `MarginalReferenceSampler` is renamed to `MarginalBackgroundSampler`
  and its `$reference_data` field to `$background_data`, following the
  term “background data” of the Shapley literature and software. The old
  class name and field remain as deprecated aliases that warn. The
  documentation uses “background” throughout, including for the data
  `MarginalSAGE` marginalizes over.
- `SAGE` methods: `se_threshold` now defaults to `0.025` (was `0.01`),
  matching the convergence criterion of the Python `sage` package, and
  `early_stopping` defaults to `FALSE` in the base class as it already
  did in `MarginalSAGE` and `ConditionalSAGE`. `min_permutations`
  consistently defaults to `10L` (the parameter set and `$compute()`
  fallback previously used `3L`).
- `SAGE$n_permutations_used` is defunct (accessing it is an error) in
  favor of the new `$budget` accessor.
  - Accordingly, `$convergence_history` has `budget` and `n_evals`
    columns in place of `n_permutations`.
  - The standard errors in `$convergence_history` are now
    Bessel-corrected and `NA` after a single permutation (previously
    `0`).
- `SAGE$n_permutations` is deprecated in favor of
  `$param_set$values$n_permutations`. It remains readable and writable
  as an alias but warns on access.

### New features

- `CFI`, `RFI`, and `ConditionalSAGE` gain a `refit_sampler` argument.
  With `TRUE`, each resampling iteration fits a copy of the sampler on
  its training rows and samples the test rows from it, as in cARFi
  (Blesch et al., 2025). By default the sampler stays fitted on all
  rows, which lets small ARF leaves or kNN neighborhoods return a test
  row’s own value and shrinks CFI towards zero. Not available for
  knockoff samplers
  ([\#90](https://github.com/mlr-org/xplainfi/issues/90),
  [\#91](https://github.com/mlr-org/xplainfi/issues/91)).
- `ConditionalKNNSampler` gains a `distance` argument (`"auto"`,
  `"euclidean"`, `"gower"`) to force a distance metric instead of
  selecting one from the conditioning feature types. It was documented
  but not implemented.
- `FeatureSampler$fit()` is a new method that fits a sampler on a subset
  of its task’s rows, and `$fit_row_ids` reports them.
  `ConditionalARFSampler` refits its forest,
  `ConditionalGaussianSampler` its moments, and the ctree and kNN
  samplers draw only from those rows
  ([\#90](https://github.com/mlr-org/xplainfi/issues/90)).
- `MarginalSAGE` and `ConditionalSAGE` gain an `estimator` argument
  selecting the Shapley-value estimator
  ([\#70](https://github.com/mlr-org/xplainfi/issues/70),
  [\#86](https://github.com/mlr-org/xplainfi/issues/86),
  [\#88](https://github.com/mlr-org/xplainfi/issues/88)).
  - `"permutation"` (the default) is the previous behavior, controlled
    by `n_permutations`.
  - `"kernel"` is the regression-based estimator of Covert & Lee (2021)
    as implemented by the Python `sage` package: unbiased KernelSHAP
    with paired coalition sampling on the stochastic SAGE game,
    i.e. every coalition draw is evaluated on a single test observation
    via the measure’s observation-wise loss. It is controlled by the new
    `n_coalitions` budget argument and requires a measure whose score is
    the mean of its observation-wise losses (`"obs_loss"` property, so
    `regr.mse` but not `regr.rmse`). Unlike the permutation estimator,
    it stops early by default (`early_stopping = TRUE`, as in the Python
    `sage` package), so `n_coalitions` (default `65536L`) is a cap:
    converging games typically need `1e4` to `1e5` draws. Its standard
    errors follow the closed-form covariance of Covert & Lee (2021, Eqs.
    10-13), and `early_stopping` / `se_threshold` apply to it like to
    the permutation estimator. For `ConditionalSAGE`, every draw
    conditions on its own coalition via the new
    `ConditionalSampler$sample_masked()` method, which
    `ConditionalARFSampler` implements as a single
    [`arf::forge()`](https://bips-hb.github.io/arf/reference/forge.html)
    call per chunk of draws; other samplers group rows by coalition.
  - `"exact"` enumerates all coalitions on small feature sets (capped by
    the new `max_features` argument) and computes SAGE values without
    coalition-sampling error, useful as a ground-truth reference for the
    sampling estimators. It takes no budget; setting `n_permutations` or
    `n_coalitions` with it is an error, and `$budget` reports
    `converged = NA`.
  - Setting the budget argument of a different estimator is an error;
    setting a convergence argument for an estimator that ignores it is a
    warning.
  - `$compute()` points out in a message (if `xplain_opt("verbose")`)
    when the sampling budget (`n_permutations`, or the `n_coalitions`
    cap of the kernel estimator) costs at least as many (observation,
    coalition) evaluations as exact enumeration on the test set, for 3
    to 12 features.
- `SAGE$budget` is a new read-only accessor reporting the estimator, its
  budget unit, the requested and actually used effort, the resulting
  number of coalition evaluations (`n_evals`), and whether the run
  converged.
- `SAGE$convergence()` is a new method returning the Monte Carlo
  standard errors of the final SAGE estimates (the last checkpoint of
  `$convergence_history`) and the convergence ratio compared against
  `se_threshold`. These are convergence diagnostics for the fixed model
  and test set, following Covert & Lee (2021, Section 4.3): they shrink
  with the sampling budget instead of with the amount of data, so a test
  based on them would reject for every feature given enough budget. They
  are therefore not a `ci_method` of `$importance()`, whose
  resampling-based methods apply to SAGE and already contain the Monte
  Carlo error.
- `SAGE$value_function()` is a new method returning the SAGE value
  function v(S) on every evaluated coalition, per resampling iteration.
  It is recorded by `estimator = "exact"`, which evaluates all `2^p`
  coalitions on the test set.
- [`sim_dgp_correlated_nonlinear()`](https://mlr-org.github.io/xplainfi/reference/sim_dgp_scenarios.md)
  is a new simulation DGP: identical to
  [`sim_dgp_correlated()`](https://mlr-org.github.io/xplainfi/reference/sim_dgp_scenarios.md)
  except that the causal effect of `x1` is a sine, so the spurious
  feature proxies a non-monotone effect.
- [`sim_dgp_independent_nonlinear()`](https://mlr-org.github.io/xplainfi/reference/sim_dgp_scenarios.md)
  is a new simulation DGP: identical to
  [`sim_dgp_independent()`](https://mlr-org.github.io/xplainfi/reference/sim_dgp_scenarios.md)
  except that `important1` has a sine effect and `important2` a
  quadratic one, isolating nonlinearity from interactions (which
  `tgen("friedman1")` covers).
- [`sim_dgp_toeplitz()`](https://mlr-org.github.io/xplainfi/reference/sim_dgp_scenarios.md)
  and
  [`sim_dgp_toeplitz_nonlinear()`](https://mlr-org.github.io/xplainfi/reference/sim_dgp_scenarios.md)
  are new simulation DGPs generalizing
  [`sim_dgp_correlated()`](https://mlr-org.github.io/xplainfi/reference/sim_dgp_scenarios.md)
  to `p` features with AR(1) Toeplitz correlation
  `cor(x_i, x_j) = r^|i-j|` and user-supplied linear coefficients
  `beta`, following the proof-of-concept simulation of the cARFi paper.
  The nonlinear variant applies cARFi’s symmetric step effect to every
  feature, so a linear learner sees no signal.

### Minor improvements

- `ConditionalGaussianSampler` computes conditional distributions in
  closed form from the mean and covariance it estimates at construction,
  instead of re-reading the task data and refitting a regression on
  every call. Samples are unchanged up to floating-point error, and
  repeated calls (as in `ConditionalSAGE` with the kernel estimator) are
  several times faster.
- `ConditionalKNNSampler` finds neighbors with
  [`FNN::get.knnx()`](https://rdrr.io/pkg/FNN/man/get.knn.html)
  (kd-tree, numeric conditioning sets) or
  [`gower::gower_topn()`](https://rdrr.io/pkg/gower/man/gower_topn.html)
  (mixed types) instead of a per-row R distance loop, which is several
  times faster and needs constant memory in the number of training rows.
  `FNN` is a new Suggests dependency.
- `SAGE` methods: with `early_stopping = TRUE`, exhausting the budget
  without meeting the criterion now warns instead of passing silently.
  The warning reports the convergence ratio reached and forecasts the
  budget the threshold would need, since the standard errors shrink as
  one over the square root of the budget.
- `SAGE$reset()` now also clears `$convergence_history`, `$converged`,
  and `$budget`, which previously survived a reset.
- `SAGE$budget` and `$convergence_history` gain an `n_rows` column, the
  number of model rows predicted, which makes the cost of the estimators
  comparable (a kernel coalition evaluation costs `n_samples` rows, a
  permutation or exact one `n_test * n_samples`).

### Bug fixes

- Perturbation-based methods (`PFI`, `CFI`, `RFI`) and `SAGE` methods no
  longer return wrong importances for probabilistic classifiers whose
  `$predict_newdata_fast()` yields unnamed or mislabeled probability
  columns, such as `classif.log_reg` with mlr3 \<= 1.8.0, where every
  feature received the same importance. Such predictions now fall back
  to `$predict_newdata()`
  ([\#89](https://github.com/mlr-org/xplainfi/issues/89)).
- `ConditionalSAGE` standard errors now include the sampling error of
  the empty-coalition loss, which every permutation or coalition draw of
  a run shares. It is evaluated twice with independent conditional
  samples, and their disagreement enters the standard errors of the
  permutation and kernel estimators. Previously, the standard errors
  understated the run-to-run variability at large budgets (down to about
  half of it with `n_samples = 20`). `MarginalSAGE` is unaffected, since
  its empty coalition is fixed by the reference data. Since this error
  does not shrink with the budget, a `se_threshold` below it cannot be
  met; the not-converged warning then says so and points to `n_samples`
  instead of the budget. Permutation results for a given seed change,
  since the empty coalition is now evaluated in a separate call.
- `FeatureImportanceMethod$importance(standardize = TRUE)` no longer
  permanently modifies the stored scores of SAGE methods by reference;
  repeated calls previously compounded the standardization.
- `PFI`, `CFI`, and `RFI` no longer report integer positions instead of
  feature (or group) names in the `feature` column of `$scores()`,
  `$importance()`, and `$obs_loss()` when a non-sequential
  [`future::plan()`](https://future.futureverse.org/reference/plan.html)
  is active. Scores and their order were unaffected, only the labels
  were lost.
- `PFI`, `CFI`, and `RFI` no longer relay package startup messages from
  worker processes on every `$compute()` when a parallel backend is
  active.
- `SAGE` methods now negate the scores of measures that are maximized
  (`measure$minimize = FALSE`, e.g. `classif.acc`), so positive SAGE
  values mean “improves performance” for every measure; previously such
  measures yielded sign-flipped values.
- `SAGE` methods now support binary-classification measures on
  probabilities such as `classif.bbrier`, which previously aborted with
  an assertion error on the probability matrix.

## xplainfi 1.2.0

CRAN release: 2026-07-24

### Behavior changes

- `WVIM` and `LOCO` now default to `n_repeats = 1`, and the argument may
  be removed for these refit-based methods in the future
  ([\#84](https://github.com/mlr-org/xplainfi/issues/84)).
  - For refit-based methods, computational budget is better spent on
    more resampling iterations (which stabilize the FI estimate) than on
    repeated refits within a single resampling iteration.

### New features

- `FeatureSampler$sample()` and `$sample_newdata()` gain a
  `samples_per_row` argument (default `1L`).
  - With `samples_per_row > 1` the sampler returns
    `samples_per_row * length(row_ids)` rows in draw-major order (one
    block of all input rows per draw), default behaviour is unchanged.
  - All in-package samplers implement `samples_per_row` natively.
- `WVIM` and `LOCO` gain a `batch_size` constructor argument (default
  `NULL`) to parallelize refits.
  - It controls how many refits (`design_points`) are dispatched per
    internal
    [`mlr3::benchmark()`](https://mlr3.mlr-org.com/reference/benchmark.html)
    call via the `mlr3fselect::fs("design_points")` fselector.
  - `NULL` keeps the prior sequential single-refit behaviour (bbotk
    default of one design point per call). Set a positive integer
    (e.g. the number of `future`/`mirai` workers) so mlr3 can spread
    refits across workers. Previously they were dispatched one at a time
    and backends sat idle during LOCO/WVIM computation.
  - Post-benchmark aggregation keys on the per-design-point
    resample-result `uhash`, so scores/obs-losses are attributed
    correctly for any `batch_size`.

### Performance

- `PerturbationImportance` (`PFI`/`CFI`/`RFI`) and `ConditionalSAGE` now
  pass `samples_per_row = n_repeats` / `n_samples` to the sampler on
  unique test rows instead of externally replicating row IDs.
  - For `ConditionalARFSampler` this calls `arf::forge(n_synth = ...)`
    on `n_test` unique evidence rows rather than `n_synth = 1` on
    replicated rows: much faster at scale, and it dodges an int32
    overflow inside
    [`arf::forge`](https://bips-hb.github.io/arf/reference/forge.html)
    for large `n_test * n_repeats`.
  - Marginal SAGE (`MarginalSAGE`) does not use a `FeatureSampler` and
    is unaffected.
- `PerturbationImportance` now forges sequentially inside each mirai
  daemon, since the outer mirai layer already parallelizes across
  features; a `ConditionalARFSampler` with `parallel = TRUE` no longer
  nests
  [`arf::forge()`](https://bips-hb.github.io/arf/reference/forge.html)
  parallelism inside workers (which would oversubscribe cores). The
  sampler’s `parallel` flag still drives fit-time parallelism
  (`adversarial_rf`/`forde`) as before.

### Bug fixes

- `$importance()` with a test-based `ci_method` (`"lei"`, `"cpi"`) now
  warns and returns `NA` inference fields for a feature whose hypothesis
  test errors, instead of aborting the whole call; this guards against
  an R-devel (2026-05) change to
  [`stats::wilcox.test`](https://rdrr.io/r/stats/wilcox.test.html) that
  errors on many-ties or many-zeros inputs.
- `relation = "ratio"` importances now return `NA` (with a warning)
  instead of `Inf`/`NaN` for features whose baseline score is `0`.
- `PerturbationImportance` no longer calls `$obs_loss()` without
  `measure`, which errored when `measures` was not the task default.
- `ConditionalARFSampler$sample()` now errors when `parallel = TRUE` but
  no parallel backend is registered, e.g. after deserializing a sampler
  in a new session.
- `ConditionalARFSampler` no longer returns under-sampled (and, with
  `samples_per_row > 1`, partially `NA`-filled) output when
  `conditioning_set` is empty.
  - `arf::forge(evidence = NULL, n_synth = k)` returns only `k`
    unconditional draws, not `nrow(data) * k`; the previous code path
    silently recycled a single sample across all output rows when
    `samples_per_row = 1L`. The marginal case now requests
    `nrow(data) * samples_per_row` independent draws so every (instance,
    draw) pair gets its own sample.
  - In practice this only affected `ConditionalSAGE` (empty conditioning
    set on every empty coalition); CFI/RFI/PFI condition on the
    complement of the perturbed feature and never trigger the
    empty-conditioning path. As a side effect, `ConditionalSAGE`
    importance estimates for noise features are now substantially less
    inflated under the same `n_permutations` / `n_samples` budget.

### Internal changes

- The `KnockoffSampler` `n_repeats > iters` cap-and-warn behaviour moved
  from `PerturbationImportance$initialize()` into
  `KnockoffSampler$sample()` itself; behaviour is unchanged.

## xplainfi 1.1.0

CRAN release: 2026-02-26

### New features

- Use of a pre-trained `mlr3` learner is now supported in
  `PerturbationImportance` (`PFI`, `CFI`, `RFI`) and `SAGE` methods.
  - Requires the provided `Resampling` to be instantiated and consist of
    a single iteration, e.g. there must be only 1 test set.
  - The `rsmp_all_test(task)` utility can be used to construct a
    single-iteration `Resampling` object from a given `Task` where all
    observations are aligned to the test set and the train set is empty.
    We will likely refine the API around this in the future.
  - Internally, a `ResampleResult` will be constructed from the given
    `learner`, `task`, and `resampling` arguments, which is then
    consistent with the previous default of performing
    [`resample()`](https://mlr3.mlr-org.com/reference/resample.html) to
    get trained learners for each resampling iteration.

### Inference

- New `ci_method = "lei"` for `WVIM`/`LOCO`: distribution-free inference
  based on Lei et al. (2018), testing observation-wise loss differences.
  Defaults to Wilcoxon signed-rank test with median aggregation.
  Supports t-test, Fisher permutation, and binomial (sign) tests.
  Requires a decomposable measure (with `$obs_loss()`).
- New `p_adjust` parameter in `$importance()` for multiplicity
  correction across all `ci_method`s that produce p-values (`"raw"`,
  `"nadeau_bengio"`, `"cpi"`, `"lei"`). Accepts any method from
  [`stats::p.adjust.methods`](https://rdrr.io/r/stats/p.adjust.html)
  (e.g. `"holm"`, `"bonferroni"`, `"BH"`). Default is `"none"`. When
  `"bonferroni"`, confidence intervals are also adjusted (alpha/k). For
  other methods, only p-values are adjusted because sequential/adaptive
  procedures lack a clean per-comparison alpha for CI construction.
- Parametric `ci_method`s (`"raw"`, `"nadeau_bengio"`) return `se`,
  `statistic`, `p.value`, `conf_lower`, and `conf_upper` columns. The
  `"quantile"` method returns only `conf_lower` and `conf_upper` (no
  `se`, `statistic`, or `p.value`).
- Parametric `ci_method`s support `alternative = "greater"` (one-sided)
  or `alternative = "two.sided"` (the default) to test H0: importance
  \<= 0 vs H1: importance \> 0, or H0: importance = 0 vs H1: importance
  != 0, respectively. For `"quantile"`, `alternative` controls whether
  the interval is one-sided (`"greater"`: finite lower bound,
  `conf_upper = Inf`) or two-sided (both bounds finite).
- Improved documentation for all CI methods in
  `FeatureImportanceMethod`, explaining how p-values and confidence
  intervals are calculated for each method.
- CFI documentation distinguishes between CPI (knockoff-based inference,
  Watson & Wright 2021) and cARFi (ARF-based inference, Blesch et
  al. 2025).

### Minor user-facing changes

- Bump the defaults for `n_repeats` in favor of stability
  - For `PerturbationImportance` methods (`PFI`, `CFI`, `RFI`):
    `n_repeats` is now 30
  - `LOCO` and `WVIM`: `n_repeats` is now 30 as well.
  - Since the refitting methods will be more expensive than the
    perturbation-based methods, users will have to decrease this value
    if runtime becomes impractical, but now at least the package default
    is no longer `n_repeats = 1`, which is obviously too small.

### Testing improvements

- Replaced `ranger` with `rpart` in most tests where a flexible learner
  was unnecessary.
- Added omnibus `expect_method_output()` expectation that validates all
  three main outputs (`$importance()`, `$scores()`, `$obs_loss()`) of a
  computed method.
- Removed overly abstract test helper functions (`test_basic_workflow`,
  `test_with_resampling`, `test_custom_sampler`) and inlined their logic
  at call sites for better readability.
- Use `ConditionalGaussianSampler` instead of `ConditionalARFSampler` in
  tests that don’t specifically test ARF functionality.
- Set explicit `n_repeats` values in all tests (1L for functional, 5L
  for plausibility).

## xplainfi 1.0.0 - Initial CRAN release

CRAN release: 2026-01-30

The major version bump is largely to mark the occasion that the package
is now considered “released”.

### Minor changes

- Removed the `fippy` comparison article since a more comprehensive
  comparison is now available in
  [xplainfi-benchmark](https://github.com/jemus42/xplainfi-benchmark).
- Clean up various documentation issues and other metadata.
- Adjusted the `min_permutations` default in `SAGE` methods to 10 rather
  than 3, since the previous value was found to lead to spurious early
  stopping.
- Fix `sim_dgp_ewald` lading to erroneous variances when compared to
  their settings.
- Reduce runtime of tests (mostly by using less ARF and more Gaussian
  sampling)
- Remove `KnockoffSequentialSampler` as the `seqknockoff` package is not
  available on CRAN or R-universe. `KnockoffSampler` with the
  corresponding `knockoff_fun = seqknockoff::knockoffs_seq` still works.

## xplainfi 0.2.1

- Simplify `sim_dgp_confounded`, removing `x2` which doesn’t add
  anything interesting over `x1`.
- Ensure integers are preserved in Gaussian samplers
- Fix compatibility with mlr3 \>= 1.3.0 due to the change in the way
  `obs_loss()` is computed (see
  <https://github.com/mlr-org/mlr3/pull/1411>).
- Methods not allowing `measure` to be unspecified and falling back to a
  `task_type`-specific default measure

## xplainfi 0.2.0

### User-facing API improvements

#### Importance aggregation and confidence intervals

- `$importance()` gains `ci_method` parameter for variance estimation
  ([\#40](https://github.com/mlr-org/xplainfi/issues/40)):
  - `"none"` (default): Simple aggregation without confidence intervals
  - `"raw"`: Uncorrected variance estimates (informative only, CIs too
    narrow)
  - `"nadeau_bengio"`: Variance correction by Nadeau & Bengio (2003) as
    recommended by Molnar et al. (2023)
  - `"quantile"`: Empirical quantile-based confidence intervals
  - `"cpi"`: Conditional Predictive Impact for perturbation methods
    (PFI/CFI/RFI), supporting t-, Wilcoxon-, Fisher-, and binomial tests
- CPI is now properly scoped to `PerturbationImportance` methods only
  (not available for WVIM/LOCO or SAGE)
- `$importance()` gains `standardize` parameter to normalize scores to
  \[-1, 1\] range
- `$importance()` and `$scores()` gain `relation` parameter (default:
  `"difference"`) to compute importances as difference or ratio of
  baseline and post-modification loss
  - Moved from `$compute()` to avoid recomputing predictions/refits when
    changing aggregation method

#### Data simulation helpers

- Add focused simulation DGPs for testing importance methods:
  - [`sim_dgp_independent()`](https://mlr-org.github.io/xplainfi/reference/sim_dgp_scenarios.md):
    Baseline with additive independent effects
  - [`sim_dgp_correlated()`](https://mlr-org.github.io/xplainfi/reference/sim_dgp_scenarios.md):
    Highly correlated features (PFI fails, CFI succeeds)
  - [`sim_dgp_mediated()`](https://mlr-org.github.io/xplainfi/reference/sim_dgp_scenarios.md):
    Mediation structure (total vs direct effects)
  - [`sim_dgp_confounded()`](https://mlr-org.github.io/xplainfi/reference/sim_dgp_scenarios.md):
    Confounding structure
  - [`sim_dgp_interactions()`](https://mlr-org.github.io/xplainfi/reference/sim_dgp_scenarios.md):
    Interaction effects between features
- Each DGP illustrates specific methodological challenges for importance
  methods

#### Observation-wise losses and predictions

- `$obs_loss()` computes observation-wise importance scores when
  `measure` has a `Measure$obs_loss()` method
- `$predictions` field stores prediction objects for further analysis

#### Grouped feature importance

- `PerturbationImportance` and `WVIM` methods support `groups` parameter
  for grouped feature importance:
  - Example:
    `groups = list(effects = c("x1", "x2", "x3"), noise = c("noise1", "noise2"))`
  - In output, `feature` column contains group names instead of
    individual features
  - Allows measuring importance of feature sets rather than individual
    features

### Method-specific improvements

#### WVIM (Williamson’s Variable Importance Measure)

- Generalizes LOCO (Leave-One-Covariate-Out) and LOCI
  (Leave-One-Covariate-In)
- Implemented using `mlr3fselect` for cleaner internals
- Parameter renamed: `iters_refit` → `n_repeats` for consistency

#### PerturbationImportance (PFI, CFI, RFI)

- **Performance improvements**:
  - Uses `learner$predict_newdata_fast()` for faster predictions
    (requires mlr3 \>= 1.1.0)
  - Batches permutation iterations internally to reduce
    `sampler$sample()` calls
  - New `batch_size` parameter to control memory usage with large
    datasets
- **Parallelization support**:
  - Parallel execution via `mirai` or `future` backends
  - Set up with
    [`mirai::daemons()`](https://mirai.r-lib.org/reference/daemons.html)
    or
    [`future::plan()`](https://future.futureverse.org/reference/plan.html)
  - Parallelizes across features within each resampling iteration
- Parameter renamed: `iters_perm` → `n_repeats` for consistency

#### Feature Samplers

- **Breaking changes**:
  - Refactored API separates task-based vs external data sampling
    ([\#49](https://github.com/mlr-org/xplainfi/issues/49)):
    - `$sample(feature, row_ids)`: Samples from stored task using row
      IDs
    - `$sample_newdata(feature, newdata)`: Samples from external data
  - Renamed sampler classes for hierarchical consistency:
    - `PermutationSampler` → `MarginalPermutationSampler`
    - `ARFSampler` → `ConditionalARFSampler`
    - `GaussianConditionalSampler` → `ConditionalGaussianSampler`
    - `KNNConditionalSampler` → `ConditionalKNNSampler`
    - `CtreeConditionalSampler` → `ConditionalCtreeSampler`
  - Standardized parameter name: `conditioning_set` for features to
    condition on
- **New samplers**:
  - `MarginalSampler`: Base class for marginal sampling methods
  - `MarginalReferenceSampler`: Samples complete rows from reference
    data (for SAGE)
  - `KnockoffSampler`: Knockoff-based sampling
    ([\#16](https://github.com/mlr-org/xplainfi/issues/16) via
    [@mnwright](https://github.com/mnwright))
    - Convenience wrappers: `KnockoffGaussianSampler`,
      `KnockoffSequentialSampler`
    - Supports `row_ids`-based sampling
    - `iters` parameter for multiple knockoff iterations
    - Compatible with CFI (not RFI/SAGE)

#### SAGE (Shapley Additive Global Importance)

- **Bug fix**: `ConditionalSAGE` now properly uses conditional sampling
  (was accidentally using marginal sampling)

- **Performance improvements**:

  - Uses `learner$predict_newdata_fast()` for faster predictions
  - `batch_size` parameter controls memory usage for large coalitions

- **Convergence tracking**
  ([\#29](https://github.com/mlr-org/xplainfi/issues/29),
  [\#33](https://github.com/mlr-org/xplainfi/issues/33)):

  - Enable with `early_stopping = TRUE`
  - Stops when relative standard error falls below `se_threshold`
    (default: 0.01)
  - Requires at least `min_permutations` (default: 3)
  - Checks convergence every `check_interval` permutations (default: 1)
  - New fields:
    - `$converged`: Boolean indicating if convergence was reached
    - `$n_permutations_used`: Actual permutations used (may be less than
      requested)
    - `$convergence_history`: Per-feature importance and SE over
      permutations
  - `$plot_convergence()`: Visualize convergence curves
  - Convergence tracked for first resampling iteration only

## xplainfi 0.1.0

- Initial prototype with
  - PFI
  - CFI and RFI (via `arf`-powered conditional sampling)
  - SAGE (marginal and conditional, the latter via `arf`)
  - LOCO and LOCI
- Includes comparison to reference implementation in Python via `fippy`
