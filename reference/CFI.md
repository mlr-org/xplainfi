# Conditional Feature Importance

Implementation of CFI using modular sampling approach

## Details

CFI replaces feature values with conditional samples from the
distribution of the feature given the other features. Any
[ConditionalSampler](https://mlr-org.github.io/xplainfi/reference/ConditionalSampler.md)
or
[KnockoffSampler](https://mlr-org.github.io/xplainfi/reference/KnockoffSampler.md)
can be used.

### Which rows the sampler is fitted on

By default the sampler is fitted once on all rows of the task, test rows
included, and shared by all resampling iterations. A sampler that has
seen a test row can return values close to that row's own value: a small
leaf of
[ConditionalARFSampler](https://mlr-org.github.io/xplainfi/reference/ConditionalARFSampler.md)
or a small neighborhood of
[ConditionalKNNSampler](https://mlr-org.github.io/xplainfi/reference/ConditionalKNNSampler.md)
contains the row itself. Such draws carry less perturbation than draws
from the conditional distribution, which shrinks CFI towards zero, the
more so the smaller the leaves or neighborhoods. With
`refit_sampler = TRUE`, each resampling iteration fits a copy of the
sampler on its training rows only (see
[FeatureSampler](https://mlr-org.github.io/xplainfi/reference/FeatureSampler.md)`$fit()`)
and samples the test rows from it. This is the procedure of cARFi
(Blesch et al., 2025, Algorithm 1), and it costs one sampler fit per
resampling iteration.

### Statistical Inference

Two approaches for statistical inference are primarily supported via
`$importance(ci_method = "cpi")`:

- **CPI** (Watson & Wright, 2021): The original Conditional Predictive
  Impact method, designed for use with knockoff samplers
  ([KnockoffGaussianSampler](https://mlr-org.github.io/xplainfi/reference/KnockoffGaussianSampler.md)).

- **cARFi** (Blesch et al., 2025): CFI with ARF-based conditional
  sampling
  ([ConditionalARFSampler](https://mlr-org.github.io/xplainfi/reference/ConditionalARFSampler.md)),
  using the same CPI inference framework.

Both require a decomposable measure (e.g., MSE) and out-of-sample
evaluation. CPI inference is guaranteed to be valid with holdout (a
single train/test split). With cross-validation, test observations are
i.i.d. but models are fit on overlapping training data, which may affect
inference coverage. With bootstrap or subsampling, both non-i.i.d. test
observations and overlapping training data can be an issue. See
`vignette("inference", package = "xplainfi")` for details.

Available tests: `"t"` (t-test), `"wilcoxon"` (signed-rank), `"fisher"`
(permutation), `"binomial"` (sign test). The Fisher test is recommended.

Method-agnostic inference methods (`"raw"`, `"nadeau_bengio"`,
`"quantile"`) are also available; see
[FeatureImportanceMethod](https://mlr-org.github.io/xplainfi/reference/FeatureImportanceMethod.md)
for details.

For a comprehensive overview of inference methods including usage
examples, see `vignette("inference", package = "xplainfi")`.

## References

Watson D, Wright M (2021). “Testing Conditional Independence in
Supervised Learning Algorithms.” *Machine Learning*, **110**(8),
2107–2129.
[doi:10.1007/s10994-021-06030-6](https://doi.org/10.1007/s10994-021-06030-6)
.

Blesch K, Koenen N, Kapar J, Golchian P, Burk L, Loecher M, Wright M
(2025). “Conditional Feature Importance with Generative Modeling Using
Adversarial Random Forests.” *Proceedings of the AAAI Conference on
Artificial Intelligence*, **39**(15), 15596–15604.
[doi:10.1609/aaai.v39i15.33712](https://doi.org/10.1609/aaai.v39i15.33712)
.

## Super classes

[`FeatureImportanceMethod`](https://mlr-org.github.io/xplainfi/reference/FeatureImportanceMethod.md)
-\>
[`PerturbationImportance`](https://mlr-org.github.io/xplainfi/reference/PerturbationImportance.md)
-\> `CFI`

## Methods

### Public methods

- [`CFI$new()`](#method-CFI-initialize)

- [`CFI$compute()`](#method-CFI-compute)

- [`CFI$clone()`](#method-CFI-clone)

Inherited methods

- [`FeatureImportanceMethod$obs_loss()`](https://mlr-org.github.io/xplainfi/reference/FeatureImportanceMethod.html#method-obs_loss)
- [`FeatureImportanceMethod$print()`](https://mlr-org.github.io/xplainfi/reference/FeatureImportanceMethod.html#method-print)
- [`FeatureImportanceMethod$reset()`](https://mlr-org.github.io/xplainfi/reference/FeatureImportanceMethod.html#method-reset)
- [`FeatureImportanceMethod$scores()`](https://mlr-org.github.io/xplainfi/reference/FeatureImportanceMethod.html#method-scores)
- [`PerturbationImportance$importance()`](https://mlr-org.github.io/xplainfi/reference/PerturbationImportance.html#method-importance)

------------------------------------------------------------------------

### `CFI$new()`

Creates a new instance of the CFI class

#### Usage

    CFI$new(
      task,
      learner,
      measure = NULL,
      resampling = NULL,
      features = NULL,
      groups = NULL,
      relation = "difference",
      n_repeats = 30L,
      batch_size = NULL,
      sampler = NULL,
      refit_sampler = FALSE
    )

#### Arguments

- `task, learner, measure, resampling, features, groups, relation, n_repeats, batch_size`:

  Passed to
  [PerturbationImportance](https://mlr-org.github.io/xplainfi/reference/PerturbationImportance.md).

- `sampler`:

  ([ConditionalSampler](https://mlr-org.github.io/xplainfi/reference/ConditionalSampler.md))
  Optional custom sampler. Defaults to instantiating
  `ConditionalARFSampler` internally with default parameters.

- `refit_sampler`:

  (`logical(1)`: `FALSE`) Whether to fit a copy of the sampler on the
  training rows of each resampling iteration (via `$fit()`), so it never
  sees the test rows it samples for. `TRUE` is the procedure of cARFi
  (Blesch et al., 2025), see Details. Not available for
  [KnockoffSampler](https://mlr-org.github.io/xplainfi/reference/KnockoffSampler.md)s.

------------------------------------------------------------------------

### `CFI$compute()`

Compute CFI scores

#### Usage

    CFI$compute(
      n_repeats = NULL,
      batch_size = NULL,
      store_models = TRUE,
      store_backends = TRUE
    )

#### Arguments

- `n_repeats`:

  (`integer(1)`) Number of permutation iterations. If `NULL`, uses
  stored value.

- `batch_size`:

  (`integer(1)` \| `NULL`: `NULL`) Maximum number of rows to predict at
  once. If `NULL`, uses stored value.

- `store_models, store_backends`:

  (`logical(1)`: `TRUE`) Whether to store fitted models / data backends,
  passed to
  [mlr3::resample](https://mlr3.mlr-org.com/reference/resample.html)
  internally for the initial fit of the learner. This may be required
  for certain measures and is recommended to leave enabled unless really
  necessary.

------------------------------------------------------------------------

### `CFI$clone()`

The objects of this class are cloneable with this method.

#### Usage

    CFI$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.

## Examples

``` r
library(mlr3)

task <- sim_dgp_correlated(n = 200)

# Using default ConditionalARFSampler
cfi <- CFI$new(
  task = task,
  learner = lrn("regr.rpart"),
  measure = msr("regr.mse"),
  sampler = ConditionalGaussianSampler$new(task),
  n_repeats = 5
)
#> ℹ No <Resampling> provided, using `resampling = rsmp("holdout", ratio = 2/3)`
#>   (test set size: 67)
cfi$compute()
cfi$importance()
#> Key: <feature>
#>    feature importance
#>     <char>      <num>
#> 1:      x1    1.59673
#> 2:      x2    0.00000
#> 3:      x3    1.38856
#> 4:      x4    0.00000
```
