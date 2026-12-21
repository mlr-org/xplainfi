# Marginal Background Sampler

Samples complete observations from background data to replace feature
values. This approach samples from the marginal distribution while
preserving within-row feature dependencies.

## Details

For each observation, it samples a complete row from the background data
and takes the requested feature values from that row. All requested
features of an observation therefore come from the same background row,
which

- samples from the joint marginal distribution \\P(X_S)\\ of the feature
  set S,

- preserves the dependencies **among** the sampled features, and

- breaks their dependencies with the remaining features of the
  observation.

**Comparison with other samplers:**

- [MarginalPermutationSampler](https://mlr-org.github.io/xplainfi/reference/MarginalPermutationSampler.md):
  Permutes each feature independently, so jointly sampled features come
  from different rows and lose their dependencies. It samples from the
  product of the single-feature marginals.

- `MarginalBackgroundSampler`: Samples features blockwise from one
  background row, preserving their dependencies.

- [ConditionalSampler](https://mlr-org.github.io/xplainfi/reference/ConditionalSampler.md):
  Samples from \\P(X_S \| X\_{-S})\\, conditioning on other features.

For a single feature the two marginal samplers target the same
distribution. They differ in the mechanism (permutation within the data
without replacement, or draws with replacement from a fixed background
set) and for two or more dependent features.

**Terminology:** "Background data" is the term of the Shapley literature
and software (e.g. `shap`, `shapr`) for the data used to marginalize
features. The SAGE literature calls this approach "marginal imputation"
(Covert et al. 2020). Up to version 1.2.0 this class was called
`MarginalReferenceSampler`.

**Use in SAGE:**

[MarginalSAGE](https://mlr-org.github.io/xplainfi/reference/MarginalSAGE.md)
marginalizes in the same way: for a test observation x and features to
marginalize S, a background row is combined with x's coalition features
into a "hybrid" observation.

## References

Covert I, Lundberg S, Lee S (2020). “Understanding Global Feature
Contributions With Additive Importance Measures.” In *Advances in Neural
Information Processing Systems*, volume 33, 17212–17223.
<https://proceedings.neurips.cc/paper/2020/hash/c7bf0b7c1a86d5eb3be2c722cf2cf746-Abstract.html>.

## Super classes

[`FeatureSampler`](https://mlr-org.github.io/xplainfi/reference/FeatureSampler.md)
-\>
[`MarginalSampler`](https://mlr-org.github.io/xplainfi/reference/MarginalSampler.md)
-\> `MarginalBackgroundSampler`

## Public fields

- `background_data`:

  ([`data.table`](https://rdrr.io/pkg/data.table/man/data.table.html))
  Background data to sample from for marginalization.

## Methods

### Public methods

- [`MarginalBackgroundSampler$new()`](#method-MarginalBackgroundSampler-initialize)

- [`MarginalBackgroundSampler$clone()`](#method-MarginalBackgroundSampler-clone)

Inherited methods

- [`FeatureSampler$fit()`](https://mlr-org.github.io/xplainfi/reference/FeatureSampler.html#method-fit)
- [`FeatureSampler$print()`](https://mlr-org.github.io/xplainfi/reference/FeatureSampler.html#method-print)
- [`MarginalSampler$sample()`](https://mlr-org.github.io/xplainfi/reference/MarginalSampler.html#method-sample)
- [`MarginalSampler$sample_newdata()`](https://mlr-org.github.io/xplainfi/reference/MarginalSampler.html#method-sample_newdata)

------------------------------------------------------------------------

### `MarginalBackgroundSampler$new()`

Creates a new instance of the MarginalBackgroundSampler class.

#### Usage

    MarginalBackgroundSampler$new(task, n_samples = NULL)

#### Arguments

- `task`:

  ([mlr3::Task](https://mlr3.mlr-org.com/reference/Task.html)) Task to
  sample from.

- `n_samples`:

  (`integer(1)` \| `NULL`) Number of background samples to use. If
  `NULL`, uses all task data as background.

------------------------------------------------------------------------

### `MarginalBackgroundSampler$clone()`

The objects of this class are cloneable with this method.

#### Usage

    MarginalBackgroundSampler$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.

## Examples

``` r
library(mlr3)
task = tgen("friedman1")$generate(n = 100)

# Default: uses all task data as background
sampler = MarginalBackgroundSampler$new(task)
sampled = sampler$sample("important1", row_ids = 1:10)

# Subsample background data to 50 rows
sampler_subsampled = MarginalBackgroundSampler$new(task, n_samples = 50L)
sampled2 = sampler_subsampled$sample("important1", row_ids = 1:10)
```
