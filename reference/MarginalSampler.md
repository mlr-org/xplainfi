# Marginal Sampler Base Class

Abstract base class for marginal sampling strategies that do not
condition on other features. Marginal samplers sample from P(X_S), the
marginal distribution of features S, ignoring any dependencies with
other features.

## Details

This class provides a common interface for different marginal sampling
approaches:

- **MarginalPermutationSampler**: Shuffles features independently within
  the dataset

- **MarginalBackgroundSampler**: Samples complete rows from background
  data

For a single feature both sample from its marginal distribution. For
several features sampled together they differ:

- Permutation samples each feature independently, from the product of
  the single-feature marginals, which breaks the dependencies among the
  sampled features as well

- Background sampling draws the features blockwise from one background
  row, from their joint marginal distribution P(X_S), which preserves
  the dependencies among them

**Comparison with ConditionalSampler:**

- `MarginalSampler`: Samples from \\P(X_S)\\ - no conditioning

- `ConditionalSampler`: Samples from \\P(X_S \| X\_{-S})\\- conditions
  on other features

This base class implements the public `$sample()` and
`$sample_newdata()` methods, delegating to private `.sample_marginal()`
which subclasses must implement.

## Super class

[`FeatureSampler`](https://mlr-org.github.io/xplainfi/reference/FeatureSampler.md)
-\> `MarginalSampler`

## Methods

### Public methods

- [`MarginalSampler$sample()`](#method-MarginalSampler-sample)

- [`MarginalSampler$sample_newdata()`](#method-MarginalSampler-sample_newdata)

- [`MarginalSampler$clone()`](#method-MarginalSampler-clone)

Inherited methods

- [`FeatureSampler$fit()`](https://mlr-org.github.io/xplainfi/reference/FeatureSampler.html#method-fit)
- [`FeatureSampler$initialize()`](https://mlr-org.github.io/xplainfi/reference/FeatureSampler.html#method-initialize)
- [`FeatureSampler$print()`](https://mlr-org.github.io/xplainfi/reference/FeatureSampler.html#method-print)

------------------------------------------------------------------------

### `MarginalSampler$sample()`

Sample features from their marginal distribution.

#### Usage

    MarginalSampler$sample(feature, row_ids = NULL, samples_per_row = 1L)

#### Arguments

- `feature`:

  ([`character()`](https://rdrr.io/r/base/character.html)) Feature
  name(s) to sample.

- `row_ids`:

  ([`integer()`](https://rdrr.io/r/base/integer.html) \| `NULL`) Row IDs
  from task to use.

- `samples_per_row`:

  (`integer(1)`: `1L`) Number of independent samples per input row. See
  [FeatureSampler](https://mlr-org.github.io/xplainfi/reference/FeatureSampler.md)`$sample()`
  for output shape and ordering.

#### Returns

Modified copy with sampled feature(s).

------------------------------------------------------------------------

### `MarginalSampler$sample_newdata()`

Sample from external data.

#### Usage

    MarginalSampler$sample_newdata(feature, newdata, samples_per_row = 1L)

#### Arguments

- `feature`:

  ([`character()`](https://rdrr.io/r/base/character.html)) Feature(s) to
  sample.

- `newdata`:

  ([`data.table`](https://rdrr.io/pkg/data.table/man/data.table.html))
  External data to use.

- `samples_per_row`:

  (`integer(1)`: `1L`) Number of independent samples per input row. See
  [FeatureSampler](https://mlr-org.github.io/xplainfi/reference/FeatureSampler.md)`$sample()`
  for output shape and ordering.

#### Returns

Modified copy with sampled feature(s).

------------------------------------------------------------------------

### `MarginalSampler$clone()`

The objects of this class are cloneable with this method.

#### Usage

    MarginalSampler$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
