# Marginal Reference Sampler (deprecated)

Deprecated name of
[MarginalBackgroundSampler](https://mlr-org.github.io/xplainfi/reference/MarginalBackgroundSampler.md),
kept for backward compatibility. It warns on construction and will be
removed in a future release.

## Super classes

[`FeatureSampler`](https://mlr-org.github.io/xplainfi/reference/FeatureSampler.md)
-\>
[`MarginalSampler`](https://mlr-org.github.io/xplainfi/reference/MarginalSampler.md)
-\>
[`MarginalBackgroundSampler`](https://mlr-org.github.io/xplainfi/reference/MarginalBackgroundSampler.md)
-\> `MarginalReferenceSampler`

## Active bindings

- `reference_data`:

  ([`data.table`](https://rdrr.io/pkg/data.table/man/data.table.html))
  Deprecated alias of `$background_data`.

## Methods

### Public methods

- [`MarginalReferenceSampler$new()`](#method-MarginalReferenceSampler-initialize)

- [`MarginalReferenceSampler$clone()`](#method-MarginalReferenceSampler-clone)

Inherited methods

- [`FeatureSampler$fit()`](https://mlr-org.github.io/xplainfi/reference/FeatureSampler.html#method-fit)
- [`FeatureSampler$print()`](https://mlr-org.github.io/xplainfi/reference/FeatureSampler.html#method-print)
- [`MarginalSampler$sample()`](https://mlr-org.github.io/xplainfi/reference/MarginalSampler.html#method-sample)
- [`MarginalSampler$sample_newdata()`](https://mlr-org.github.io/xplainfi/reference/MarginalSampler.html#method-sample_newdata)

------------------------------------------------------------------------

### `MarginalReferenceSampler$new()`

Creates a
[MarginalBackgroundSampler](https://mlr-org.github.io/xplainfi/reference/MarginalBackgroundSampler.md)
under its deprecated name.

#### Usage

    MarginalReferenceSampler$new(...)

#### Arguments

- `...`:

  Passed to `MarginalBackgroundSampler$new()`.

------------------------------------------------------------------------

### `MarginalReferenceSampler$clone()`

The objects of this class are cloneable with this method.

#### Usage

    MarginalReferenceSampler$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
