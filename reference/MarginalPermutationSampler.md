# Marginal Permutation Sampler

Implements marginal permutation-based sampling for Permutation Feature
Importance (PFI). Each specified feature is randomly shuffled (permuted)
independently, breaking the relationship between the feature and the
target as well as between rows.

## Details

The permutation sampler randomly shuffles feature values across
observations:

- Each feature is permuted **independently** within its column

- The association between feature values and target values is broken

- The association between feature values **across rows** is broken

- The marginal distribution of each feature is preserved

**Important distinction from SAGE's "marginal" approach:**

- `MarginalPermutationSampler`: Shuffles features independently,
  breaking row structure

- `MarginalSAGE`: Uses reference data but keeps rows intact (features in
  coalition stay together)

This is the classic approach used in Permutation Feature Importance
(PFI) and assumes features are independent.

## Super classes

[`FeatureSampler`](https://mlr-org.github.io/xplainfi/reference/FeatureSampler.md)
-\>
[`MarginalSampler`](https://mlr-org.github.io/xplainfi/reference/MarginalSampler.md)
-\> `MarginalPermutationSampler`

## Methods

### Public methods

- [`MarginalPermutationSampler$new()`](#method-MarginalPermutationSampler-initialize)

- [`MarginalPermutationSampler$clone()`](#method-MarginalPermutationSampler-clone)

Inherited methods

- [`FeatureSampler$fit()`](https://mlr-org.github.io/xplainfi/reference/FeatureSampler.html#method-fit)
- [`FeatureSampler$print()`](https://mlr-org.github.io/xplainfi/reference/FeatureSampler.html#method-print)
- [`MarginalSampler$sample()`](https://mlr-org.github.io/xplainfi/reference/MarginalSampler.html#method-sample)
- [`MarginalSampler$sample_newdata()`](https://mlr-org.github.io/xplainfi/reference/MarginalSampler.html#method-sample_newdata)

------------------------------------------------------------------------

### `MarginalPermutationSampler$new()`

Creates a new instance of the MarginalPermutationSampler class.

#### Usage

    MarginalPermutationSampler$new(task)

#### Arguments

- `task`:

  ([mlr3::Task](https://mlr3.mlr-org.com/reference/Task.html)) Task to
  sample from.

------------------------------------------------------------------------

### `MarginalPermutationSampler$clone()`

The objects of this class are cloneable with this method.

#### Usage

    MarginalPermutationSampler$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.

## Examples

``` r
library(mlr3)
task = tgen("2dnormals")$generate(n = 10)
task$data()
#>          y         x1           x2
#>     <fctr>      <num>        <num>
#>  1:      A  0.6098224  0.136153101
#>  2:      B -0.4698351 -1.267577141
#>  3:      B -0.2494714 -1.085358831
#>  4:      A  0.9084388 -1.065980431
#>  5:      B -0.9840360  0.226351547
#>  6:      B -1.5438871  0.003884024
#>  7:      B -1.0459202 -3.284062263
#>  8:      A  2.9437333  1.602887220
#>  9:      B -1.1590105 -0.868849208
#> 10:      A  1.6796530  2.463742110
sampler = MarginalPermutationSampler$new(task)

# Sample using row_ids from stored task
sampler$sample("x1")
#>          y         x1           x2
#>     <fctr>      <num>        <num>
#>  1:      A -0.9840360  0.136153101
#>  2:      B -1.5438871 -1.267577141
#>  3:      B  0.9084388 -1.085358831
#>  4:      A -1.1590105 -1.065980431
#>  5:      B  2.9437333  0.226351547
#>  6:      B -0.2494714  0.003884024
#>  7:      B  1.6796530 -3.284062263
#>  8:      A -1.0459202  1.602887220
#>  9:      B -0.4698351 -0.868849208
#> 10:      A  0.6098224  2.463742110

# Or use external data
data = task$data()
sampler$sample_newdata("x1", newdata = data)
#>          y         x1           x2
#>     <fctr>      <num>        <num>
#>  1:      A  1.6796530  0.136153101
#>  2:      B -0.4698351 -1.267577141
#>  3:      B -0.2494714 -1.085358831
#>  4:      A -1.5438871 -1.065980431
#>  5:      B  0.6098224  0.226351547
#>  6:      B -0.9840360  0.003884024
#>  7:      B -1.1590105 -3.284062263
#>  8:      A  0.9084388  1.602887220
#>  9:      B -1.0459202 -0.868849208
#> 10:      A  2.9437333  2.463742110
```
