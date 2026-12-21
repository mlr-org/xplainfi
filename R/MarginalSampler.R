#' @title Marginal Sampler Base Class
#'
#' @description Abstract base class for marginal sampling strategies that do not
#' condition on other features. Marginal samplers sample from P(X_S), the marginal
#' distribution of features S, ignoring any dependencies with other features.
#'
#' @details
#' This class provides a common interface for different marginal sampling approaches:
#'
#' - **MarginalPermutationSampler**: Shuffles features independently within the dataset
#' - **MarginalBackgroundSampler**: Samples complete rows from background data
#'
#' For a single feature both sample from its marginal distribution.
#' For several features sampled together they differ:
#'
#' - Permutation samples each feature independently, from the product of the single-feature marginals, which
#'   breaks the dependencies among the sampled features as well
#' - Background sampling draws the features blockwise from one background row, from their joint marginal
#'   distribution P(X_S), which preserves the dependencies among them
#'
#' **Comparison with ConditionalSampler:**
#'
#' - `MarginalSampler`: Samples from \eqn{P(X_S)} - no conditioning
#' - `ConditionalSampler`: Samples from \eqn{P(X_S | X_{-S})}- conditions on other features
#'
#' This base class implements the public `$sample()` and `$sample_newdata()` methods,
#' delegating to private `.sample_marginal()` which subclasses must implement.
#'
#' @export
MarginalSampler = R6Class(
  "MarginalSampler",
  inherit = FeatureSampler,
  public = list(
    #' @description
    #' Sample features from their marginal distribution.
    #' @param feature (`character()`) Feature name(s) to sample.
    #' @param row_ids (`integer()` | `NULL`) Row IDs from task to use.
    #' @param samples_per_row (`integer(1)`: `1L`) Number of independent samples per input row.
    #'   See [FeatureSampler]`$sample()` for output shape and ordering.
    #' @return Modified copy with sampled feature(s).
    sample = function(feature, row_ids = NULL, samples_per_row = 1L) {
      checkmate::assert_count(samples_per_row, positive = TRUE)
      data_copy = private$.get_task_data_by_row_id(row_ids)
      private$.sample_marginal(data_copy, feature, samples_per_row = samples_per_row)
    },

    #' @description
    #' Sample from external data.
    #' @param feature (`character()`) Feature(s) to sample.
    #' @param newdata ([`data.table`][data.table::data.table]) External data to use.
    #' @param samples_per_row (`integer(1)`: `1L`) Number of independent samples per input row.
    #'   See [FeatureSampler]`$sample()` for output shape and ordering.
    #' @return Modified copy with sampled feature(s).
    sample_newdata = function(feature, newdata, samples_per_row = 1L) {
      checkmate::assert_count(samples_per_row, positive = TRUE)
      if (inherits(newdata, "data.table")) {
        data_copy = data.table::copy(newdata)
      } else {
        data_copy = as.data.table(newdata)
      }
      private$.sample_marginal(data_copy, feature, samples_per_row = samples_per_row)
    }
  ),

  private = list(
    # Abstract method for marginal sampling. Subclasses must implement it.
    # Implementations may mutate `data` by reference; callers MUST pass a
    # disposable table (this class's sample()/sample_newdata() guarantee it).
    .sample_marginal = function(data, feature, samples_per_row = 1L) {
      cli::cli_abort(c(
        "Abstract method",
        "i" = "Subclasses must implement the {.fn .sample_marginal} method"
      ))
    }
  )
)
