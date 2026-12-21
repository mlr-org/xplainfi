#' @title Marginal Background Sampler
#'
#' @description Samples complete observations from background data to replace feature values.
#' This approach samples from the marginal distribution while preserving within-row
#' feature dependencies.
#'
#' @details
#' For each observation, it samples a complete row from the background data and takes the requested feature values
#' from that row.
#' All requested features of an observation therefore come from the same background row, which
#'
#' - samples from the joint marginal distribution \eqn{P(X_S)} of the feature set S,
#' - preserves the dependencies **among** the sampled features, and
#' - breaks their dependencies with the remaining features of the observation.
#'
#' **Comparison with other samplers:**
#'
#' - [MarginalPermutationSampler]: Permutes each feature independently, so jointly sampled features come from
#'   different rows and lose their dependencies. It samples from the product of the single-feature marginals.
#' - `MarginalBackgroundSampler`: Samples features blockwise from one background row, preserving their dependencies.
#' - [ConditionalSampler]: Samples from \eqn{P(X_S | X_{-S})}, conditioning on other features.
#'
#' For a single feature the two marginal samplers target the same distribution.
#' They differ in the mechanism (permutation within the data without replacement, or draws with replacement from a
#' fixed background set) and for two or more dependent features.
#'
#' **Terminology:** "Background data" is the term of the Shapley literature and software (e.g. `shap`, `shapr`) for
#' the data used to marginalize features.
#' The SAGE literature calls this approach "marginal imputation" (Covert et al. 2020).
#' Up to version 1.2.0 this class was called `MarginalReferenceSampler`.
#'
#' **Use in SAGE:**
#'
#' [MarginalSAGE] marginalizes in the same way: for a test observation x and features to marginalize S, a
#' background row is combined with x's coalition features into a "hybrid" observation.
#'
#' @examples
#' library(mlr3)
#' task = tgen("friedman1")$generate(n = 100)
#'
#' # Default: uses all task data as background
#' sampler = MarginalBackgroundSampler$new(task)
#' sampled = sampler$sample("important1", row_ids = 1:10)
#'
#' # Subsample background data to 50 rows
#' sampler_subsampled = MarginalBackgroundSampler$new(task, n_samples = 50L)
#' sampled2 = sampler_subsampled$sample("important1", row_ids = 1:10)
#'
#' @references `r print_bib("lundberg_2020")`

#'
#' @export
MarginalBackgroundSampler = R6Class(
  "MarginalBackgroundSampler",
  inherit = MarginalSampler,
  public = list(
    #' @field background_data ([`data.table`][data.table::data.table])
    #'   Background data to sample from for marginalization.
    background_data = NULL,

    #' @description
    #' Creates a new instance of the MarginalBackgroundSampler class.
    #' @param task ([mlr3::Task]) Task to sample from.
    #' @param n_samples (`integer(1)` | `NULL`) Number of background samples to use.
    #'   If `NULL`, uses all task data as background.
    initialize = function(task, n_samples = NULL) {
      super$initialize(task)

      if (is.null(n_samples)) {
        # Use all task data as background
        self$background_data = task$data(cols = task$feature_names)
      } else {
        # Subsample n_samples rows from task
        n_background = min(n_samples, task$nrow)
        background_indices = sample(task$nrow, n_background)
        self$background_data = task$data(rows = background_indices, cols = task$feature_names)
      }

      self$label = "Marginal background sampler"
    }
  ),

  private = list(
    # Implement marginal sampling via background row sampling
    .sample_marginal = function(data, feature, samples_per_row = 1L) {
      n = nrow(data)
      total = n * samples_per_row

      sampled_indices = sample.int(
        nrow(self$background_data),
        total,
        replace = TRUE
      )

      out = data[rep.int(seq_len(.N), times = samples_per_row)]
      out[, (feature) := self$background_data[sampled_indices, .SD, .SDcols = feature]]

      out[, .SD, .SDcols = c(self$task$target_names, self$task$feature_names)]
    }
  )
)

#' @title Marginal Reference Sampler (deprecated)
#'
#' @description
#' Deprecated name of [MarginalBackgroundSampler], kept for backward compatibility.
#' It warns on construction and will be removed in a future release.
#'
#' @keywords internal
#' @export
MarginalReferenceSampler = R6Class(
  "MarginalReferenceSampler",
  inherit = MarginalBackgroundSampler,
  public = list(
    #' @description
    #' Creates a [MarginalBackgroundSampler] under its deprecated name.
    #' @param ... Passed to `MarginalBackgroundSampler$new()`.
    initialize = function(...) {
      cli::cli_warn(c(
        "{.cls MarginalReferenceSampler} is deprecated.",
        "i" = "Use {.cls MarginalBackgroundSampler} instead."
      ))
      super$initialize(...)
    }
  ),
  active = list(
    #' @field reference_data ([`data.table`][data.table::data.table]) Deprecated alias of `$background_data`.
    reference_data = function(rhs) {
      mlr3misc::assert_ro_binding(rhs)
      cli::cli_warn(c(
        "The {.field reference_data} field is deprecated.",
        "i" = "Use {.field background_data} instead."
      ))
      self$background_data
    }
  )
)
