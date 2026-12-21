#' @title Marginal SAGE
#'
#' @description [SAGE] with marginal sampling (features are marginalized independently).
#' This is the standard SAGE implementation.
#'
#' @seealso [ConditionalSAGE]
#'
#' @examplesIf requireNamespace("ranger", quietly = TRUE) && requireNamespace("mlr3learners", quietly = TRUE)
#' library(mlr3)
#' task = tgen("friedman1")$generate(n = 100)
#' sage = MarginalSAGE$new(
#'   task = task,
#'   learner = lrn("regr.ranger", num.trees = 20),
#'   measure = msr("regr.mse"),
#'   n_permutations = 2L,
#'   n_samples = 10
#' )
#' sage$compute()
#' @export
MarginalSAGE = R6Class(
  "MarginalSAGE",
  inherit = SAGE,
  public = list(
    #' @description
    #' Creates a new instance of the MarginalSAGE class.
    #' @param task,learner,measure,resampling,features,estimator,n_permutations,n_coalitions,max_features Passed to [SAGE].
    #' @param batch_size,n_samples,early_stopping,se_threshold,min_permutations,check_interval Passed to [SAGE].
    initialize = function(
      task,
      learner,
      measure = NULL,
      resampling = NULL,
      features = NULL,
      estimator = c("permutation", "kernel", "exact"),
      n_permutations = NULL,
      n_coalitions = NULL,
      max_features = 12L,
      batch_size = 5000L,
      n_samples = 100L,
      early_stopping = NULL,
      se_threshold = 0.025,
      min_permutations = 10L,
      check_interval = 1L
    ) {
      # No need to initialize sampler as marginal sampling is done differently here
      super$initialize(
        task = task,
        learner = learner,
        measure = measure,
        resampling = resampling,
        features = features,
        estimator = estimator,
        n_permutations = n_permutations,
        n_coalitions = n_coalitions,
        max_features = max_features,
        batch_size = batch_size,
        n_samples = n_samples,
        early_stopping = early_stopping,
        se_threshold = se_threshold,
        min_permutations = min_permutations,
        check_interval = check_interval
      )
      # Use training data as background for later marginalization
      private$background_data = self$task$data(cols = self$task$feature_names)

      # Subsample background data if it's too large for efficiency
      if (nrow(private$background_data) > n_samples) {
        sample_idx = sample(nrow(private$background_data), size = n_samples)
        private$background_data = private$background_data[sample_idx, ]
      }

      self$label = "Marginal SAGE"
    }
  ),

  private = list(
    background_data = NULL,

    # Marginal-specific data expansion: Cartesian product with background data
    .expand_coalitions_data = function(test_dt, all_coalitions) {
      n_test = nrow(test_dt)
      n_background = nrow(private$background_data)
      all_expanded_data = vector("list", length(all_coalitions))

      for (i in seq_along(all_coalitions)) {
        coalition = all_coalitions[[i]]

        # Cartesian product: each test instance * all background instances
        test_expanded = test_dt[rep(seq_len(n_test), each = n_background)]
        background_expanded = private$background_data[rep(seq_len(n_background), times = n_test)]

        # Add tracking columns BEFORE marginalization
        test_expanded[, .coalition_id := i]
        test_expanded[, .test_instance_id := rep(seq_len(n_test), each = n_background)]

        # Replace marginalized features with background values
        # Maintains correlation structure in out-of-coalition features (block-wise sampling)
        marginalize_features = setdiff(self$features, coalition)
        if (length(marginalize_features) > 0) {
          test_expanded[,
            (marginalize_features) := background_expanded[, .SD, .SDcols = marginalize_features]
          ]
        }

        all_expanded_data[[i]] = test_expanded
      }

      rbindlist(all_expanded_data)
    },

    # One observation per coalition: replicate each row over the background data and
    # replace its out-of-coalition features column-wise, so a chunk of draws is expanded
    # with one masked assignment per feature rather than one per draw.
    .expand_pairs_data = function(rows_dt, zs) {
      n_background = nrow(private$background_data)
      n_draws = nrow(zs)
      expanded = rows_dt[rep(seq_len(n_draws), each = n_background)]
      background_expanded = private$background_data[rep(seq_len(n_background), times = n_draws)]
      expanded[, .coalition_id := rep(seq_len(n_draws), each = n_background)]
      expanded[, .test_instance_id := 1L]
      for (j in seq_along(self$features)) {
        feature = self$features[j]
        out = rep(zs[, j] == 0L, each = n_background)
        if (any(out)) {
          expanded[out, (feature) := background_expanded[out][[feature]]]
        }
      }
      expanded
    }
  )
)
