#' @title Marginal SAGE
#'
#' @description [SAGE] with marginal sampling (features are marginalized independently).
#' This is the standard SAGE implementation.
#'
#' @details
#' **Background data**: Features outside a coalition are marginalized by averaging the model's predictions over
#' `n_samples` background rows, which replace those features blockwise.
#' The background rows are taken from the training rows of each resampling iteration, so a test observation is
#' never part of its own background (or from `background_row_ids` if given).
#' They are drawn once per resampling iteration and kept, so recomputing targets the same value function.
#'
#' - `background = "observation"` (default) draws a separate set of `n_samples` rows for every test observation,
#'   used for all coalitions of that observation.
#'   The variability from the choice of background rows is then independent across observations, averages out
#'   over the test set, and is part of the between-observation variance of `ci_method = "loss_shap"`.
#'   The kernel estimator pairs coalition draws with single observations and draws a new set for every draw.
#' - `background = "fixed"` uses the same `n_samples` rows for all test observations.
#'   This is what the Python `sage` package and `shap` do with the background data they are given,
#'   so use it together with `background_row_ids` to compare results with them on the same background rows.
#'   The SAGE values are then those of the value function defined by this particular background set.
#'   They vary with the set at a rate of `1 / sqrt(n_samples)`, which no standard error of a single run reflects,
#'   neither `$convergence()` nor `$importance(ci_method = "loss_shap")`.
#'   For features with small importance this can change the sign of the value,
#'   and `ci_method = "loss_shap"` then tests the value for that set, not for the population.
#'
#' Both modes need the same number of model evaluations.
#' In both cases the value function is the loss of a prediction averaged over `n_samples` rows, which differs from
#' the loss under marginalization over the population by a bias of order `1 / n_samples`.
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
    #' @param background (`character(1)`: `"observation"`) How the background data for marginalization is drawn,
    #'   see Details.
    #'   `"observation"` draws a separate set of `n_samples` background rows for every test observation.
    #'   `"fixed"` uses one set of `n_samples` background rows for all test observations of a resampling iteration,
    #'   as the Python `sage` package does.
    #' @param background_row_ids (`integer()` | `NULL`) Row ids of `task` to take the background data from.
    #'   If `NULL` (default), the training rows of each resampling iteration are used.
    #'   With `background = "observation"` they are the pool the sets are drawn from.
    #'   With `background = "fixed"` the given rows are the background set as is, and `n_samples` is set to their number.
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
      check_interval = 1L,
      background = c("observation", "fixed"),
      background_row_ids = NULL
    ) {
      background = match.arg(background)
      if (!is.null(background_row_ids)) {
        background_row_ids = checkmate::assert_integerish(
          background_row_ids,
          any.missing = FALSE,
          min.len = 1L,
          unique = TRUE,
          coerce = TRUE
        )
        checkmate::assert_subset(background_row_ids, task$row_ids)
        if (background == "fixed") {
          n_samples = length(background_row_ids)
        }
      }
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
      self$param_set = c(
        self$param_set,
        paradox::ps(background = paradox::p_fct(c("observation", "fixed"), default = "observation"))
      )
      self$param_set$values$background = background
      private$.background_row_ids = background_row_ids

      self$label = "Marginal SAGE"
    }
  ),

  private = list(
    # Rows the background is taken from: the fixed set itself, or the pool of per-observation sets.
    background_data = NULL,
    # n_samples x n_test positions in `background_data` with `background = "observation"`, else NULL.
    .background_idx = NULL,
    .background_row_ids = NULL,

    # Drawn once per resampling iteration and kept for the lifetime of the object, so that
    # recomputing targets the same value function.
    .background_cache = list(),

    .prepare_iteration = function(iter) {
      if (is.null(iter)) {
        return(invisible(NULL))
      }
      key = as.character(iter)
      if (is.null(private$.background_cache[[key]])) {
        pool_ids = private$.background_row_ids %??% self$resampling$train_set(iter)
        pool = self$task$data(rows = pool_ids, cols = self$task$feature_names)
        n_background = min(self$param_set$values$n_samples, nrow(pool))

        private$.background_cache[[key]] = if (self$param_set$values$background == "observation") {
          n_test = length(self$resampling$test_set(iter))
          list(data = pool, idx = private$.draw_background_sets(n_test, n_background, nrow(pool)))
        } else if (!is.null(private$.background_row_ids) || n_background == nrow(pool)) {
          list(data = pool, idx = NULL)
        } else {
          list(data = pool[sample.int(nrow(pool), n_background)], idx = NULL)
        }
      }
      private$background_data = private$.background_cache[[key]]$data
      private$.background_idx = private$.background_cache[[key]]$idx
      invisible(NULL)
    },

    # One column of `n_background` distinct positions in the pool per observation.
    .draw_background_sets = function(n_sets, n_background, n_pool = nrow(private$background_data)) {
      vapply(seq_len(n_sets), function(i) sample.int(n_pool, n_background), integer(n_background))
    },

    # Background rows for `n_obs` observations, observation-major: the fixed set repeated, or each
    # observation's own set (`idx`, drawn per iteration for the test set).
    .background_expanded = function(n_obs, idx = private$.background_idx) {
      if (is.null(private$background_data)) {
        cli::cli_abort("Internal error: no background data, {.fn .prepare_iteration} has not run.", .internal = TRUE)
      }
      if (is.null(idx)) {
        n_background = nrow(private$background_data)
        return(private$background_data[rep(seq_len(n_background), times = n_obs)])
      }
      if (ncol(idx) != n_obs) {
        cli::cli_abort(
          "Internal error: {ncol(idx)} background sets for {n_obs} observations.",
          .internal = TRUE
        )
      }
      private$background_data[as.vector(idx)]
    },

    # Marginal-specific data expansion: Cartesian product with background data
    .expand_coalitions_data = function(test_dt, all_coalitions) {
      n_test = nrow(test_dt)
      background_expanded = private$.background_expanded(n_test)
      n_background = nrow(background_expanded) / n_test
      all_expanded_data = vector("list", length(all_coalitions))

      for (i in seq_along(all_coalitions)) {
        coalition = all_coalitions[[i]]

        # Each test instance * its background instances
        test_expanded = test_dt[rep(seq_len(n_test), each = n_background)]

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
      n_draws = nrow(zs)
      # The draws are not tied to test positions, so each draw gets a fresh set from the pool.
      idx = if (!is.null(private$.background_idx)) {
        private$.draw_background_sets(n_draws, nrow(private$.background_idx))
      }
      background_expanded = private$.background_expanded(n_draws, idx)
      n_background = nrow(background_expanded) / n_draws
      expanded = rows_dt[rep(seq_len(n_draws), each = n_background)]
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
