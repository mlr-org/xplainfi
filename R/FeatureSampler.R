#' @title Feature Sampler Class
#'
#' @description Base class for implementing different sampling strategies
#' for feature importance methods like PFI and CFI
#'
#' @export
FeatureSampler = R6Class(
  "FeatureSampler",
  public = list(
    #' @field task ([mlr3::Task]) Original task.
    task = NULL,
    #' @field label (`character(1)`) Name of the sampler.
    label = NULL,
    #' @field feature_types (`character()`) Feature types supported by the sampler.
    #'   Will be checked against the provided [mlr3::Task] to ensure compatibility.
    feature_types = c(
      "numeric",
      "factor",
      "ordered",
      "integer",
      "logical",
      "Date",
      "POSIXct",
      "character"
    ),
    #' @field param_set ([paradox::ParamSet]) Parameter set for the sampler.
    param_set = NULL,

    #' @description
    #' Creates a new instance of the FeatureSampler class
    #' @param task ([mlr3::Task]) Task to sample from
    initialize = function(task) {
      self$task = mlr3::assert_task(task, feature_types = self$feature_types)
      # Initialize empty param_set - subclasses should define their own
      self$param_set = paradox::ps()
    },

    #' @description
    #' Sample values for feature(s) from stored task
    #' @param feature (`character`) Feature name(s) to sample (can be single or multiple). Must match those in the stored [Task][mlr3::Task].
    #' @param row_ids (`integer()`: `NULL`) Row IDs of the stored [Task][mlr3::Task] to use as basis for sampling.
    #' @param samples_per_row (`integer(1)`: `1L`) Number of independent samples to draw per input row.
    #'   When `> 1`, the returned data.table has `samples_per_row * length(row_ids)` rows in **draw-major**
    #'   order: rows `1..n` are draw 1 across all input rows in order, rows `n+1..2n` are draw 2, and so on.
    #' @return Modified copy of the input features with the feature(s) sampled. A
    #'   [data.table][data.table::data.table] with `samples_per_row * length(row_ids)` rows in draw-major order.
    sample = function(feature, row_ids = NULL, samples_per_row = 1L) {
      cli::cli_abort(c(
        "Abstract method",
        i = "Use a concrete implementation."
      ))
    },
    #' @description
    #' Sample values for feature(s) using external data
    #' @param feature (`character`) Feature name(s) to sample (can be single or multiple)
    #' @param newdata ([`data.table`][data.table::data.table]) External data to use for sampling.
    #' @param samples_per_row (`integer(1)`: `1L`) See `$sample()`. Output is `samples_per_row * nrow(newdata)`
    #'   rows in draw-major order.
    sample_newdata = function(feature, newdata, samples_per_row = 1L) {
      cli::cli_abort(c(
        "Abstract method",
        i = "Use a concrete implementation."
      ))
    },

    #' @description
    #' Fit the sampler to a subset of the stored task's rows, replacing the fit on all rows made at
    #' construction.
    #' Sampling still looks up `row_ids` in the whole task, so rows outside the fit (e.g. test rows) can be
    #' sampled for without being part of the fit.
    #' [CFI], [RFI], and [ConditionalSAGE] use this with `refit_sampler = TRUE` to fit a copy of the sampler on the
    #' training rows of each resampling iteration.
    #' Samplers without a fitted model (the marginal samplers) only record the rows.
    #' @param row_ids (`integer()` | `NULL`) Row IDs of the stored task to fit on, or `NULL` for all rows.
    #' @return The sampler, invisibly.
    fit = function(row_ids = NULL) {
      if (!is.null(row_ids)) {
        row_ids = checkmate::assert_integerish(row_ids, min.len = 1L, any.missing = FALSE, unique = TRUE)
        if (!checkmate::test_subset(row_ids, self$task$row_ids)) {
          cli::cli_abort("{.arg row_ids} must be row IDs of the stored {.cls Task}.")
        }
      }
      private$.fit_rows = row_ids
      private$.fit()
      invisible(self)
    },

    #' @description
    #' Print sampler
    #'
    #' @param ... Ignored.
    print = function(...) {
      cli::cli_h1(self$label)
      cli::cli_ul()
      cli::cli_li(
        "Task: {.val {self$task$id}} ({.strong {self$task$nrow}x{self$task$n_features}})"
      )
      cli::cli_li("Supported feature type{?s}: {.val {self$feature_types}}")
      if (!is.null(private$.fit_rows)) {
        cli::cli_li("Fitted on {.strong {length(private$.fit_rows)}} of {.strong {self$task$nrow}} rows")
      }
      cli::cli_end()
    }
  ),
  active = list(
    #' @field fit_row_ids (`integer()`) Row IDs of the stored task the sampler is fitted on, see `$fit()`.
    fit_row_ids = function(rhs) {
      if (!missing(rhs)) {
        cli::cli_abort("{.field fit_row_ids} is read-only, use {.code $fit()}.")
      }
      private$.fit_rows %??% self$task$row_ids
    }
  ),
  private = list(
    .fit_rows = NULL,

    # Refit on `private$.fit_rows`. Samplers that read the data at sampling time only need
    # `.training_data()`, samplers that fit a model at construction override this.
    .fit = function() {
      invisible(NULL)
    },

    # Feature data the sampler is fitted on: the rows set by `$fit()`, all task rows by default.
    .training_data = function(cols = self$task$feature_names) {
      self$task$data(rows = private$.fit_rows, cols = cols)
    },

    .get_task_data_by_row_id = function(row_ids) {
      if (!checkmate::test_subset(row_ids, self$task$row_ids)) {
        cli::cli_abort(c(
          x = "Requested {.val {length(setdiff(row_ids, self$task$row_ids))}} row_id{?s} not in stored {.cls Task}.",
          "!" = "For {.code $sample}, the row_ids must match those of the stored {.cls Task}."
        ))
      }
      self$task$data(rows = row_ids)
    },

    # Ensure feature types match task specification, fixing what can be fixed
    # and asserting correctness. Only modifies data when necessary.
    # mlr3 feature types correspond to R's class(), not typeof()
    .ensure_feature_types = function(data) {
      # Plain vector lookup: data.table subsetting per feature dominated the cost of masked sampling,
      # which calls this once per distinct coalition.
      feature_types = self$task$feature_types
      expected_types = stats::setNames(feature_types$type, feature_types$id)

      for (feat in self$task$feature_names) {
        expected_type = expected_types[[feat]]
        actual_class = class(data[[feat]])[1]

        if (expected_type == actual_class) {
          next
        }

        # Attempt to fix known fixable cases
        if (expected_type == "integer" && actual_class == "numeric") {
          set(data, j = feat, value = as.integer(round(data[[feat]])))
          next
        }

        # Type mismatch that cannot be automatically fixed
        cli::cli_abort(c(
          x = "Feature {.val {feat}} has class {.val {actual_class}} but expected {.val {expected_type}}.",
          i = "This indicates a bug in the sampler implementation."
        ))
      }

      data
    }
  )
)
