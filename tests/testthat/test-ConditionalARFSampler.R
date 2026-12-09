# Tests for ConditionalARFSampler

test_that("ConditionalARFSampler initialization works", {
  skip_if_not_installed("arf")

  task = tgen("circle", d = 5)$generate(n = 100)
  sampler = ConditionalARFSampler$new(task)

  expect_s3_class(sampler, "ConditionalARFSampler")
  expect_s3_class(sampler, "ConditionalSampler")
  expect_equal(sampler$label, "Adversarial Random Forest sampler")
  expect_s3_class(sampler$param_set, "ParamSet")

  # Check expected parameters
  expected_params = c(
    "conditioning_set",
    "finite_bounds",
    "round",
    "stepsize",
    "verbose",
    "parallel"
  )
  expect_true(all(expected_params %in% sampler$param_set$ids()))

  # Check that ARF model was fitted
  expect_s3_class(sampler$arf_model, "ranger")
  expect_type(sampler$psi, "list")
})

test_that("ConditionalARFSampler sampling works", {
  skip_if_not_installed("arf")

  task = tgen("circle", d = 5)$generate(n = 100)
  sampler = ConditionalARFSampler$new(task)

  # Marginal sampling
  expect_marginal_sampling(sampler, feature = "x1", row_ids = 1:20)

  # Conditional sampling
  expect_conditional_sampling(
    sampler,
    feature = "x1",
    conditioning_set = c("x2", "x3"),
    row_ids = 1:20
  )

  # Multiple features
  expect_conditional_sampling(
    sampler,
    feature = c("x1", "x2"),
    conditioning_set = "x3",
    row_ids = 1:20
  )
})

test_that("ConditionalARFSampler handles empty conditioning set", {
  skip_if_not_installed("arf")

  task = tgen("circle", d = 5)$generate(n = 100)
  sampler = ConditionalARFSampler$new(task, conditioning_set = character(0))
  data = task$data()

  sampled = sampler$sample("x1")

  expect_sampler_output_structure(sampled, task, nrows = 100)

  # Sampled feature should differ from original
  expect_sampled_features_changed(sampled, data, "x1")

  # Non-sampled features should remain unchanged
  expect_non_sampled_unchanged(sampled, data, c("x2", "x3", "x4", "x5"))

  # Verify empty conditioning is stored
  expect_equal(sampler$param_set$values$conditioning_set, character(0))
})

test_that("ConditionalARFSampler works with different task types", {
  skip_if_not_installed("arf")

  # Regression task
  task_regr = tgen("circle", d = 4)$generate(n = 100)
  sampler_regr = ConditionalARFSampler$new(task_regr)
  expect_conditional_sampling(sampler_regr, "x1", "x2", row_ids = 1:20)

  # Binary classification task
  task_classif = tsk("sonar")
  sampler_classif = ConditionalARFSampler$new(task_classif)
  expect_conditional_sampling(sampler_classif, "V1", "V2", row_ids = 1:20)

  # Multiclass classification task
  task_multi = tsk("iris")
  sampler_multi = ConditionalARFSampler$new(task_multi)
  expect_conditional_sampling(sampler_multi, "Sepal.Length", "Sepal.Width", row_ids = 1:20)
})

test_that("ConditionalARFSampler param_set structure", {
  skip_if_not_installed("arf")

  task = tgen("circle", d = 5)$generate(n = 50)
  sampler = ConditionalARFSampler$new(task, finite_bounds = "no")

  # Check that removed/hardcoded parameters are not exposed
  hardcoded = c("evidence_row_mode", "sample_NAs", "nomatch", "n_synth")
  expect_false(any(hardcoded %in% sampler$param_set$ids()))

  # Check parameter types and defaults
  expect_equal(sampler$param_set$params[id == "finite_bounds"]$cls, "ParamFct")
  expect_equal(sampler$param_set$params[id == "finite_bounds"]$default[[1]], "local")
  expect_null(sampler$psi_unbounded)
  expect_true(sampler$param_set$params[id == "round"]$default[[1]])
  expect_equal(sampler$param_set$params[id == "stepsize"]$default[[1]], 0)
  expect_false(sampler$param_set$params[id == "verbose"]$default[[1]])
  expect_false(sampler$param_set$params[id == "parallel"]$default[[1]])
})

test_that("ConditionalARFSampler parameter priority and storage", {
  skip_if_not_installed("arf")

  task = tgen("circle", d = 5)$generate(n = 50)
  sampler = ConditionalARFSampler$new(
    task,
    conditioning_set = "x2",
    verbose = FALSE,
    parallel = FALSE
  )

  # Stored parameters should be used
  sampled1 = sampler$sample("x1")
  expect_sampler_output_structure(sampled1, task, nrows = 50)

  # Override at call time
  sampled2 = sampler$sample("x1", verbose = TRUE)
  expect_sampler_output_structure(sampled2, task, nrows = 50)

  # Stored parameters remain unchanged
  expect_false(sampler$param_set$values$verbose)
  expect_false(sampler$param_set$values$parallel)
  expect_equal(sampler$param_set$values$conditioning_set, "x2")
})

test_that("ConditionalARFSampler errors when parallel = TRUE but no backend registered", {
  skip_if_not_installed("arf")

  task = tsk("iris")
  sampler = ConditionalARFSampler$new(task, parallel = FALSE, verbose = FALSE)
  # Simulate deserialization scenario: parallel was TRUE when saved
  sampler$param_set$set_values(parallel = TRUE)

  # Ensure no parallel backend (registerDoSEQ counts as unregistered)
  foreach::registerDoSEQ()

  expect_error(
    sampler$sample("Sepal.Length", conditioning_set = "Sepal.Width"),
    "no parallel backend is registered"
  )

  # Calling $sample() with parallel = FALSE override should work
  expect_no_error(
    sampler$sample("Sepal.Length", conditioning_set = "Sepal.Width", parallel = FALSE)
  )
})

test_that("ConditionalARFSampler conditioning_set parameter behavior", {
  skip_if_not_installed("arf")

  task = tgen("friedman1")$generate(n = 100)
  test_conditioning_set_behavior(ConditionalARFSampler, task, verbose = FALSE)
})

test_that("ConditionalARFSampler preserves feature types", {
  skip_if_not_installed("arf")
  test_sampler_feature_types(ConditionalARFSampler, verbose = FALSE)
})

test_that("ConditionalARFSampler obeys draw-major order under samples_per_row > 1", {
  skip_if_not_installed("arf")
  set.seed(123L)
  n = 20L
  dt = data.table::data.table(
    y = rnorm(n),
    x1 = rnorm(n),
    x2 = rnorm(n),
    tag = seq_len(n) + 0.5
  )
  task = mlr3::as_task_regr(dt, target = "y")
  sampler = ConditionalARFSampler$new(task, conditioning_set = c("x2", "tag"), verbose = FALSE)

  expect_draw_major_row_order(
    sampler,
    task,
    feature = "x1",
    tag_column = "tag",
    samples_per_row = 4L
  )
})

test_that("ConditionalARFSampler calls arf::forge with n_synth > 1, not duplicated evidence", {
  skip_if_not_installed("arf")
  set.seed(123L)
  task = mlr3::tgen("2dnormals")$generate(n = 50L)
  sampler = ConditionalARFSampler$new(task, conditioning_set = "x2", verbose = FALSE)

  forge_calls = list()
  real_forge = arf::forge # capture before mocking to avoid recursion
  recorder = function(...) {
    args = list(...)
    forge_calls[[length(forge_calls) + 1L]] <<- list(
      n_synth = args$n_synth,
      nrow_evidence = if (is.null(args$evidence)) 0L else nrow(args$evidence)
    )
    real_forge(...) # delegate to real implementation
  }

  testthat::with_mocked_bindings(
    forge = recorder,
    .package = "arf",
    {
      sampler$sample("x1", row_ids = task$row_ids[1:10], samples_per_row = 5L)
    }
  )

  expect_length(forge_calls, 1L)
  expect_equal(forge_calls[[1L]]$n_synth, 5L)
  expect_equal(forge_calls[[1L]]$nrow_evidence, 10L)
})

test_that("ConditionalARFSampler draws out-of-range evidence conditionally, not marginally", {
  skip_if_not_installed("arf")
  set.seed(4471)
  x1 = rnorm(400)
  task = as_task_regr(data.table(x1 = x1, x2 = x1 + rnorm(400, sd = 0.3), y = rnorm(400)), target = "y")
  sampler = ConditionalARFSampler$new(task, verbose = FALSE)
  expect_equal(sampler$param_set$values$finite_bounds, "local")
  checkmate::expect_list(sampler$psi_unbounded)

  newdata = data.table(x1 = 0, x2 = c(-6, 0, 6), y = 0)
  out = sampler$sample_newdata("x1", newdata = newdata, conditioning_set = "x2", samples_per_row = 30L)
  expect_identical(nrow(out), 90L)
  expect_false(anyNA(out$x1))
  # Draw-major output: evidence row i occupies every third row starting at i.
  means = vapply(1:3, function(i) mean(out$x1[seq(i, 90L, by = 3L)]), numeric(1))
  expect_lt(means[1], -1)
  expect_gt(means[3], 1)
})
