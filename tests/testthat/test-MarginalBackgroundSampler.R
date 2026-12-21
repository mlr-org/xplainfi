# Tests for MarginalBackgroundSampler

test_that("MarginalBackgroundSampler initialization works", {
  task = tgen("circle", d = 5)$generate(n = 100)
  sampler = MarginalBackgroundSampler$new(task)

  expect_s3_class(sampler, "MarginalBackgroundSampler")
  expect_s3_class(sampler, "MarginalSampler")
  expect_equal(sampler$label, "Marginal background sampler")
  expect_s3_class(sampler$param_set, "ParamSet")

  # Background data should be stored
  expect_true(data.table::is.data.table(sampler$background_data))
  expect_equal(nrow(sampler$background_data), 100)
  expect_named(sampler$background_data, task$feature_names)
})

test_that("MarginalBackgroundSampler sampling works", {
  task = tgen("circle", d = 5)$generate(n = 100)
  sampler = MarginalBackgroundSampler$new(task)
  data = task$data()

  # Test single feature sampling
  sampled_data = sampler$sample("x1")

  expect_sampler_output_structure(sampled_data, task, nrows = 100)
  expect_feature_type_consistency(sampled_data, task)

  # Sampled values should come from background data
  expect_true(all(sampled_data$x1 %in% sampler$background_data$x1))
})

test_that("MarginalBackgroundSampler handles multiple features", {
  task = tgen("circle", d = 5)$generate(n = 100)
  sampler = MarginalBackgroundSampler$new(task)
  data = task$data()

  features = c("x1", "x2", "x3")
  sampled_data = sampler$sample(features)

  expect_sampler_output_structure(sampled_data, task, nrows = 100)
  expect_feature_type_consistency(sampled_data, task)

  # Sampled values should come from background data
  for (feat in features) {
    expect_true(all(sampled_data[[feat]] %in% sampler$background_data[[feat]]))
  }
})

test_that("MarginalBackgroundSampler with n_samples", {
  task = tgen("circle", d = 5)$generate(n = 100)

  # Create sampler with subsampled background data
  sampler = MarginalBackgroundSampler$new(task, n_samples = 50L)

  expect_equal(nrow(sampler$background_data), 50)

  sampled_data = sampler$sample("x1", row_ids = 1:10)

  expect_sampler_output_structure(sampled_data, task, nrows = 10)

  # All sampled values should be from the task (background is subset of task)
  expect_true(all(sampled_data$x1 %in% task$data()$x1))
})

test_that("MarginalBackgroundSampler sample_newdata works", {
  task = tgen("circle", d = 5)$generate(n = 100)
  sampler = MarginalBackgroundSampler$new(task)

  newdata = tgen("circle", d = 5)$generate(n = 20)$data()
  sampled_data = sampler$sample_newdata("x1", newdata = newdata)

  expect_sampler_output_structure(sampled_data, task, nrows = 20)

  # Sampled values should come from background data
  expect_true(all(sampled_data$x1 %in% sampler$background_data$x1))

  # Original newdata should be unchanged
  expect_equal(nrow(newdata), 20)
})

test_that("MarginalBackgroundSampler preserves within-row dependencies", {
  set.seed(123)
  n = 100
  x1 = rnorm(n)
  data = data.table::data.table(
    x1 = x1,
    x2 = x1 * 2, # Perfect correlation
    x3 = x1 * 3,
    y = x1 + rnorm(n, sd = 0.1)
  )
  task = as_task_regr(data, target = "y")

  sampler = MarginalBackgroundSampler$new(task)

  # Sample multiple correlated features
  sampled_data = sampler$sample(c("x1", "x2", "x3"), row_ids = 1:50)

  # Within each sampled row, the relationships should be preserved
  expect_true(all(abs(sampled_data$x2 - sampled_data$x1 * 2) < 1e-10))
  expect_true(all(abs(sampled_data$x3 - sampled_data$x1 * 3) < 1e-10))
})

test_that("MarginalBackgroundSampler vs MarginalPermutationSampler difference", {
  set.seed(123)
  n = 100
  x1 = rnorm(n)
  data = data.table::data.table(
    x1 = x1,
    x2 = x1 * 2 + rnorm(n, sd = 0.1),
    y = x1 + rnorm(n, sd = 0.1)
  )
  task = as_task_regr(data, target = "y")

  # MarginalBackgroundSampler preserves within-row correlation
  marginal_bg = MarginalBackgroundSampler$new(task)
  sampled_ref = marginal_bg$sample(c("x1", "x2"))
  cor_ref = cor(sampled_ref$x1, sampled_ref$x2)

  # MarginalPermutationSampler breaks all correlations
  permutation = MarginalPermutationSampler$new(task)
  set.seed(456)
  sampled_perm = permutation$sample(c("x1", "x2"))
  cor_perm = cor(sampled_perm$x1, sampled_perm$x2)

  # MarginalBackgroundSampler should preserve correlation better
  expect_gt(abs(cor_ref), abs(cor_perm) * 0.5)
})

test_that("MarginalBackgroundSampler works with different task types", {
  # Regression task
  task_regr = tgen("circle", d = 4)$generate(n = 100)
  sampler_regr = MarginalBackgroundSampler$new(task_regr)
  sampled_regr = sampler_regr$sample("x1")
  expect_sampler_output_structure(sampled_regr, task_regr, nrows = 100)

  # Binary classification task
  task_classif = tsk("sonar")
  sampler_classif = MarginalBackgroundSampler$new(task_classif)
  sampled_classif = sampler_classif$sample("V1")
  expect_sampler_output_structure(sampled_classif, task_classif, nrows = task_classif$nrow)

  # Multiclass classification task
  task_multi = tsk("iris")
  sampler_multi = MarginalBackgroundSampler$new(task_multi)
  sampled_multi = sampler_multi$sample("Sepal.Length")
  expect_sampler_output_structure(sampled_multi, task_multi, nrows = 150)
})

test_that("MarginalBackgroundSampler handles n_samples edge cases", {
  task = tgen("circle", d = 5)$generate(n = 100)

  # n_samples larger than task size
  sampler = MarginalBackgroundSampler$new(task, n_samples = 200L)
  expect_equal(nrow(sampler$background_data), 100) # Capped at task size

  # n_samples = 1
  sampler_small = MarginalBackgroundSampler$new(task, n_samples = 1L)
  expect_equal(nrow(sampler_small$background_data), 1)
})

test_that("MarginalBackgroundSampler preserves feature types", {
  test_sampler_feature_types(MarginalBackgroundSampler)
})

test_that("MarginalBackgroundSampler obeys draw-major order under samples_per_row > 1", {
  set.seed(123L)
  n = 10L
  dt = data.table::data.table(
    y = rnorm(n),
    x = rnorm(n),
    tag = seq_len(n) + 0.5
  )
  task = mlr3::as_task_regr(dt, target = "y")
  sampler = MarginalBackgroundSampler$new(task)

  expect_draw_major_row_order(
    sampler,
    task,
    feature = "x",
    tag_column = "tag",
    samples_per_row = 4L
  )
})

test_that("MarginalReferenceSampler is a deprecated alias", {
  task = tgen("friedman1")$generate(n = 40)
  expect_warning(sampler <- MarginalReferenceSampler$new(task, n_samples = 15L), "deprecated")
  expect_s3_class(sampler, "MarginalBackgroundSampler")
  expect_warning(ref <- sampler$reference_data, "deprecated")
  expect_identical(ref, sampler$background_data)
})
