# Tests for ConditionalCtreeSampler

test_that("ConditionalCtreeSampler initialization works", {
  skip_if_not_installed("partykit")
  task = tgen("friedman1")$generate(n = 100)
  sampler = ConditionalCtreeSampler$new(task)

  expect_s3_class(sampler, "ConditionalCtreeSampler")
  expect_s3_class(sampler, "ConditionalSampler")
  expect_equal(sampler$label, "Conditional Inference Tree Conditional Sampler")
  expect_s3_class(sampler$param_set, "ParamSet")

  # Check default parameters
  expect_equal(sampler$param_set$values$mincriterion, 0.95)
  expect_equal(sampler$param_set$values$minsplit, 20L)
  expect_equal(sampler$param_set$values$minbucket, 7L)
  expect_true(sampler$param_set$values$use_cache)

  # Check tree cache initialized
  expect_type(sampler$tree_cache, "environment")
})

test_that("ConditionalCtreeSampler works with custom parameters", {
  skip_if_not_installed("partykit")
  task = tgen("friedman1")$generate(n = 100)

  sampler = ConditionalCtreeSampler$new(
    task,
    mincriterion = 0.90,
    minsplit = 10L,
    minbucket = 5L,
    use_cache = FALSE
  )

  expect_equal(sampler$param_set$values$mincriterion, 0.90)
  expect_equal(sampler$param_set$values$minsplit, 10L)
  expect_equal(sampler$param_set$values$minbucket, 5L)
  expect_false(sampler$param_set$values$use_cache)
})

test_that("ConditionalCtreeSampler sampling works", {
  skip_if_not_installed("partykit")
  task = tgen("friedman1")$generate(n = 100)
  sampler = ConditionalCtreeSampler$new(task)
  data = task$data()

  # Marginal sampling
  expect_marginal_sampling(sampler, feature = "important1", row_ids = 1:20)

  # Conditional sampling
  expect_conditional_sampling(
    sampler,
    feature = "important2",
    conditioning_set = "important1",
    row_ids = 1:20
  )

  # Multiple features
  expect_conditional_sampling(
    sampler,
    feature = c("important2", "important3"),
    conditioning_set = "important1",
    row_ids = 1:20
  )

  # Multiple conditioning features
  expect_conditional_sampling(
    sampler,
    feature = "important3",
    conditioning_set = c("important1", "important2"),
    row_ids = 1:20
  )
})

test_that("ConditionalCtreeSampler sample_newdata works", {
  skip_if_not_installed("partykit")
  task = tgen("friedman1")$generate(n = 100)
  sampler = ConditionalCtreeSampler$new(task)
  test_data = task$data(rows = 1:10)

  sampled = sampler$sample_newdata(
    feature = c("important2", "important3"),
    newdata = test_data,
    conditioning_set = "important1"
  )

  expect_sampler_output_structure(sampled, task, nrows = 10)
  expect_feature_type_consistency(sampled, task)
  expect_non_sampled_unchanged(sampled, test_data, "important1")
})

test_that("ConditionalCtreeSampler caching works", {
  skip_if_not_installed("partykit")
  task = tgen("friedman1")$generate(n = 100)
  test_data = task$data(rows = 1:10)

  # With caching enabled
  sampler_cached = ConditionalCtreeSampler$new(task, use_cache = TRUE)

  # First call should build tree
  expect_length(ls(sampler_cached$tree_cache), 0)
  sampled1 = sampler_cached$sample_newdata(
    feature = "important2",
    newdata = test_data,
    conditioning_set = "important1"
  )
  expect_length(ls(sampler_cached$tree_cache), 1)

  # Second call should use cached tree
  sampled2 = sampler_cached$sample_newdata(
    feature = "important2",
    newdata = test_data,
    conditioning_set = "important1"
  )
  expect_length(ls(sampler_cached$tree_cache), 1)

  # Without caching
  sampler_uncached = ConditionalCtreeSampler$new(task, use_cache = FALSE)
  sampled3 = sampler_uncached$sample_newdata(
    feature = "important2",
    newdata = test_data,
    conditioning_set = "important1"
  )
  expect_length(ls(sampler_uncached$tree_cache), 0)
})

test_that("ConditionalCtreeSampler handles single observation", {
  skip_if_not_installed("partykit")
  task = tgen("friedman1")$generate(n = 100)
  sampler = ConditionalCtreeSampler$new(task)
  test_data = task$data(rows = 1)

  sampled = sampler$sample_newdata(
    feature = "important2",
    newdata = test_data,
    conditioning_set = "important1"
  )

  expect_sampler_output_structure(sampled, task, nrows = 1)
  expect_non_sampled_unchanged(sampled, test_data, "important1")
})

test_that("ConditionalCtreeSampler is reproducible with seed", {
  skip_if_not_installed("partykit")
  task = tgen("friedman1")$generate(n = 100)
  sampler = ConditionalCtreeSampler$new(task)
  test_data = task$data(rows = 1:10)

  sampled1 = withr::with_seed(123, {
    sampler$sample_newdata(
      feature = "important2",
      newdata = test_data,
      conditioning_set = "important1"
    )
  })

  sampled2 = withr::with_seed(123, {
    sampler$sample_newdata(
      feature = "important2",
      newdata = test_data,
      conditioning_set = "important1"
    )
  })

  expect_identical(sampled1$important2, sampled2$important2)
})

test_that("ConditionalCtreeSampler conditioning_set parameter behavior", {
  skip_if_not_installed("partykit")
  task = tgen("friedman1")$generate(n = 100)
  test_conditioning_set_behavior(ConditionalCtreeSampler, task)
})

test_that("ConditionalCtreeSampler preserves feature types", {
  skip_if_not_installed("partykit")
  test_sampler_feature_types(ConditionalCtreeSampler)
})

test_that("ConditionalCtreeSampler obeys draw-major order under samples_per_row > 1", {
  skip_if_not_installed("partykit")
  set.seed(123L)
  n = 30L
  dt = data.table::data.table(
    y = rnorm(n),
    x1 = rnorm(n),
    x2 = rnorm(n),
    tag = seq_len(n) + 0.5
  )
  task = mlr3::as_task_regr(dt, target = "y")
  sampler = ConditionalCtreeSampler$new(task, conditioning_set = c("x2", "tag"))

  expect_draw_major_row_order(
    sampler,
    task,
    feature = "x1",
    tag_column = "tag",
    samples_per_row = 3L
  )
})

test_that("ConditionalCtreeSampler sample_masked conditions each row on its own mask", {
  skip_if_not_installed("partykit")
  set.seed(2786)
  expect_sample_masked(ConditionalCtreeSampler)
})
