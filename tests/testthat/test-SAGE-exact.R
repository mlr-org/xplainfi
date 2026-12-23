# Exact SAGE estimator (estimator = "exact"): enumerates all 2^p coalitions and computes
# the Shapley decomposition in closed form, so it has no coalition-sampling error.

test_that("MarginalSAGE exact estimator works for regression and classification", {
  set.seed(3163)
  task_regr = sim_dgp_independent(n = 150)
  sage_regr = MarginalSAGE$new(
    task = task_regr,
    learner = lrn("regr.rpart"),
    estimator = "exact",
    n_samples = 20L
  )
  expect_identical(sage_regr$param_set$values$estimator, "exact")
  expect_null(sage_regr$param_set$values$n_permutations)
  expect_identical(sage_regr$converged, NA)
  sage_regr$compute()
  expect_importance_dt(sage_regr$importance(), features = sage_regr$features)
  # No coalition-sampling error, so recomputation is deterministic.
  imp1 = sage_regr$importance()$importance
  sage_regr$compute()
  expect_equal(sage_regr$importance()$importance, imp1, tolerance = 1e-12)

  budget = sage_regr$budget
  expect_equal(budget$estimator, "exact")
  expect_equal(budget$unit, "coalitions")
  expect_equal(budget$requested, 2^length(sage_regr$features))
  expect_equal(budget$used, budget$requested)
  expect_equal(budget$n_evals, budget$requested)
  expect_identical(budget$converged, NA)

  task_binary = tgen("2dnormals")$generate(n = 100)
  sage_binary = MarginalSAGE$new(
    task = task_binary,
    learner = lrn("classif.rpart", predict_type = "prob"),
    estimator = "exact",
    n_samples = 20L
  )
  sage_binary$compute()
  expect_importance_dt(sage_binary$importance(), features = sage_binary$features)

  task_multi = tgen("cassini")$generate(n = 100)
  sage_multi = MarginalSAGE$new(
    task = task_multi,
    learner = lrn("classif.rpart", predict_type = "prob"),
    estimator = "exact",
    n_samples = 20L
  )
  sage_multi$compute()
  expect_importance_dt(sage_multi$importance(), features = sage_multi$features)
  expect_length(task_multi$class_names, 3L)
})

test_that("ConditionalSAGE exact estimator works with Gaussian sampler", {
  set.seed(5417)
  task = sim_dgp_correlated(n = 120)
  sage = ConditionalSAGE$new(
    task = task,
    learner = lrn("regr.rpart"),
    sampler = ConditionalGaussianSampler$new(task),
    estimator = "exact",
    n_samples = 20L
  )
  sage$compute()
  expect_importance_dt(sage$importance(), features = sage$features)
})

test_that("MarginalSAGE exact with a single feature returns the total", {
  task = tgen("friedman1")$generate(n = 120)
  sage = MarginalSAGE$new(
    task = task,
    learner = lrn("regr.rpart"),
    features = "important4",
    estimator = "exact",
    n_samples = 20L
  )
  sage$compute()
  imp = sage$importance()
  expect_importance_dt(imp, features = "important4")
  expect_equal(nrow(imp), 1L)
})

test_that("exact estimator matches an independent brute-force Shapley computation", {
  set.seed(202)
  task = tgen("friedman1")$generate(n = 200)
  task$select(c("important1", "important2", "important4", "unimportant1"))

  sage = MarginalSAGE$new(
    task = task,
    learner = lrn("regr.rpart"),
    measure = msr("regr.mse"),
    estimator = "exact",
    n_samples = 30L
  )
  sage$compute()
  est = sage$importance()[match(sage$features, feature), importance]
  phi = brute_force_shapley(sage, task)
  expect_equal(est, unname(phi), tolerance = 1e-8)
})

test_that("exact estimator records the value function per resampling iteration", {
  set.seed(6608)
  task = sim_dgp_ewald(n = 120)
  sage = MarginalSAGE$new(
    task,
    lrn("regr.rpart"),
    resampling = rsmp("cv", folds = 2L),
    estimator = "exact",
    n_samples = 10L
  )
  expect_null(sage$value_function())
  sage$compute()
  vf = sage$value_function()
  p = length(sage$features)

  checkmate::expect_data_table(vf, nrows = 2L * 2^p)
  checkmate::expect_names(names(vf), identical.to = c("iter_rsmp", "coalition", "size", "loss", "value"))
  expect_equal(vf[, .N, by = iter_rsmp]$N, rep(2^p, 2L))
  expect_equal(vf$size, lengths(vf$coalition))
  expect_equal(vf[size == 0L, value], c(0, 0))
  # Efficiency: the Shapley values of v sum to v(all features), per iteration.
  totals = vf[size == p, value]
  expect_equal(sage$scores()[, sum(importance), by = iter_rsmp]$V1, totals, tolerance = 1e-10)
  # Shapley value of the first feature from v by its definition, per iteration.
  f = sage$features[1L]
  shapley_f = vf[,
    {
      key = vapply(coalition, function(s) paste(sort(s), collapse = ","), character(1))
      without = !vapply(coalition, function(s) f %in% s, logical(1))
      with_key = vapply(coalition[without], function(s) paste(sort(c(s, f)), collapse = ","), character(1))
      .(phi = sum((value[match(with_key, key)] - value[without]) / (p * choose(p - 1L, size[without]))))
    },
    by = iter_rsmp
  ]
  expect_equal(sage$scores()[feature == f, importance], shapley_f$phi, tolerance = 1e-10)

  sage$reset()
  expect_null(sage$value_function())

  kernel = MarginalSAGE$new(
    task,
    lrn("regr.rpart"),
    estimator = "kernel",
    n_coalitions = 20L,
    n_samples = 10L,
    early_stopping = FALSE
  )
  kernel$compute()
  expect_null(kernel$value_function())
})

test_that("ConditionalSAGE exact estimator records the value function", {
  set.seed(9025)
  task = sim_dgp_ewald(n = 100)
  sage = ConditionalSAGE$new(
    task,
    lrn("regr.rpart"),
    sampler = ConditionalGaussianSampler$new(task),
    estimator = "exact",
    n_samples = 10L
  )
  sage$compute()
  vf = sage$value_function()
  checkmate::expect_data_table(vf, nrows = 2^length(sage$features))
  expect_equal(vf[size == length(sage$features), value], sum(sage$importance()$importance), tolerance = 1e-10)
})

test_that("permutation estimator converges to the exact estimator", {
  set.seed(808)
  task = tgen("friedman1")$generate(n = 150)
  task$select(c("important1", "important2", "important4", "unimportant1"))
  learner = lrn("regr.rpart")
  measure = msr("regr.mse")
  resampling = rsmp("holdout")$instantiate(task)

  # Share the background subsample so both estimators target the same value function.
  set.seed(1097)
  exact = MarginalSAGE$new(task, learner, measure, resampling = resampling, estimator = "exact", n_samples = 20L)
  exact$compute()
  set.seed(1097)
  perm = MarginalSAGE$new(task, learner, measure, resampling = resampling, n_permutations = 200L, n_samples = 20L)
  perm$compute()

  cmp = merge(exact$importance(), perm$importance(), by = "feature")
  # Totals match exactly (efficiency); values match up to Monte Carlo error.
  expect_equal(sum(cmp$importance.x), sum(cmp$importance.y), tolerance = 1e-8)
  se = perm$convergence_history[budget == 200L][match(cmp$feature, feature), se]
  expect_lte(max(abs(cmp$importance.x - cmp$importance.y) - 4 * se), 0)
})

test_that("exact estimator guards its arguments", {
  task = tgen("friedman1")$generate(n = 60) # 10 features
  learner = lrn("regr.rpart")

  expect_error(MarginalSAGE$new(task, learner, estimator = "exact", max_features = 6L), "max_features")
  expect_no_error(MarginalSAGE$new(task, learner, estimator = "exact"))
  expect_error(MarginalSAGE$new(task, learner, estimator = "exact", n_permutations = 5L), "no sampling budget")
  expect_warning(MarginalSAGE$new(task, learner, estimator = "exact", early_stopping = TRUE), "ignored")
  expect_warning(MarginalSAGE$new(task, learner, max_features = 8L), "ignored")

  sage = MarginalSAGE$new(sim_dgp_independent(n = 80), learner, estimator = "exact", n_samples = 20L)
  expect_warning(sage$compute(se_threshold = 0.1), "ignored")
  expect_null(sage$convergence_history)
  expect_null(sage$convergence())
  expect_error(sage$plot_convergence(), "not applicable to the exact estimator")
  expect_error(suppressWarnings(sage$n_permutations <- 5L), "only valid")
})

test_that("permutation budget at or above exact cost is pointed out", {
  task = sim_dgp_independent(n = 60) # 5 features: 2^5 = 32 <= 1 + 7 * 5
  sage = MarginalSAGE$new(task, lrn("regr.rpart"), n_permutations = 7L, n_samples = 10L)
  old = xplain_opt(verbose = TRUE)
  withr::defer(xplain_opt(verbose = old$verbose))
  expect_message(sage$compute(), "estimator = \"exact\"")

  sage = MarginalSAGE$new(task, lrn("regr.rpart"), n_permutations = 3L, n_samples = 10L)
  expect_no_message(sage$compute(), message = "estimator = \"exact\"")
})

test_that("kernel budget cap at or above exact cost is pointed out", {
  set.seed(5113)
  task = sim_dgp_independent(n = 60) # 20 test rows: 2^5 * 20 = 640 <= 2 * 20 + 2 * 512 pairs
  sage = MarginalSAGE$new(task, lrn("regr.rpart"), estimator = "kernel", n_coalitions = 512L, n_samples = 10L)
  old = xplain_opt(verbose = TRUE)
  withr::defer(xplain_opt(verbose = old$verbose))
  expect_message(suppressWarnings(sage$compute()), "may stop early(.|\n)*estimator = \"exact\"")
})

test_that("observation-wise SAGE values average to the SAGE values and give ci_method = \"loss_shap\"", {
  set.seed(2719)
  task = sim_dgp_correlated(n = 150)
  sage = MarginalSAGE$new(task = task, learner = lrn("regr.rpart"), estimator = "exact", n_samples = 20L)
  sage$compute()

  obs = sage$obs_loss()
  checkmate::expect_data_table(obs, nrows = 50L * 4L, any.missing = FALSE)
  expect_named(obs, c("feature", "iter_rsmp", "row_ids", "obs_importance"))
  expect_setequal(obs$row_ids, sage$resampling$test_set(1L))
  obs_mean = obs[, list(importance = mean(obs_importance), se = sd(obs_importance) / sqrt(.N)), keyby = "feature"]
  expect_equal(obs_mean$importance, sage$importance()$importance, tolerance = 1e-10)

  imp = sage$importance(ci_method = "loss_shap")
  expect_importance_dt(imp, features = sage$features)
  expect_named(imp, c("feature", "importance", "se", "statistic", "p.value", "conf_lower", "conf_upper"))
  # No coalition sampling: the SE is the standard error of the mean of the observation-wise values.
  expect_equal(imp$se, obs_mean$se, tolerance = 1e-10)
  expect_gt(imp[feature == "x1", statistic], 2)
  greater = sage$importance(ci_method = "loss_shap", alternative = "greater", p_adjust = "holm")
  checkmate::expect_numeric(greater$p.value, lower = 0, upper = 1, any.missing = FALSE)
  expect_identical(unique(greater$conf_upper), Inf)

  sage_cond = ConditionalSAGE$new(
    task = task,
    learner = lrn("regr.rpart"),
    sampler = ConditionalGaussianSampler$new(task),
    estimator = "exact",
    n_samples = 10L
  )
  sage_cond$compute()
  expect_equal(
    sage_cond$obs_loss()[, mean(obs_importance), keyby = "feature"]$V1,
    sage_cond$importance()$importance,
    tolerance = 1e-10
  )

  task_multi = tgen("cassini")$generate(n = 90)
  sage_multi = MarginalSAGE$new(
    task = task_multi,
    learner = lrn("classif.rpart", predict_type = "prob"),
    measure = msr("classif.acc"),
    estimator = "exact",
    n_samples = 20L
  )
  sage_multi$compute()
  expect_equal(
    sage_multi$obs_loss()[, mean(obs_importance), keyby = "feature"]$V1,
    sage_multi$importance()$importance,
    tolerance = 1e-10
  )
  expect_importance_dt(sage_multi$importance(ci_method = "loss_shap"), features = sage_multi$features)
})

test_that("ci_method = \"loss_shap\" does not test rounding errors of unused features", {
  set.seed(6143)
  task = sim_dgp_independent(n = 150)
  # A stump uses one feature, the featureless learner none.
  stump = MarginalSAGE$new(task, lrn("regr.rpart", maxdepth = 1L), estimator = "exact", n_samples = 10L)
  stump$compute()
  imp = stump$importance(ci_method = "loss_shap", alternative = "greater")
  used = stump$resample_result$learners[[1L]]$selected_features()
  expect_length(used, 1L)
  expect_identical(imp[!feature %in% used, statistic], rep(0, nrow(imp) - 1L))
  expect_identical(imp[!feature %in% used, p.value], rep(0.5, nrow(imp) - 1L))
  expect_gt(imp[feature %in% used, statistic], 0)

  for (estimator in c("exact", "permutation")) {
    none = MarginalSAGE$new(task, lrn("regr.featureless"), estimator = estimator, n_samples = 10L)
    none$compute()
    imp = none$importance(ci_method = "loss_shap")
    expect_identical(imp$statistic, rep(0, nrow(imp)))
    expect_identical(imp$p.value, rep(1, nrow(imp)))
  }
})

test_that("ci_method = \"loss_shap\" requires a mean-decomposable observation-wise loss", {
  set.seed(6043)
  task = sim_dgp_independent(n = 90)
  sage = MarginalSAGE$new(
    task = task,
    learner = lrn("regr.rpart"),
    measure = msr("regr.rmse"),
    estimator = "exact",
    n_samples = 10L
  )
  sage$compute()
  expect_error(sage$importance(ci_method = "loss_shap"), "mean of its observation-wise losses")
  expect_warning(expect_null(sage$obs_loss()), "No observation-wise SAGE values")
})
