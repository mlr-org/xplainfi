# Calibration of `$importance(ci_method = "loss_shap")` for SAGE.
# Estimand: the population SAGE value of ONE fixed trained model, with a fixed background
# sample or a fixed pool of per-observation background sets (MarginalSAGE), or a fixed fitted
# sampler (ConditionalSAGE). Each replication draws
# a fresh test set from the DGP; the truth is the exact estimator on a very large test set.
# Run: R_PROFILE_USER=/dev/null Rscript attic/sage-obs-inference/calibration.R [n_reps] [n_cores] [raw_out.rds] [scenarios]
# `scenarios` is a comma-separated subset; its rows replace those of the same scenarios in calibration.csv.
devtools::load_all(quiet = TRUE)
library(mlr3)
library(mlr3learners)
library(data.table)
lgr::get_logger("mlr3")$set_threshold("warn")
xplain_opt(verbose = FALSE, progress = FALSE)
setDTthreads(1L)

args = commandArgs(trailingOnly = TRUE)
n_reps = if (length(args) >= 1L) as.integer(args[1L]) else 500L
n_cores = if (length(args) >= 2L) as.integer(args[2L]) else 8L
raw_out = if (length(args) >= 3L && nzchar(args[3L])) args[3L] else NULL
selected = if (length(args) >= 4L) strsplit(args[4L], ",")[[1L]] else NULL
out_dir = "attic/sage-obs-inference"

n_train = 2000L
n_samples = 30L
n_truth_chunks = as.integer(Sys.getenv("SAGE_TRUTH_CHUNKS", "20"))
n_truth_chunk = 10000L

# The package has no classification DGP: logistic model in x1 and x2, x3 is noise.
sim_dgp_logistic = function(n) {
  x = data.table(x1 = rnorm(n), x2 = rnorm(n), x3 = rnorm(n))
  x[, y := factor(rbinom(n, 1L, plogis(1.5 * x1 - x2)), levels = 0:1, labels = c("neg", "pos"))]
  as_task_classif(x, target = "y", id = paste0("logistic_", n))
}

scenarios = list(
  marginal_lm_correlated = list(class = "marginal", dgp = sim_dgp_correlated, learner = lrn("regr.lm")),
  marginal_ranger_interactions = list(
    class = "marginal",
    dgp = sim_dgp_interactions,
    learner = lrn("regr.ranger", num.trees = 20, min.node.size = 20, num.threads = 1, seed = 1)
  ),
  conditional_lm_correlated = list(class = "conditional", dgp = sim_dgp_correlated, learner = lrn("regr.lm")),
  conditional_ranger_correlated = list(
    class = "conditional",
    dgp = sim_dgp_correlated,
    learner = lrn("regr.ranger", num.trees = 20, min.node.size = 20, num.threads = 1, seed = 1)
  ),
  marginal_logreg_logistic = list(
    class = "marginal",
    dgp = sim_dgp_logistic,
    learner = lrn("classif.log_reg", predict_type = "prob"),
    measure = msr("classif.logloss")
  ),
  # What the method does not cover: the background sample is redrawn in every replication, as when
  # MarginalSAGE subsamples it from the task, and the truth marginalizes over the population.
  marginal_lm_correlated_redrawn_reference = list(
    class = "marginal",
    dgp = sim_dgp_correlated,
    learner = lrn("regr.lm"),
    redraw_background = TRUE
  ),
  # `background = "observation"`: every test observation gets its own background set from the fixed
  # training pool. Same model and pool as the redrawn scenario above, whose truth is the
  # population marginalization, so the two truths differ by the finite-`n_samples` bias.
  marginal_lm_correlated_per_observation = list(
    class = "marginal",
    dgp = sim_dgp_correlated,
    learner = lrn("regr.lm"),
    background = "observation",
    seed_as = "marginal_lm_correlated_redrawn_reference"
  ),
  marginal_ranger_interactions_per_observation = list(
    class = "marginal",
    dgp = sim_dgp_interactions,
    learner = lrn("regr.ranger", num.trees = 20, min.node.size = 20, num.threads = 1, seed = 1),
    background = "observation",
    seed_as = "marginal_ranger_interactions"
  )
)
estimators = list(
  exact = list(estimator = "exact"),
  perm5 = list(estimator = "permutation", n_permutations = 5L),
  perm20 = list(estimator = "permutation", n_permutations = 20L)
)
n_tests = c(100L, 500L)

# Model, background data, and sampler are fitted once on the training sample and then held fixed.
setup_scenario = function(scenario, seed) {
  set.seed(seed)
  task_train = scenario$dgp(n_train)
  learner = scenario$learner$clone()$train(task_train)
  pool = task_train$data()
  list(
    class = scenario$class,
    dgp = scenario$dgp,
    learner = learner,
    measure = scenario$measure %||% msr("regr.mse"),
    features = task_train$feature_names,
    pool = pool,
    background = pool[sample(n_train, n_samples)],
    background_mode = scenario$background %||% "fixed",
    sampler = if (scenario$class == "conditional") ConditionalGaussianSampler$new(task_train),
    redraw_background = isTRUE(scenario$redraw_background)
  )
}

# MarginalSAGE takes its background from the training rows of the resampling, so the background rows
# (fixed mode: the set itself, observation mode: the pool) are appended to the test task as its training set.
run_sage = function(fixed, task_test, estimator_args, background = fixed$background) {
  args = c(
    list(learner = fixed$learner, measure = fixed$measure),
    estimator_args,
    list(n_samples = n_samples, batch_size = 1e6L)
  )
  sage = if (fixed$class == "marginal") {
    test_ids = task_test$row_ids
    task = task_test$clone()$rbind(background)
    train_ids = setdiff(task$row_ids, test_ids)
    resampling = rsmp("custom")$instantiate(task, train_sets = list(train_ids), test_sets = list(test_ids))
    background_args = if (fixed$background_mode == "observation") {
      list(background = "observation")
    } else {
      list(background = "fixed", background_row_ids = train_ids)
    }
    do.call(MarginalSAGE$new, c(args, list(task = task, resampling = resampling), background_args))
  } else {
    resampling = rsmp("custom")$instantiate(task_test, train_sets = list(1L), test_sets = list(task_test$row_ids))
    do.call(ConditionalSAGE$new, c(args, list(task = task_test, resampling = resampling, sampler = fixed$sampler)))
  }
  sage$compute()
  sage
}

background_for = function(fixed, truth = FALSE) {
  if (fixed$background_mode == "observation") {
    return(fixed$pool)
  }
  if (!fixed$redraw_background) {
    return(fixed$background)
  }
  if (truth) {
    # A linear model's marginalized prediction depends on the background only through its mean, so
    # a background with the population mean (zero) gives the population marginalization exactly.
    mirrored = copy(fixed$background)
    mirrored[, (fixed$features) := lapply(.SD, `-`), .SDcols = fixed$features]
    return(rbind(fixed$background, mirrored))
  }
  fixed$dgp(n_samples)$data()
}

truth_scenario = function(fixed, seed) {
  chunks = parallel::mclapply(seq_len(n_truth_chunks), mc.cores = min(n_cores, 3L), function(chunk) {
    set.seed(seed + chunk)
    task_test = fixed$dgp(n_truth_chunk)
    run_sage(fixed, task_test, list(estimator = "exact"), background_for(fixed, truth = TRUE))$importance()
  })
  rbindlist(chunks)[, .(truth = mean(importance), truth_se = sd(importance) / sqrt(.N)), by = feature]
}

one_rep = function(fixed, n_test, estimator_args, seed) {
  set.seed(seed)
  task_test = fixed$dgp(n_test)
  sage = run_sage(fixed, task_test, estimator_args, background_for(fixed))
  two_sided = sage$importance(ci_method = "loss_shap")
  greater = sage$importance(ci_method = "loss_shap", alternative = "greater")
  parts = sage$.__enclos_env__$private$.obs_variance[order(feature)]
  var_obs = sage$obs_loss()[, .(var_obs = var(obs_importance) / .N), keyby = feature]
  convergence = sage$convergence()
  data.table(
    feature = two_sided$feature,
    est = two_sided$importance,
    se = two_sided$se,
    lower = two_sided$conf_lower,
    upper = two_sided$conf_upper,
    p_greater = greater$p.value,
    var_obs = var_obs$var_obs,
    var_mc = parts$var_mc,
    var_int = parts$var_int,
    # Existing Monte Carlo SE, which for ConditionalSAGE includes the empty-coalition term.
    se_mc = if (is.null(convergence)) 0 else convergence[order(feature), se]
  )
}

grid = CJ(scenario = names(scenarios), estimator = names(estimators), n_test = n_tests, sorted = FALSE)
truths = list()
raw = list()
for (scenario_id in selected %||% names(scenarios)) {
  scenario_seed = 4000L + 1000L * match(scenarios[[scenario_id]]$seed_as %||% scenario_id, names(scenarios))
  fixed = setup_scenario(scenarios[[scenario_id]], scenario_seed)
  time = system.time(truth <- truth_scenario(fixed, scenario_seed))[["elapsed"]]
  truths[[scenario_id]] = truth
  message(sprintf("[%s] truth done in %.0fs", scenario_id, time))
  for (row in which(grid$scenario == scenario_id)) {
    cell = grid[row]
    time = system.time({
      reps = parallel::mclapply(seq_len(n_reps), mc.cores = n_cores, function(rep) {
        # Same test sets for all estimators of a scenario and test size.
        one_rep(fixed, cell$n_test, estimators[[cell$estimator]], seed = 100000L + scenario_seed + rep)
      })
    })[["elapsed"]]
    raw[[row]] = cbind(cell, rbindlist(reps, idcol = "rep"))
    message(sprintf("[%s] %s n_test=%d done in %.0fs", scenario_id, cell$estimator, cell$n_test, time))
  }
}
raw = rbindlist(raw)[rbindlist(truths, idcol = "scenario"), on = c("scenario", "feature")]
if (!is.null(raw_out)) {
  saveRDS(raw, raw_out)
}

# Variants of the standard error: "obs" as implemented (Satterthwaite df), "obs_only" drops the
# Monte Carlo term, "sum" adds the full squared `$convergence()` SE without the interaction
# correction. The latter two use n_test - 1 degrees of freedom.
coverage = function(est, se, truth, df) mean(abs(est - truth) <= qt(0.975, df) * se)
summary_table = raw[,
  .(
    n_reps = .N,
    truth = truth[1L],
    truth_se = truth_se[1L],
    bias = mean(est) - truth[1L],
    bias_mcse = sd(est) / sqrt(.N),
    emp_sd = sd(est),
    se_ratio = sqrt(mean(se^2)) / sd(est),
    se_ratio_obs_only = sqrt(mean(var_obs)) / sd(est),
    se_ratio_sum = sqrt(mean(var_obs + se_mc^2)) / sd(est),
    coverage = mean(lower <= truth & truth <= upper),
    coverage_obs_only = coverage(est, sqrt(var_obs), truth, n_test - 1),
    coverage_sum = coverage(est, sqrt(var_obs + se_mc^2), truth, n_test - 1),
    reject_greater = mean(p_greater < 0.05)
  ),
  by = .(scenario, estimator, n_test, feature)
]
summary_table[, coverage_mcse := sqrt(coverage * (1 - coverage) / n_reps)]
out_file = file.path(out_dir, "calibration.csv")
if (!is.null(selected) && file.exists(out_file)) {
  summary_table = rbind(fread(out_file)[!scenario %in% selected], summary_table)
}
fwrite(summary_table, out_file)
print(summary_table, nrows = 200, digits = 3)
