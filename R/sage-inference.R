# SAGE inference lane (sage-inference/DESIGN.md): coverage and error rates of
# `ci_method = "loss_shap"` against known truths.
#
# A job is one game: a training sample and a model fitted on it. The truth is the exact
# estimator on a large independent evaluation sample, and the methods run on repeated
# independent test sets, so the model is fixed while the test set varies.

# DGP: Gaussian AR(1) features x1 to x5, a linear part, an interaction whose x4 has no main
# effect, a null feature x5 that is correlated with x4, and a pure noise feature x6 that is
# independent of everything. p = 6 keeps the exact estimator cheap enough for the truth.
sinf_spec <- function(correlation = 0.8, outcome = c("regr", "binary", "multiclass")) {
	outcome <- match.arg(outcome)
	features <- paste0("x", 1:6)
	sigma <- diag(6)
	sigma[1:5, 1:5] <- stats::toeplitz(correlation^(0:4))
	list(
		p = 6L,
		features = features,
		correlation = correlation,
		sigma = sigma,
		# The oracle sampler of the CFI lane reads `marginal`.
		marginal = cfi_marginal("gaussian"),
		outcome = outcome,
		null_features = c("x5", "x6"),
		mean_fun = function(x) x[, 1] + 0.5 * x[, 2] + 0.5 * x[, 3] + x[, 3] * x[, 4]
	)
}

sinf_task <- function(spec, n) {
	x <- mvtnorm::rmvnorm(n, sigma = spec$sigma)
	colnames(x) <- spec$features
	eta <- spec$mean_fun(x)
	dt <- data.table::data.table(x)
	if (spec$outcome == "regr") {
		dt[, y := eta + stats::rnorm(n)]
		return(mlr3::as_task_regr(dt, target = "y", id = "sinf"))
	}
	if (spec$outcome == "binary") {
		y <- ifelse(stats::runif(n) < stats::plogis(eta), "b", "a")
		dt[, y := factor(y, levels = c("a", "b"))]
	} else {
		# Ordered three-class outcome: a logistic latent variable cut at fixed thresholds.
		y <- cut(eta + stats::rlogis(n), breaks = c(-Inf, -1, 1, Inf), labels = c("a", "b", "c"))
		dt[, y := factor(y, levels = c("a", "b", "c"))]
	}
	mlr3::as_task_classif(dt, target = "y", id = "sinf")
}

sinf_learner <- function(learner_type = c("linear", "rf"), outcome, n_trees = 100) {
	requireNamespace("mlr3learners", quietly = TRUE)
	learner_type <- match.arg(learner_type)
	if (learner_type == "rf") {
		key <- if (outcome == "regr") "regr.ranger" else "classif.ranger"
		learner <- lrn(key, num.trees = n_trees, num.threads = n_threads())
	} else {
		learner <- switch(
			outcome,
			regr = lrn("regr.lm"),
			binary = lrn("classif.log_reg"),
			multiclass = lrn("classif.multinom", trace = FALSE)
		)
	}
	if (outcome != "regr") {
		learner$predict_type <- "prob"
	}
	learner
}

sinf_measure <- function(outcome, measure_id = NA_character_) {
	if (!is.na(measure_id)) {
		return(mlr3::msr(measure_id))
	}
	mlr3::msr(if (outcome == "regr") "regr.mse" else "classif.logloss")
}

# Problem: one training sample and the model fitted on it. The model is part of the instance,
# so jobs that differ only in algorithm parameters decompose the same model.
prob_sinf <- function(
	data = NULL,
	job = NULL,
	n_train = 1000,
	correlation = 0.8,
	outcome = "regr",
	learner_type = "linear",
	n_trees = 100,
	...
) {
	spec <- sinf_spec(correlation = correlation, outcome = outcome)
	task <- sinf_task(spec, n_train)
	learner <- sinf_learner(learner_type, outcome, n_trees)
	learner$train(task)
	list(
		task = task,
		spec = spec,
		learner = learner,
		learner_type = learner_type,
		n_features = spec$p,
		n_samples = n_train,
		task_type = task$task_type
	)
}

# Estimator settings by id.
sinf_estimator_args <- function(estimator_id) {
	switch(
		estimator_id,
		exact = list(estimator = "exact"),
		perm5 = list(estimator = "permutation", n_permutations = 5L, early_stopping = FALSE),
		perm20 = list(estimator = "permutation", n_permutations = 20L, early_stopping = FALSE),
		# The stopping rule makes the number of permutations depend on the data.
		perm_es = list(
			estimator = "permutation",
			n_permutations = 50L,
			early_stopping = TRUE,
			se_threshold = 0.05
		),
		kernel = list(estimator = "kernel"),
		cli::cli_abort("Unknown estimator id {.val {estimator_id}}")
	)
}

# Methods run on every test set. `truth` names the truth an interval is meant to cover,
# other truths are compared in the analysis.
sinf_methods <- function(study = c("marginal", "conditional"), set = c("pilot", "full", "smoke")) {
	study <- match.arg(study)
	set <- match.arg(set)
	if (study == "marginal") {
		methods <- rbind(
			data.table(
				background = "observation",
				estimator_id = c("exact", "perm5", "perm20", "perm_es", "kernel")
			),
			# One set per job, shared by its test sets: conditional on the set.
			data.table(background = "fixed", estimator_id = c("exact", "perm20")),
			# A new set for every test set, as a user gets it.
			data.table(background = "fixed_redrawn", estimator_id = "exact")
		)
		if (set == "smoke") {
			methods <- methods[estimator_id %in% c("exact", "perm5", "kernel")]
		}
	} else {
		methods <- rbind(
			data.table(sampler = "oracle", fit = "none", estimator_id = c("exact", "perm20")),
			CJ(sampler = c("gaussian", "arf", "knn"), fit = c("train", "all"), estimator_id = "exact"),
			data.table(sampler = "gaussian", fit = "train", estimator_id = "perm20")
		)
		if (set == "smoke") {
			methods <- methods[sampler %in% c("oracle", "gaussian") & estimator_id == "exact"]
		}
	}
	methods[, method_id := .I][]
}

# Test (or evaluation) rows followed by the training rows, with a resampling that scores the
# former. MarginalSAGE takes its background from the training rows of the resampling.
sinf_combined <- function(task_eval, train_dt) {
	eval_ids <- task_eval$row_ids
	task <- task_eval$clone()$rbind(train_dt)
	train_ids <- setdiff(task$row_ids, eval_ids)
	list(
		task = task,
		train_ids = train_ids,
		resampling = rsmp("custom")$instantiate(
			task,
			train_sets = list(train_ids),
			test_sets = list(eval_ids)
		)
	)
}

sinf_make_sampler <- function(sampler, task, spec) {
	switch(
		sampler,
		oracle = OracleSampler$new(task, spec),
		gaussian = ConditionalGaussianSampler$new(task),
		arf = ConditionalARFSampler$new(task, verbose = FALSE),
		knn = ConditionalKNNSampler$new(task, k = 5),
		cli::cli_abort("Unknown sampler {.val {sampler}}")
	)
}

# One SAGE object on `task_eval`. `background_pos` are positions in `train_dt` of a fixed
# background set. `sampler` is a fitted sampler, or a name to fit one on all rows of the
# combined task, test rows included (xplainfi's default use).
sinf_sage <- function(
	ctx,
	task_eval,
	estimator_id,
	background = NULL,
	background_pos = NULL,
	sampler = NULL
) {
	comb <- sinf_combined(task_eval, ctx$train_dt)
	args <- c(
		list(
			task = comb$task,
			learner = ctx$learner,
			measure = ctx$measure,
			resampling = comb$resampling,
			n_samples = ctx$n_samples,
			batch_size = ctx$batch_size
		),
		sinf_estimator_args(estimator_id)
	)
	if (ctx$study == "marginal") {
		if (background == "observation") {
			args$background <- "observation"
		} else {
			args$background <- "fixed"
			if (!is.null(background_pos)) {
				args$background_row_ids <- comb$train_ids[background_pos]
			}
		}
		suppressMessages(do.call(MarginalSAGE$new, args))
	} else {
		if (is.character(sampler)) {
			sampler <- sinf_make_sampler(sampler, comb$task, ctx$spec)
		}
		suppressMessages(do.call(ConditionalSAGE$new, c(args, list(sampler = sampler))))
	}
}

# Truth: exact estimator on `n_eval` independent rows, in chunks to bound memory. The
# observation-wise values give the truth's own standard error.
sinf_truth <- function(ctx, n_eval, chunk = 1000L, ...) {
	n_chunks <- ceiling(n_eval / chunk)
	obs <- data.table::rbindlist(lapply(seq_len(n_chunks), function(i) {
		sage <- sinf_sage(ctx, sinf_task(ctx$spec, chunk), "exact", ...)
		sage$compute()
		sage$obs_loss()[, .(feature, obs_importance)]
	}))
	obs[,
		.(truth = mean(obs_importance), truth_se = stats::sd(obs_importance) / sqrt(.N)),
		by = feature
	]
}

# Estimates of one computed SAGE object. The kernel estimator has no observation-wise
# values, so it only reports its estimate and convergence standard error.
sinf_extract <- function(sage, time) {
	conv <- sage$convergence()
	conv_se <- if (is.null(conv)) NULL else conv[, .(feature, conv_se = se)]
	if (sage$param_set$values$estimator == "kernel") {
		out <- sage$importance()[, .(feature, est = importance)]
		out[, c("se", "conf_lower", "conf_upper", "p_greater") := NA_real_]
	} else {
		quiet <- function(x) suppressWarnings(suppressMessages(x))
		two <- quiet(sage$importance(ci_method = "loss_shap", conf_level = 0.95))
		one <- quiet(sage$importance(ci_method = "loss_shap", alternative = "greater"))
		out <- merge(
			two[, .(feature, est = importance, se, conf_lower, conf_upper)],
			one[, .(feature, p_greater = p.value)],
			by = "feature"
		)
	}
	if (is.null(conv_se)) {
		out[, conv_se := NA_real_]
	} else {
		out <- merge(out, conv_se, by = "feature", all.x = TRUE)
	}
	budget <- sage$budget
	out[, `:=`(budget_used = budget$used, converged = budget$converged, time = time)]
	out[]
}

sinf_compute <- function(sage) {
	time <- system.time(suppressWarnings(suppressMessages(sage$compute())))[["elapsed"]]
	sinf_extract(sage, time)
}

# One game, all methods: truths on an evaluation sample, then `n_sets` independent test
# sets per test size, each run by every method.
algo_SAGEInference <- function(
	data = NULL,
	job = NULL,
	instance,
	study = "marginal",
	sage_n_samples = 30,
	measure_id = NA_character_,
	n_test = "200,1000",
	n_sets = 25,
	n_eval = 50000,
	n_eval_sampler = 20000,
	method_set = "pilot",
	batch_size = 100000
) {
	spec <- instance$spec
	n_tests <- as.integer(strsplit(as.character(n_test), ",", fixed = TRUE)[[1]])
	ctx <- list(
		study = study,
		spec = spec,
		learner = instance$learner,
		measure = sinf_measure(spec$outcome, measure_id),
		train_dt = instance$task$data(),
		n_samples = as.integer(sage_n_samples),
		batch_size = as.integer(batch_size)
	)
	methods <- sinf_methods(study, method_set)

	if (study == "marginal") {
		set0 <- sample.int(nrow(ctx$train_dt), ctx$n_samples)
		samplers <- NULL
		t_truth <- system.time({
			truth <- data.table::rbindlist(
				list(
					observation = sinf_truth(ctx, n_eval, background = "observation"),
					fixed = sinf_truth(ctx, n_eval, background = "fixed", background_pos = set0)
				),
				idcol = "truth_id"
			)
		})[["elapsed"]]
	} else {
		# Fitted once on the training rows and reused, so the truth of a sampler and its
		# intervals refer to the same fit.
		sampler_ids <- setdiff(unique(methods$sampler), "oracle")
		samplers <- lapply(stats::setNames(nm = c("oracle", sampler_ids)), function(s) {
			sinf_make_sampler(s, instance$task, spec)
		})
		t_truth <- system.time({
			truth <- data.table::rbindlist(
				lapply(stats::setNames(nm = names(samplers)), function(s) {
					sinf_truth(ctx, if (s == "oracle") n_eval else n_eval_sampler, sampler = samplers[[s]])
				}),
				idcol = "truth_id"
			)
		})[["elapsed"]]
	}

	run_method <- function(m, task_test) {
		sage <- if (study == "marginal") {
			sinf_sage(
				ctx,
				task_test,
				m$estimator_id,
				background = m$background,
				background_pos = if (m$background == "fixed") set0
			)
		} else {
			sinf_sage(
				ctx,
				task_test,
				m$estimator_id,
				sampler = if (m$fit == "all") m$sampler else samplers[[m$sampler]]
			)
		}
		cbind(m, sinf_compute(sage))
	}

	estimates <- data.table::rbindlist(lapply(n_tests, function(n) {
		data.table::rbindlist(lapply(seq_len(n_sets), function(r) {
			task_test <- sinf_task(spec, n)
			res <- data.table::rbindlist(lapply(seq_len(nrow(methods)), function(i) {
				run_method(methods[i], task_test)
			}))
			res[, `:=`(n_test = n, set = r)]
		}))
	}))

	data.table::data.table(
		sinf_estimates = list(estimates),
		sinf_truth = list(truth),
		truth_time = t_truth,
		learner_performance = sinf_performance(instance$learner, spec),
		n_features = instance$n_features,
		n_samples = instance$n_samples,
		task_type = instance$task_type
	)
}

sinf_performance <- function(learner, spec, n = 5000L) {
	measure <- mlr3::msr(if (spec$outcome == "regr") "regr.rsq" else "classif.acc")
	unname(learner$predict(sinf_task(spec, n))$score(measure))
}

# Resampling study: `$compute()` trains its own models on one data set, as a user runs it.
# With several iterations "loss_shap" pools the test observations of all models. The truth
# of a job is the mean of the true values of its models, each from the exact estimator on
# an evaluation sample with that model's training rows as background pool.
algo_SAGEInferenceCV <- function(
	data = NULL,
	job = NULL,
	instance,
	resampling_id = "cv5",
	sage_n_samples = 30,
	estimator_ids = "exact,perm20",
	n_eval = 20000,
	batch_size = 100000
) {
	spec <- instance$spec
	task <- instance$task
	measure <- sinf_measure(spec$outcome)
	resampling <- switch(
		resampling_id,
		holdout = rsmp("holdout", ratio = 2 / 3),
		cv5 = rsmp("cv", folds = 5)
	)
	resampling$instantiate(task)
	ids <- strsplit(estimator_ids, ",", fixed = TRUE)[[1]]
	seed <- sample.int(.Machine$integer.max, 1L)

	runs <- lapply(stats::setNames(nm = ids), function(id) {
		args <- c(
			list(
				task = task,
				learner = instance$learner$clone()$reset(),
				measure = measure,
				resampling = resampling,
				n_samples = as.integer(sage_n_samples),
				batch_size = as.integer(batch_size)
			),
			sinf_estimator_args(id)
		)
		sage <- suppressMessages(do.call(MarginalSAGE$new, args))
		# Models are trained first in `$compute()`: the same seed gives all estimators the same models.
		set.seed(seed)
		time <- system.time(suppressWarnings(suppressMessages(sage$compute())))[["elapsed"]]
		list(sage = sage, estimates = cbind(estimator_id = id, sinf_extract(sage, time)))
	})

	models <- runs[[1L]]$sage$resample_result$learners
	t_truth <- system.time({
		truth <- data.table::rbindlist(
			lapply(seq_along(models), function(k) {
				ctx <- list(
					study = "marginal",
					spec = spec,
					learner = models[[k]],
					measure = measure,
					train_dt = task$data(rows = resampling$train_set(k)),
					n_samples = as.integer(sage_n_samples),
					batch_size = as.integer(batch_size)
				)
				sinf_truth(ctx, n_eval, background = "observation")
			}),
			idcol = "iter"
		)
	})[["elapsed"]]

	data.table::data.table(
		sinf_estimates = list(data.table::rbindlist(lapply(runs, `[[`, "estimates"))),
		sinf_truth = list(truth),
		truth_time = t_truth,
		learner_performance = unname(runs[[1L]]$sage$resample_result$aggregate(
			mlr3::msr(if (spec$outcome == "regr") "regr.rsq" else "classif.acc")
		)),
		n_features = instance$n_features,
		n_samples = instance$n_samples,
		task_type = instance$task_type
	)
}
