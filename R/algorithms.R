# Algorithm definitions for batchtools experiment

# ============================================================================
# PFI - Permutation Feature Importance
# ============================================================================

algo_PFI <- function(data = NULL, job = NULL, instance, n_repeats = 1) {
	# Create learner for this algorithm
	learner <- create_learner(
		learner_type = instance$learner_type,
		task_type = instance$task_type,
		task = instance$task
	)

	method <- PFI$new(
		task = instance$task,
		learner = learner,
		measure = instance$measure,
		resampling = instance$resampling,
		n_repeats = n_repeats
	)

	start_time <- Sys.time()
	method$compute()
	end_time <- Sys.time()

	data.table::data.table(
		importance = list(method$importance()),
		scores = list(method$scores()),
		runtime = as.numeric(difftime(end_time, start_time, units = "secs")),
		learner_performance = method$resample_result$aggregate(instance$measure_eval),
		n_features = instance$n_features,
		n_samples = instance$n_samples,
		task_type = instance$task_type
	)
}


# ============================================================================
# CFI - Conditional Feature Importance
# ============================================================================

algo_CFI <- function(
	data = NULL,
	job = NULL,
	instance,
	n_repeats = 1,
	sampler = "arf"
) {
	# Create learner for this algorithm
	learner <- create_learner(
		learner_type = instance$learner_type,
		task_type = instance$task_type,
		task = instance$task
	)

	# Create sampler instance
	sampler_instance <- create_sampler(sampler = sampler, task = instance$task)

	method <- CFI$new(
		task = instance$task,
		learner = learner,
		measure = instance$measure,
		resampling = instance$resampling,
		sampler = sampler_instance,
		n_repeats = n_repeats
	)

	start_time <- Sys.time()
	method$compute()
	end_time <- Sys.time()

	data.table::data.table(
		importance = list(method$importance()),
		scores = list(method$scores()),
		runtime = as.numeric(difftime(end_time, start_time, units = "secs")),
		learner_performance = method$resample_result$aggregate(instance$measure_eval),
		n_features = instance$n_features,
		n_samples = instance$n_samples,
		task_type = instance$task_type
	)
}


# ============================================================================
# LOCO - Leave-One-Covariate-Out
# ============================================================================

# n_repeats is accepted (batchtools passes the design column) but deliberately not
# forwarded: LOCO refits rather than resamples, so repeats only duplicate work.
# xplainfi's default is 1L and the argument may be dropped for LOCO entirely.
algo_LOCO <- function(data = NULL, job = NULL, instance, n_repeats = 1) {
	# Create learner for this algorithm
	learner <- create_learner(
		learner_type = instance$learner_type,
		task_type = instance$task_type,
		task = instance$task
	)

	method <- LOCO$new(
		task = instance$task,
		learner = learner,
		measure = instance$measure,
		resampling = instance$resampling
	)

	start_time <- Sys.time()
	method$compute()
	end_time <- Sys.time()

	data.table::data.table(
		importance = list(method$importance()),
		scores = list(method$scores()),
		runtime = as.numeric(difftime(end_time, start_time, units = "secs")),
		learner_performance = method$resample_result$aggregate(instance$measure_eval),
		n_features = instance$n_features,
		n_samples = instance$n_samples,
		task_type = instance$task_type
	)
}


# ============================================================================
# MarginalSAGE - Marginal SAGE
# ============================================================================

algo_MarginalSAGE <- function(
	data = NULL,
	job = NULL,
	instance,
	estimator = "permutation",
	n_permutations = 10,
	n_coalitions = 100,
	sage_n_samples = 200,
	batch_size = 10000,
	early_stopping = TRUE,
	min_permutations = 20
) {
	# Create learner for this algorithm
	learner <- create_learner(
		learner_type = instance$learner_type,
		task_type = instance$task_type,
		task = instance$task
	)

	method <- do.call(
		MarginalSAGE$new,
		c(
			list(
				task = instance$task,
				learner = learner,
				measure = instance$measure,
				resampling = instance$resampling,
				n_samples = sage_n_samples,
				batch_size = batch_size
			),
			sage_estimator_args(estimator, n_permutations, n_coalitions, early_stopping, min_permutations)
		)
	)

	start_time <- Sys.time()
	method$compute()
	end_time <- Sys.time()

	data.table::data.table(
		importance = list(method$importance()),
		scores = list(method$scores()),
		runtime = as.numeric(difftime(end_time, start_time, units = "secs")),
		learner_performance = method$resample_result$aggregate(instance$measure_eval),
		sage_budget(method),
		value_function = list(compact_value_function(method$value_function(), method$features)),
		n_features = instance$n_features,
		n_samples = instance$n_samples,
		task_type = instance$task_type
	)
}

# Estimator is a design parameter; irrelevant budget args arrive as NA from the
# rbind(fill = TRUE) design and must not be passed on (xplainfi errors on them).
sage_estimator_args <- function(
	estimator,
	n_permutations,
	n_coalitions,
	early_stopping,
	min_permutations
) {
	switch(
		estimator,
		exact = list(estimator = "exact"),
		permutation = list(
			estimator = "permutation",
			n_permutations = n_permutations,
			early_stopping = early_stopping,
			min_permutations = min_permutations
		),
		kernel = list(
			estimator = "kernel",
			n_coalitions = n_coalitions,
			early_stopping = early_stopping
		),
		cli::cli_abort("Unknown estimator {.val {estimator}}")
	)
}

# $budget reports effort in the estimator's own unit (permutations / coalition
# draws / 2^p). n_rows (model rows predicted) is the cross-estimator comparable
# cost: a kernel draw evaluates one test row, a permutation coalition the whole test set.
sage_budget <- function(method) {
	b <- method$budget
	data.table::data.table(
		budget_used = b$used,
		n_evals = b$n_evals,
		n_rows = b$n_rows,
		converged = b$converged
	)
}


# ============================================================================
# ConditionalSAGE - Conditional SAGE
# ============================================================================

algo_ConditionalSAGE <- function(
	data = NULL,
	job = NULL,
	instance,
	estimator = "permutation",
	n_permutations = 10,
	n_coalitions = 100,
	sage_n_samples = 200,
	sampler = "arf",
	batch_size = 10000,
	early_stopping = TRUE,
	min_permutations = 20
) {
	# Create learner for this algorithm
	learner <- create_learner(
		learner_type = instance$learner_type,
		task_type = instance$task_type,
		task = instance$task
	)

	# Create sampler instance
	sampler_instance <- create_sampler(sampler = sampler, task = instance$task)

	method <- do.call(
		ConditionalSAGE$new,
		c(
			list(
				task = instance$task,
				learner = learner,
				measure = instance$measure,
				resampling = instance$resampling,
				sampler = sampler_instance,
				n_samples = sage_n_samples,
				batch_size = batch_size
			),
			sage_estimator_args(estimator, n_permutations, n_coalitions, early_stopping, min_permutations)
		)
	)

	start_time <- Sys.time()
	method$compute()
	end_time <- Sys.time()

	data.table::data.table(
		importance = list(method$importance()),
		scores = list(method$scores()),
		runtime = as.numeric(difftime(end_time, start_time, units = "secs")),
		learner_performance = method$resample_result$aggregate(instance$measure_eval),
		sage_budget(method),
		value_function = list(compact_value_function(method$value_function(), method$features)),
		n_features = instance$n_features,
		n_samples = instance$n_samples,
		task_type = instance$task_type
	)
}

# ============================================================================
# PFI_iml - Reference implementation from iml package
# ============================================================================

algo_PFI_iml <- function(data = NULL, job = NULL, instance, n_repeats = 1) {
	require(iml)

	# iml requires a trained model, so we need to train first
	# Use the first resampling iteration (train/test split)
	train_ids <- instance$resampling$train_set(1)
	test_ids <- instance$resampling$test_set(1)

	# Create learner for this algorithm
	learner <- create_learner(
		learner_type = instance$learner_type,
		task_type = instance$task_type,
		task = instance$task
	)

	# Clone learner to avoid modifying the instance
	learner_clone <- learner$clone(deep = TRUE)

	# Use resample() with the existing resampling to properly handle XGBoost early stopping
	# This ensures early stopping uses the test set for validation
	resample_result <- resample(
		instance$task,
		learner_clone,
		instance$resampling,
		store_models = TRUE
	)

	# Extract the trained learner from first iteration (early stopping applied)
	learner_clone <- resample_result$learners[[1]]

	# Create iml Predictor object
	# iml expects a predict function that returns predictions
	predictor <- Predictor$new(
		model = learner_clone,
		data = instance$task$data(
			rows = test_ids,
			cols = instance$task$feature_names
		),
		y = instance$task$data(
			rows = test_ids,
			cols = instance$task$target_names
		)[[1]],
		predict.function = function(model, newdata) {
			# Create temporary task for prediction
			temp_task <- instance$task$clone()
			temp_task$select(colnames(newdata))
			# Predict and return as vector
			preds <- model$predict_newdata(newdata, task = temp_task)
			if (instance$task_type == "classif") {
				# For classification, iml expects probabilities for the positive class
				# or just the response for binary
				preds$response
			} else {
				preds$response
			}
		}
	)

	perf <- resample_result$score(instance$measure_eval)[,
		.SD,
		.SDcols = mlr3misc::ids(c(instance$measure_eval))
	]

	start_time <- Sys.time()
	# Create FeatureImp object
	# iml computes importance on initialization
	imp <- FeatureImp$new(
		predictor = predictor,
		loss = ifelse(instance$task_type == "regr", "mse", "ce"),
		n.repetitions = n_repeats,
		compare = "difference" # Difference between permuted and original loss (matches xplainfi)
	)
	end_time <- Sys.time()

	imp_results <- imp$results

	# Convert iml results to standard format
	# iml returns: feature, importance (difference), importance.05, importance.95
	importance_dt <- data.table::data.table(
		feature = imp_results$feature,
		importance = imp_results$importance
	)

	data.table::data.table(
		importance = list(importance_dt),
		runtime = as.numeric(difftime(end_time, start_time, units = "secs")),
		learner_performance = perf[[1]],
		n_features = instance$n_features,
		n_samples = instance$n_samples,
		task_type = instance$task_type
	)
}


# ============================================================================
# PFI_vip - Reference implementation from vip package
# ============================================================================

algo_PFI_vip <- function(data = NULL, job = NULL, instance, n_repeats = 1) {
	require(vip)

	# vip requires a trained model, so we need to train first
	# Use the first resampling iteration (train/test split)
	train_ids <- instance$resampling$train_set(1)
	test_ids <- instance$resampling$test_set(1)

	# Create learner for this algorithm
	learner <- create_learner(
		learner_type = instance$learner_type,
		task_type = instance$task_type,
		task = instance$task
	)

	# Clone learner to avoid modifying the instance
	learner_clone <- learner$clone(deep = TRUE)

	# Use resample() with the existing resampling to properly handle XGBoost early stopping
	# This ensures early stopping uses the test set for validation
	resample_result <- resample(
		instance$task,
		learner_clone,
		instance$resampling,
		store_models = TRUE
	)

	# Extract the trained learner from first iteration (early stopping applied)
	learner_clone <- resample_result$learners[[1]]

	# Prepare data for vip
	test_data <- instance$task$data(rows = test_ids)
	target_name <- instance$task$target_names

	# Mirror instance$measure (regr.mse / classif.ce) so importances are on the same
	# scale as the other methods: vip::list_metrics() has neither, but `metric` also
	# accepts a function(truth, estimate)
	metric <- switch(
		instance$measure$id,
		"regr.mse" = function(truth, estimate) mean((truth - estimate)^2),
		"classif.ce" = function(truth, estimate) mean(truth != estimate),
		cli::cli_abort("No vip metric matching measure {.val {instance$measure$id}}")
	)

	# Create wrapper predict function for vip
	# vip expects a function(object, newdata) that returns predictions
	pred_wrapper <- function(object, newdata) {
		# Create temporary task for prediction
		temp_task <- instance$task$clone()

		# Predict using predict_newdata_fast if available
		if (is.function(object$predict_newdata_fast)) {
			preds <- object$predict_newdata_fast(newdata, task = temp_task)
		} else {
			preds <- object$predict_newdata(newdata, task = temp_task)
		}

		# For regression, return numeric predictions
		# class predictions for classif
		preds$response
	}

	perf <- resample_result$score(instance$measure_eval)[,
		.SD,
		.SDcols = mlr3misc::ids(c(instance$measure_eval))
	]

	start_time <- Sys.time()

	# Compute permutation importance using vip
	# vip uses nsim for number of permutations
	imp_results <- vip::vi(
		object = learner_clone,
		method = "permute",
		train = test_data,
		target = target_name,
		metric = metric,
		smaller_is_better = TRUE,
		nsim = n_repeats,
		pred_wrapper = pred_wrapper
	)

	end_time <- Sys.time()

	# Convert vip results to standard format
	# vip returns: Variable, Importance
	importance_dt <- data.table::as.data.table(imp_results)
	data.table::setnames(
		importance_dt,
		c("Variable", "Importance"),
		c("feature", "importance")
	)

	data.table::data.table(
		# if n_repeats > 1, there's a StDev column we don't keep
		importance = list(importance_dt[, .(feature, importance)]),
		runtime = as.numeric(difftime(end_time, start_time, units = "secs")),
		learner_performance = perf[[1]],
		n_features = instance$n_features,
		n_samples = instance$n_samples,
		task_type = instance$task_type
	)
}


# ============================================================================
# PFI_fippy - Reference implementation from fippy package (Python)
# ============================================================================

algo_PFI_fippy <- function(data = NULL, job = NULL, instance, n_repeats = 1, sampler = "simple") {
	# Use first resampling iteration
	train_ids <- instance$resampling$train_set(1)
	test_ids <- instance$resampling$test_set(1)

	# Convert to sklearn format with pandas DataFrames (fippy samplers need .columns)
	sklearn_data <- task_to_sklearn(
		instance$task,
		train_ids,
		test_ids,
		as_pandas = TRUE
	)

	# Create and train sklearn learner (with encoding if categoricals present)
	sklearn_learner <- create_sklearn_learner(
		learner_type = instance$learner_type,
		task_type = instance$task_type,
		encode = instance$has_categoricals,
		random_state = job$seed
	)

	fit_sklearn_learner(
		sklearn_learner,
		sklearn_data$X_train,
		sklearn_data$y_train,
		sklearn_data$X_test,
		sklearn_data$y_test
	)

	# Import fippy and create sampler using helper function
	fippy <- reticulate::import("fippy")
	sklearn_metrics <- reticulate::import("sklearn.metrics")

	# Calculate learner performance on test set
	test_predictions <- sklearn_learner$predict(sklearn_data$X_test)
	learner_performance <- if (instance$task_type == "regr") {
		as.numeric(sklearn_metrics$r2_score(sklearn_data$y_test, test_predictions))
	} else {
		as.numeric(sklearn_metrics$accuracy_score(sklearn_data$y_test, test_predictions))
	}

	sampler_obj <- create_fippy_sampler(
		task = instance$task,
		X_train_pandas = sklearn_data$X_train,
		sampler = sampler
	)

	# For regression use MSE, for classification use zero-one loss (classification error)
	# Note: Using predict (labels) for both, not predict_proba
	loss_fn <- if (instance$task_type == "regr") {
		sklearn_metrics$mean_squared_error
	} else {
		sklearn_metrics$zero_one_loss
	}

	# Create a wrapper function for the predict method to handle potential conversion issues
	predict_wrapper <- function(X) {
		sklearn_learner$predict(X)
	}

	explainer <- fippy$Explainer(
		predict = predict_wrapper,
		X_train = sklearn_data$X_train,
		loss = loss_fn,
		sampler = sampler_obj
	)

	start_time <- Sys.time()

	# Compute PFI using fippy
	pfi_result <- explainer$pfi(
		X_eval = sklearn_data$X_test,
		y_eval = sklearn_data$y_test,
		nr_runs = as.integer(n_repeats)
	)

	end_time <- Sys.time()

	# Convert to standard format
	# fippy returns an explanation object with fi_means_stds() method
	fi_series <- pfi_result$fi_means_stds()
	importance_dt <- data.table::data.table(
		feature = instance$task$feature_names,
		importance = sapply(instance$task$feature_names, function(f) {
			as.numeric(fi_series[[f]])
		})
	)

	data.table::data.table(
		importance = list(importance_dt),
		runtime = as.numeric(difftime(end_time, start_time, units = "secs")),
		learner_performance = learner_performance,
		n_features = instance$n_features,
		n_samples = instance$n_samples,
		task_type = instance$task_type
	)
}


# ============================================================================
# CFI_fippy - Conditional Feature Importance from fippy (Python, Gaussian sampler)
# ============================================================================

algo_CFI_fippy <- function(data = NULL, job = NULL, instance, n_repeats = 1, sampler = "gaussian") {
	# Use first resampling iteration
	train_ids <- instance$resampling$train_set(1)
	test_ids <- instance$resampling$test_set(1)

	# Convert to sklearn format with pandas DataFrames (fippy samplers need .columns)
	sklearn_data <- task_to_sklearn(
		instance$task,
		train_ids,
		test_ids,
		as_pandas = TRUE
	)

	# Create and train sklearn learner (with encoding if categoricals present)
	sklearn_learner <- create_sklearn_learner(
		learner_type = instance$learner_type,
		task_type = instance$task_type,
		encode = instance$has_categoricals,
		random_state = job$seed
	)

	fit_sklearn_learner(
		sklearn_learner,
		sklearn_data$X_train,
		sklearn_data$y_train,
		sklearn_data$X_test,
		sklearn_data$y_test
	)

	# Import fippy and create sampler using helper function
	fippy <- reticulate::import("fippy")
	sklearn_metrics <- reticulate::import("sklearn.metrics")

	# Calculate learner performance on test set
	test_predictions <- sklearn_learner$predict(sklearn_data$X_test)
	learner_performance <- if (instance$task_type == "regr") {
		as.numeric(sklearn_metrics$r2_score(sklearn_data$y_test, test_predictions))
	} else {
		as.numeric(sklearn_metrics$accuracy_score(sklearn_data$y_test, test_predictions))
	}

	sampler_obj <- create_fippy_sampler(
		task = instance$task,
		X_train_pandas = sklearn_data$X_train,
		sampler = sampler
	)

	# For regression use MSE, for classification use zero-one loss (classification error)
	# Note: Using predict (labels) for both, not predict_proba
	loss_fn <- if (instance$task_type == "regr") {
		sklearn_metrics$mean_squared_error
	} else {
		sklearn_metrics$zero_one_loss
	}

	# Create a wrapper function for the predict method to handle potential conversion issues
	predict_wrapper <- function(X) {
		sklearn_learner$predict(X)
	}

	explainer <- fippy$Explainer(
		predict = predict_wrapper,
		X_train = sklearn_data$X_train,
		loss = loss_fn,
		sampler = sampler_obj
	)

	start_time <- Sys.time()

	# Compute CFI using fippy
	cfi_result <- explainer$cfi(
		X_eval = sklearn_data$X_test,
		y_eval = sklearn_data$y_test,
		nr_runs = as.integer(n_repeats)
	)

	end_time <- Sys.time()

	# Convert to standard format
	# fippy returns an explanation object with fi_means_stds() method
	fi_series <- cfi_result$fi_means_stds()
	importance_dt <- data.table::data.table(
		feature = instance$task$feature_names,
		importance = sapply(instance$task$feature_names, function(f) {
			as.numeric(fi_series[[f]])
		})
	)

	data.table::data.table(
		importance = list(importance_dt),
		runtime = as.numeric(difftime(end_time, start_time, units = "secs")),
		learner_performance = learner_performance,
		n_features = instance$n_features,
		n_samples = instance$n_samples,
		task_type = instance$task_type
	)
}


# ============================================================================
# MarginalSAGE_fippy - Marginal SAGE from fippy package (Python)
# ============================================================================

algo_MarginalSAGE_fippy <- function(
	data = NULL,
	job = NULL,
	instance,
	estimator = "permutation", # fippy has no other estimator; design column for parity
	n_permutations = 10,
	sage_n_samples = 10,
	sampler = "simple",
	early_stopping = TRUE,
	min_permutations = 20
) {
	stopifnot(estimator == "permutation")
	# Use first resampling iteration
	train_ids <- instance$resampling$train_set(1)
	test_ids <- instance$resampling$test_set(1)

	# Ensure Python packages (including pandas) are available before data conversion
	.ensure_python_packages()

	# Convert to sklearn format with pandas DataFrames (fippy samplers need .columns)
	sklearn_data <- task_to_sklearn(
		instance$task,
		train_ids,
		test_ids,
		as_pandas = TRUE
	)

	# Create and train sklearn learner (with encoding if categoricals present)
	sklearn_learner <- create_sklearn_learner(
		learner_type = instance$learner_type,
		task_type = instance$task_type,
		encode = instance$has_categoricals,
		random_state = job$seed
	)

	fit_sklearn_learner(
		sklearn_learner,
		sklearn_data$X_train,
		sklearn_data$y_train,
		sklearn_data$X_test,
		sklearn_data$y_test
	)

	# Import fippy and create sampler using helper function
	fippy <- reticulate::import("fippy")
	sklearn_metrics <- reticulate::import("sklearn.metrics")

	# Calculate learner performance on test set
	test_predictions <- sklearn_learner$predict(sklearn_data$X_test)
	learner_performance <- if (instance$task_type == "regr") {
		as.numeric(sklearn_metrics$r2_score(sklearn_data$y_test, test_predictions))
	} else {
		as.numeric(sklearn_metrics$accuracy_score(sklearn_data$y_test, test_predictions))
	}

	sampler_obj <- create_fippy_sampler(
		task = instance$task,
		X_train_pandas = sklearn_data$X_train,
		sampler = sampler
	)
	# For regression use MSE, for classification use zero-one loss (classification error)
	# Note: Using predict (labels) for both, not predict_proba
	loss_fn <- if (instance$task_type == "regr") {
		sklearn_metrics$mean_squared_error
	} else {
		sklearn_metrics$zero_one_loss
	}

	# Create a wrapper function for the predict method to handle potential conversion issues
	predict_wrapper <- function(X) {
		sklearn_learner$predict(X)
	}

	explainer <- fippy$Explainer(
		predict = predict_wrapper,
		X_train = sklearn_data$X_train,
		loss = loss_fn,
		sampler = sampler_obj
	)

	start_time <- Sys.time()

	# Compute Marginal SAGE using fippy
	# nr_orderings: number of permutation orderings (like n_permutations in xplainfi)
	# nr_runs: how often each value function is computed (no xplainfi equivalent, use default 1)
	# nr_resample_marginalize: number of samples for Monte Carlo integration (like n_samples in xplainfi)
	# detect_convergence: use convergence detection for optimal results (matches KernelSAGE approach)
	# Returns tuple (explanation, orderings) - we only need explanation
	sage_result <- explainer$msage(
		X_eval = sklearn_data$X_test,
		y_eval = sklearn_data$y_test,
		nr_orderings = as.integer(n_permutations),
		nr_runs = 1L,
		nr_resample_marginalize = as.integer(sage_n_samples),
		detect_convergence = early_stopping,
		# For consistency with xplainfi: Ensure at least this number of permutations (orderings) is evaluated
		# fippy adds `extra_orderings` after convergence detection, xplainfi explicitly checks if min_permutations are checked before convergence is declared
		extra_orderings = min_permutations
	)

	end_time <- Sys.time()

	# Extract explanation object (first element of tuple) and orderings (second element)
	explanation <- sage_result[[1]]
	orderings <- sage_result[[2]]
	budget_used <- nrow(orderings)

	fi_series <- explanation$fi_means_stds()
	importance_dt <- data.table::data.table(
		feature = instance$task$feature_names,
		importance = sapply(instance$task$feature_names, function(f) {
			as.numeric(fi_series[[f]])
		})
	)

	data.table::data.table(
		importance = list(importance_dt),
		runtime = as.numeric(difftime(end_time, start_time, units = "secs")),
		learner_performance = learner_performance,
		budget_used = budget_used,
		converged = budget_used < n_permutations,
		n_features = instance$n_features,
		n_samples = instance$n_samples,
		task_type = instance$task_type
	)
}


# ============================================================================
# ConditionalSAGE_fippy - Conditional SAGE from fippy package (Python)
# ============================================================================

algo_ConditionalSAGE_fippy <- function(
	data = NULL,
	job = NULL,
	instance,
	estimator = "permutation",
	n_permutations = 10,
	sage_n_samples = 10,
	sampler = "gaussian",
	early_stopping = TRUE,
	min_permutations = 20
) {
	stopifnot(estimator == "permutation")
	# Use first resampling iteration
	train_ids <- instance$resampling$train_set(1)
	test_ids <- instance$resampling$test_set(1)

	# Ensure Python packages (including pandas) are available before data conversion
	.ensure_python_packages()

	# Convert to sklearn format with pandas DataFrames (fippy samplers need .columns)
	sklearn_data <- task_to_sklearn(
		instance$task,
		train_ids,
		test_ids,
		as_pandas = TRUE
	)

	# Create and train sklearn learner (with encoding if categoricals present)
	sklearn_learner <- create_sklearn_learner(
		learner_type = instance$learner_type,
		task_type = instance$task_type,
		encode = instance$has_categoricals,
		random_state = job$seed
	)

	fit_sklearn_learner(
		sklearn_learner,
		sklearn_data$X_train,
		sklearn_data$y_train,
		sklearn_data$X_test,
		sklearn_data$y_test
	)

	# Import fippy and create sampler using helper function
	fippy <- reticulate::import("fippy")
	sklearn_metrics <- reticulate::import("sklearn.metrics")

	# Calculate learner performance on test set
	test_predictions <- sklearn_learner$predict(sklearn_data$X_test)
	learner_performance <- if (instance$task_type == "regr") {
		as.numeric(sklearn_metrics$r2_score(sklearn_data$y_test, test_predictions))
	} else {
		as.numeric(sklearn_metrics$accuracy_score(sklearn_data$y_test, test_predictions))
	}

	sampler_obj <- create_fippy_sampler(
		task = instance$task,
		X_train_pandas = sklearn_data$X_train,
		sampler = sampler
	)

	# For regression use MSE, for classification use zero-one loss (classification error)
	# Note: Using predict (labels) for both, not predict_proba
	loss_fn <- if (instance$task_type == "regr") {
		sklearn_metrics$mean_squared_error
	} else {
		sklearn_metrics$zero_one_loss
	}

	# Create a wrapper function for the predict method to handle potential conversion issues
	predict_wrapper <- function(X) {
		sklearn_learner$predict(X)
	}

	explainer <- fippy$Explainer(
		predict = predict_wrapper,
		X_train = sklearn_data$X_train,
		loss = loss_fn,
		sampler = sampler_obj
	)

	start_time <- Sys.time()

	# Compute Conditional SAGE using fippy
	# nr_orderings: number of permutation orderings (like n_permutations in xplainfi)
	# nr_runs: how often each value function is computed (no xplainfi equivalent, use default 1)
	# nr_resample_marginalize: number of samples for Monte Carlo integration (like n_samples in xplainfi)
	# detect_convergence: use convergence detection for optimal results (matches KernelSAGE approach)
	# Returns tuple (explanation, orderings)
	# orderings is a table
	sage_result <- explainer$csage(
		X_eval = sklearn_data$X_test,
		y_eval = sklearn_data$y_test,
		nr_orderings = as.integer(n_permutations),
		nr_runs = 1L,
		nr_resample_marginalize = as.integer(sage_n_samples),
		detect_convergence = early_stopping,
		# For consistency with xplainfi: Ensure at least this number of permutations (orderings) is evaluated
		# fippy adds `extra_orderings` after convergence detection, xplainfi explicitly checks if min_permutations are checked before convergence is declared
		extra_orderings = min_permutations
	)

	end_time <- Sys.time()

	# Extract explanation object (first element of tuple) and orderings (second element)
	explanation <- sage_result[[1]]
	orderings <- sage_result[[2]]
	budget_used <- nrow(orderings)

	fi_series <- explanation$fi_means_stds()
	importance_dt <- data.table::data.table(
		feature = instance$task$feature_names,
		importance = sapply(instance$task$feature_names, function(f) {
			as.numeric(fi_series[[f]])
		})
	)

	data.table::data.table(
		importance = list(importance_dt),
		runtime = as.numeric(difftime(end_time, start_time, units = "secs")),
		learner_performance = learner_performance,
		budget_used = budget_used,
		converged = budget_used < n_permutations,
		n_features = instance$n_features,
		n_samples = instance$n_samples,
		task_type = instance$task_type
	)
}


# ============================================================================
# MarginalSAGE_sage - Official SAGE implementation (permutation or kernel estimator)
# ============================================================================

algo_MarginalSAGE_sage <- function(
	data = NULL,
	job = NULL,
	instance,
	estimator = "kernel",
	n_permutations = NA,
	n_coalitions = NA,
	sage_n_samples = 200, # Background data size for marginalization
	early_stopping = TRUE,
	min_permutations = 20 # unused: sage has no minimum, kept for a uniform design
) {
	# Use first resampling iteration
	train_ids <- instance$resampling$train_set(1)
	test_ids <- instance$resampling$test_set(1)

	# Convert to sklearn format (no special handling needed with numeric-only features)
	sklearn_data <- task_to_sklearn(
		instance$task,
		train_ids,
		test_ids,
		as_pandas = FALSE # Use numpy arrays for simplicity
	)

	# Create and train sklearn learner
	sklearn_learner <- create_sklearn_learner(
		learner_type = instance$learner_type,
		task_type = instance$task_type,
		encode = instance$has_categoricals, # Will be FALSE with convert_to_numeric = TRUE
		random_state = job$seed
	)

	fit_sklearn_learner(
		sklearn_learner,
		sklearn_data$X_train,
		sklearn_data$y_train,
		sklearn_data$X_test,
		sklearn_data$y_test
	)

	# Calculate learner performance on test set
	sklearn_metrics <- reticulate::import("sklearn.metrics")
	test_predictions <- sklearn_learner$predict(sklearn_data$X_test)
	learner_performance <- if (instance$task_type == "regr") {
		as.numeric(sklearn_metrics$r2_score(sklearn_data$y_test, test_predictions))
	} else {
		as.numeric(sklearn_metrics$accuracy_score(sklearn_data$y_test, test_predictions))
	}

	# Import sage and create MarginalImputer + KernelEstimator
	sage <- reticulate::import("sage")

	# Use training data as background data for marginalization
	# Limit to sage_n_samples to control computation
	n_background <- min(sage_n_samples, nrow(sklearn_data$X_train))
	background_data <- sklearn_data$X_train[1:n_background, , drop = FALSE]

	# Create imputer (simple since no encoding pipeline needed)
	imputer <- sage$MarginalImputer(
		model = sklearn_learner,
		data = background_data
	)

	loss <- if (instance$task_type == "regr") "mse" else "cross entropy"

	# Handle random_state
	random_state <- job$seed
	if (is.null(random_state)) {
		cli::cli_alert_info("{.code random_state} not specified, using constant seed")
		random_state <- 2093564L
	}

	# sage draws batch_size samples per loop and runs floor/ceil(budget / batch_size)
	# loops, so the default 512 silently rounds small budgets to 0 or 512. Pick the
	# largest batch <= 512 that divides the budget evenly. Unit caveat: a sage
	# "permutation"/coalition is one sampled test row, not a pass over the test set.
	as_budget <- function(x) if (is.na(x)) NULL else as.integer(x)
	budget <- switch(estimator, kernel = n_coalitions, permutation = n_permutations)
	batch_size <- if (is.na(budget)) 512L else as.integer(ceiling(budget / ceiling(budget / 512)))
	estimator_cls <- switch(
		estimator,
		kernel = sage$KernelEstimator,
		permutation = sage$PermutationEstimator,
		cli::cli_abort("Unknown estimator {.val {estimator}}")
	)
	sage_estimator <- estimator_cls(
		imputer = imputer,
		loss = loss,
		random_state = as.integer(random_state)
	)
	# sage's KernelEstimator calls the coalition budget n_samples
	budget_args <- switch(
		estimator,
		kernel = list(n_samples = as_budget(n_coalitions)),
		permutation = list(n_permutations = as_budget(n_permutations))
	)

	start_time <- Sys.time()

	# Convert to numpy arrays explicitly to avoid shape attribute errors
	np <- reticulate::import("numpy", convert = FALSE)

	explanation <- do.call(
		sage_estimator,
		c(
			list(
				X = np$array(sklearn_data$X_test),
				Y = np$array(sklearn_data$y_test),
				batch_size = batch_size,
				detect_convergence = early_stopping,
				verbose = FALSE,
				bar = FALSE
			),
			budget_args
		)
	)

	end_time <- Sys.time()

	# Extract SAGE values from explanation object
	# explanation$values is a numpy array with shape (n_features,)
	importance_dt <- data.table::data.table(
		feature = instance$task$feature_names,
		importance = as.numeric(explanation$values)
	)

	data.table::data.table(
		importance = list(importance_dt),
		runtime = as.numeric(difftime(end_time, start_time, units = "secs")),
		learner_performance = learner_performance,
		n_features = instance$n_features,
		n_samples = instance$n_samples,
		task_type = instance$task_type
	)
}

# ============================================================================
# SAGECalibration - kernel (and permutation) SAGE against the exact estimator
# ============================================================================

# One job is one fixed SAGE game: a single fitted model, test set, and marginal
# reference subsample (or conditional sampler), decomposed by the exact estimator
# and by `n_runs` independent kernel and permutation runs at the full budget without
# early stopping. Each run keeps its full convergence history, so any early-stopping
# rule (threshold, ceiling) can be replayed offline from the same jobs.
algo_SAGECalibration <- function(
	data = NULL,
	job = NULL,
	instance,
	sage_type = "marginal",
	sampler = NA_character_,
	sage_n_samples = 100,
	kernel_max = 32768,
	permutation_max = 64,
	n_runs = 10,
	n_trees = 100,
	batch_size = 10000
) {
	task <- instance$task
	learner <- create_learner(
		learner_type = instance$learner_type,
		n_trees = n_trees,
		task_type = instance$task_type,
		task = task
	)
	# Pretrained, so every estimator decomposes the same model.
	learner$train(task, row_ids = instance$resampling$train_set(1))
	sampler_obj <- if (sage_type == "conditional") create_sampler(sampler, task)

	seeds <- sample.int(.Machine$integer.max, 4L + 2L * n_runs)
	make <- function(..., reference_seed = seeds[1L]) {
		# MarginalSAGE draws its reference subsample at construction: the same seed before
		# every constructor makes all estimators share it, i.e. target the same game.
		set.seed(reference_seed)
		args <- list(
			task = task,
			learner = learner,
			measure = instance$measure,
			resampling = instance$resampling,
			n_samples = sage_n_samples,
			batch_size = batch_size,
			...
		)
		if (sage_type == "marginal") {
			do.call(MarginalSAGE$new, args)
		} else {
			do.call(ConditionalSAGE$new, c(args, list(sampler = sampler_obj)))
		}
	}
	timed <- function(method, seed) {
		# Construct first: make() re-seeds for the shared reference sample, which would
		# otherwise run after set.seed(seed) and give every run the same stream.
		force(method)
		set.seed(seed)
		t <- system.time(method$compute())[["elapsed"]]
		list(method = method, time = t)
	}

	# The conditional value function carries sampler noise, so its referee is the mean
	# of two exact runs, and their disagreement is kept as the referee's own error.
	n_exact <- if (sage_type == "marginal") 1L else 2L
	exact_runs <- lapply(seq_len(n_exact), function(i) {
		timed(make(estimator = "exact"), seeds[1L + i])
	})
	exact_imp <- data.table::rbindlist(lapply(exact_runs, function(r) r$method$importance()), idcol = "rep")
	referee <- exact_imp[,
		.(importance = mean(importance), referee_se = if (.N > 1L) sd(importance) / sqrt(.N) else 0),
		by = feature
	]
	first <- exact_runs[[1L]]$method
	vf <- compact_value_function(first$value_function(), first$features)
	# The marginal game depends on the reference subsample, an error source no SE reports:
	# the same game under a second reference subsample measures it.
	alt_reference <- if (sage_type == "marginal") {
		timed(make(estimator = "exact", reference_seed = seeds[4L]), seeds[4L])$method$importance()
	}

	history_runs <- function(estimator, budget_arg, budget, seed_offset) {
		runs <- lapply(seq_len(n_runs), function(r) {
			args <- list(estimator = estimator, early_stopping = FALSE)
			args[[budget_arg]] <- budget
			res <- timed(do.call(make, args), seeds[seed_offset + r])
			res$method$convergence_history[, `:=`(run = r, time = res$time)]
		})
		data.table::rbindlist(runs)
	}

	data.table::data.table(
		exact = list(referee),
		value_function = list(vf),
		nonadditivity = game_nonadditivity(vf, first$importance(), first$features),
		exact_time = sum(vapply(exact_runs, `[[`, numeric(1), "time")),
		exact_alt_reference = list(alt_reference),
		kernel_history = list(history_runs("kernel", "n_coalitions", kernel_max, 4L)),
		permutation_history = list(history_runs(
			"permutation",
			"n_permutations",
			permutation_max,
			4L + n_runs
		)),
		learner_performance = learner$predict(task, row_ids = instance$resampling$test_set(1))$score(
			instance$measure_eval
		),
		n_features = instance$n_features,
		n_samples = instance$n_samples,
		task_type = instance$task_type
	)
}
